/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

#import "CPCopilotSession.h"
#import "CPJsonRpcClient.h"
#import "CPTypes.h"

typedef struct {
    NSString *eventType; // nil means all events
    CPSessionEventHandler handler;
} CPEventRegistration;

static NSString *CPStringOrNil(id value) {
    return [value isKindOfClass:[NSString class]] ? value : nil;
}

static NSDictionary *CPDictionaryOrNil(id value) {
    return [value isKindOfClass:[NSDictionary class]] ? value : nil;
}

/// Lifecycle RPCs that answer `{success: false, error}` instead of a JSON-RPC error.
static NSError *CPLifecycleFailure(NSDictionary *result, NSString *what) {
    id success = result[@"success"];
    if (![success isKindOfClass:[NSNumber class]] || [success boolValue]) return nil;
    NSString *message = CPStringOrNil(result[@"error"]) ?: @"Unknown error";
    return [NSError errorWithDomain:@"CPCopilotSessionErrorDomain"
                               code:-7
                           userInfo:@{NSLocalizedDescriptionKey: [NSString stringWithFormat:@"%@: %@", what, message]}];
}

/// The protocol 4 `result` for a `CPPermissionHandler` decision, or nil to leave the request
/// unanswered. Legacy kinds are mapped because the runtime fails the tool for them.
static NSDictionary *CPPermissionKindResult(CPPermissionKind kind) {
    switch (kind) {
        case CPPermissionKindApproved: return @{@"kind": @"approve-once"};
        case CPPermissionKindApproveForSession: return @{@"kind": @"approve-for-session"};
        case CPPermissionKindDeniedByRules:
        case CPPermissionKindDeniedNoRule:
        case CPPermissionKindDeniedByUser:
        case CPPermissionKindReject: return @{@"kind": @"reject"};
        case CPPermissionKindUserNotAvailable: return @{@"kind": @"user-not-available"};
        case CPPermissionKindNoResult: return nil;
    }
    return @{@"kind": @"reject"};
}

/// The protocol 4 `result` for a `CPPermissionRequestHandler` decision (nil answers
/// `user-not-available`), or nil for `no-result`.
static NSDictionary *CPPermissionDecisionResult(CPPermissionDecision *decision) {
    if (!decision) return @{@"kind": @"user-not-available"};
    if ([decision.kind isEqualToString:@"no-result"]) return nil;
    if ([decision.kind isEqualToString:@"reject"] && decision.feedback) {
        return @{@"kind": @"reject", @"feedback": decision.feedback};
    }
    return @{@"kind": decision.kind ?: @"user-not-available"};
}

/// A non-empty message for an exception raised by a handler.
static NSString *CPExceptionMessage(NSException *exception) {
    return exception.reason.length > 0 ? exception.reason : (exception.name.length > 0 ? exception.name : @"Error");
}

/// Lets exactly one caller through, across threads (handlers may call their completion twice).
@interface CPOnceGuard : NSObject
- (BOOL)claim;
@end

@implementation CPOnceGuard {
    BOOL _claimed;
}

- (BOOL)claim {
    @synchronized (self) {
        if (_claimed) return NO;
        _claimed = YES;
        return YES;
    }
}

@end

/// SDK-internal members of `CPToolInvocation` (implemented in CPTypes.m).
@interface CPToolInvocation (CPInternal)
- (instancetype)initWithSessionId:(NSString *)sessionId
                       toolCallId:(NSString *)toolCallId
                         toolName:(NSString *)toolName
                        arguments:(nullable NSDictionary<NSString *, id> *)arguments
                        requestId:(NSString *)requestId
                   progressSender:(void (^)(NSString *message, void (^ _Nullable done)(void)))progressSender;
- (void)disableProgressReporting;
@end

@interface CPCopilotSession ()

@property (nonatomic, copy, readwrite) NSString *sessionId;
@property (nonatomic, copy, readwrite, nullable) NSString *workspacePath;
@property (nonatomic, strong) CPJsonRpcClient *rpcClient;
@property (nonatomic, strong) NSMutableDictionary<NSNumber *, NSDictionary *> *eventHandlers;
@property (nonatomic, assign) NSInteger nextHandlerId;
@property (nonatomic, strong) dispatch_queue_t eventQueue;
@property (nonatomic, copy, nullable) CPSessionConfig *config;
/// Runs once when the session is detached (drops the GitHub token provider registration).
@property (nonatomic, copy, nullable) void (^onRelease)(void);
/// External tool calls this session is running, keyed by request id, until answered.
@property (nonatomic, strong) NSMutableDictionary<NSString *, CPOnceGuard *> *pendingExternalTools;
/// Answers of `hostPolicy.preCheck` requests whose callback is still running.
@property (nonatomic, strong) NSMutableDictionary<NSUUID *, void (^)(NSDictionary *, NSDictionary *)> *pendingHostPolicyPreChecks;
/// Set once the session is detached: its handlers no longer run or answer.
@property (atomic, assign) BOOL detached;

- (instancetype)initWithSessionId:(NSString *)sessionId
                    workspacePath:(nullable NSString *)workspacePath
                        rpcClient:(CPJsonRpcClient *)rpcClient
                           config:(nullable CPSessionConfig *)config;

@end

@implementation CPCopilotSession

- (instancetype)initWithSessionId:(NSString *)sessionId
                    workspacePath:(nullable NSString *)workspacePath
                        rpcClient:(CPJsonRpcClient *)rpcClient
                           config:(nullable CPSessionConfig *)config {
    self = [super init];
    if (self) {
        _sessionId = [sessionId copy];
        _workspacePath = [workspacePath copy];
        _rpcClient = rpcClient;
        _config = config;
        _eventHandlers = [NSMutableDictionary dictionary];
        _nextHandlerId = 0;
        _eventQueue = dispatch_queue_create("com.github.copilot.session.events", DISPATCH_QUEUE_SERIAL);
        _pendingExternalTools = [NSMutableDictionary dictionary];
        _pendingHostPolicyPreChecks = [NSMutableDictionary dictionary];
    }
    return self;
}

#pragma mark - Event Registration

- (NSInteger)onEvent:(CPSessionEventHandler)handler {
    NSInteger handlerId;
    @synchronized (self.eventHandlers) {
        handlerId = self.nextHandlerId++;
        self.eventHandlers[@(handlerId)] = @{
            @"type": [NSNull null],
            @"handler": [handler copy],
        };
    }
    return handlerId;
}

- (NSInteger)onEventType:(NSString *)eventType handler:(CPSessionEventHandler)handler {
    NSInteger handlerId;
    @synchronized (self.eventHandlers) {
        handlerId = self.nextHandlerId++;
        self.eventHandlers[@(handlerId)] = @{
            @"type": eventType,
            @"handler": [handler copy],
        };
    }
    return handlerId;
}

- (void)removeHandler:(NSInteger)handlerId {
    @synchronized (self.eventHandlers) {
        [self.eventHandlers removeObjectForKey:@(handlerId)];
    }
}

- (void)dispatchEvent:(CPSessionEvent *)event {
    NSArray<NSDictionary *> *handlers;
    @synchronized (self.eventHandlers) {
        handlers = [self.eventHandlers.allValues copy];
    }

    dispatch_async(self.eventQueue, ^{
        for (NSDictionary *registration in handlers) {
            id typeFilter = registration[@"type"];
            CPSessionEventHandler handler = registration[@"handler"];

            if ([typeFilter isKindOfClass:[NSNull class]] ||
                [typeFilter isEqual:event.type]) {
                handler(event);
            }
        }
    });
}

#pragma mark - Send

- (void)send:(CPMessageOptions *)options
  completion:(void (^)(NSString * _Nullable, NSError * _Nullable))completion {
    NSMutableDictionary *params = [NSMutableDictionary dictionaryWithDictionary:[options toDictionary]];
    params[@"sessionId"] = self.sessionId;

    [self.rpcClient sendRequest:@"session.send"
                         params:params
                     completion:^(NSDictionary * _Nullable result, NSError * _Nullable error) {
        if (error) {
            completion(nil, error);
            return;
        }
        completion(CPStringOrNil(result[@"messageId"]), nil);
    }];
}

- (void)sendAndWait:(CPMessageOptions *)options
            timeout:(NSTimeInterval)timeoutMs
         completion:(void (^)(NSString * _Nullable, NSError * _Nullable))completion {
    NSTimeInterval actualTimeout = timeoutMs > 0 ? timeoutMs : 60000;

    __block NSString *lastContent = nil;
    __block BOOL completed = NO;

    dispatch_semaphore_t semaphore = dispatch_semaphore_create(0);

    // Register event handler to capture content and detect idle
    __block NSInteger handlerId = [self onEvent:^(CPSessionEvent *event) {
        if ([event.type isEqualToString:@"assistant.message"] && event.content) {
            lastContent = event.content;
        } else if ([event.type isEqualToString:@"assistant.message_delta"] && event.deltaContent) {
            if (!lastContent) lastContent = @"";
            lastContent = [lastContent stringByAppendingString:event.deltaContent];
        } else if ([event.type isEqualToString:@"session.idle"]) {
            if (!completed) {
                completed = YES;
                dispatch_semaphore_signal(semaphore);
            }
        } else if ([event.type isEqualToString:@"session.error"]) {
            if (!completed) {
                completed = YES;
                dispatch_semaphore_signal(semaphore);
            }
        }
    }];

    // Send the message
    [self send:options completion:^(NSString * _Nullable messageId, NSError * _Nullable error) {
        if (error) {
            completed = YES;
            dispatch_async(dispatch_get_global_queue(DISPATCH_QUEUE_PRIORITY_DEFAULT, 0), ^{
                completion(nil, error);
            });
            dispatch_semaphore_signal(semaphore);
        }
    }];

    // Wait with timeout on a background queue
    dispatch_async(dispatch_get_global_queue(DISPATCH_QUEUE_PRIORITY_DEFAULT, 0), ^{
        long result = dispatch_semaphore_wait(semaphore,
            dispatch_time(DISPATCH_TIME_NOW, (int64_t)(actualTimeout / 1000.0 * NSEC_PER_SEC)));

        [self removeHandler:handlerId];

        if (result != 0) {
            NSError *timeoutError = [NSError errorWithDomain:@"CPCopilotSessionErrorDomain"
                                                        code:-5
                                                    userInfo:@{NSLocalizedDescriptionKey: @"Timed out waiting for response"}];
            completion(nil, timeoutError);
        } else if (!completed) {
            completion(nil, nil);
        } else {
            completion(lastContent, nil);
        }
    });
}

#pragma mark - Abort

- (void)abortWithCompletion:(void (^)(NSError * _Nullable))completion {
    [self.rpcClient sendRequest:@"session.abort"
                         params:@{@"sessionId": self.sessionId}
                     completion:^(NSDictionary * _Nullable result, NSError * _Nullable error) {
        completion(error);
    }];
}

#pragma mark - Disconnect / Detach

- (void)disconnectWithCompletion:(void (^)(NSError * _Nullable))completion {
    [self detachWithCompletion:completion];
}

- (void)detachWithCompletion:(void (^)(NSError * _Nullable))completion {
    NSDictionary *params = @{@"sessionId": self.sessionId};
    [self.rpcClient sendRequest:@"session.detach"
                         params:params
                     completion:^(NSDictionary * _Nullable result, NSError * _Nullable error) {
        if (CPJsonRpcIsMethodNotFoundError(error)) {
            // CLIs that predate session.detach release sessions with session.destroy.
            [self.rpcClient sendRequest:@"session.destroy"
                                 params:params
                             completion:^(NSDictionary * _Nullable destroyResult, NSError * _Nullable destroyError) {
                [self finishDetachWithResult:destroyResult error:destroyError completion:completion];
            }];
            return;
        }
        [self finishDetachWithResult:result error:error completion:completion];
    }];
}

- (void)finishDetachWithResult:(nullable NSDictionary *)result
                         error:(nullable NSError *)error
                    completion:(void (^)(NSError * _Nullable))completion {
    NSError *failure = error ?: CPLifecycleFailure(result, @"Failed to detach session");
    if (!failure) {
        [self markDetached];
        void (^release)(void) = nil;
        @synchronized (self) {
            release = self.onRelease;
            self.onRelease = nil;
        }
        if (release) release();
    }
    completion(failure);
}

/// Stops the session's handlers: running tool calls are never answered, progress reports
/// stop, and pending `hostPolicy.preCheck` requests fail.
- (void)markDetached {
    self.detached = YES;
    @synchronized (self.pendingExternalTools) {
        [self.pendingExternalTools removeAllObjects];
    }
    NSArray *responders = nil;
    @synchronized (self.pendingHostPolicyPreChecks) {
        responders = self.pendingHostPolicyPreChecks.allValues;
        [self.pendingHostPolicyPreChecks removeAllObjects];
    }
    for (void (^respond)(NSDictionary *, NSDictionary *) in responders) {
        respond(nil, @{@"code": @(-32600), @"message": @"Host policy pre-check owner is unavailable"});
    }
}

#pragma mark - Metadata

- (void)getMetadataWithCompletion:(void (^)(NSDictionary<NSString *, id> * _Nullable,
                                            NSError * _Nullable))completion {
    [self.rpcClient sendRequest:@"session.getMetadata"
                         params:@{@"sessionId": self.sessionId}
                     completion:^(NSDictionary * _Nullable result, NSError * _Nullable error) {
        completion(result, error);
    }];
}

#pragma mark - Model, Permissions, Managed Settings

- (void)setAutoTier:(nullable NSString *)autoTier
         completion:(void (^)(NSError * _Nullable))completion {
    NSDictionary *params = @{
        @"sessionId": self.sessionId,
        @"autoTier": autoTier ?: (id)[NSNull null],
    };
    [self.rpcClient sendRequest:@"session.model.switchAutoTier"
                         params:params
                     completion:^(NSDictionary * _Nullable result, NSError * _Nullable error) {
        completion(error);
    }];
}

- (void)setPermissionMode:(NSString *)mode
               completion:(void (^)(CPPermissionModeResult * _Nullable, NSError * _Nullable))completion {
    [self.rpcClient sendRequest:@"session.permissions.setMode"
                         params:@{@"sessionId": self.sessionId, @"mode": mode}
                     completion:^(NSDictionary * _Nullable result, NSError * _Nullable error) {
        if (error) {
            completion(nil, error);
            return;
        }
        completion([[CPPermissionModeResult alloc] initWithDictionary:result ?: @{}], nil);
    }];
}

- (void)getManagedSettingsWithCompletion:(void (^)(NSDictionary<NSString *, id> * _Nullable,
                                                   NSError * _Nullable))completion {
    [self.rpcClient sendRequest:@"session.managedSettings.get"
                         params:@{@"sessionId": self.sessionId}
                     completion:^(NSDictionary * _Nullable result, NSError * _Nullable error) {
        completion(result, error);
    }];
}

- (void)recheckPolicyHelperWithCompletion:(void (^)(NSDictionary<NSString *, id> * _Nullable,
                                                    NSError * _Nullable))completion {
    [self.rpcClient sendRequest:@"session.managedSettings.recheckPolicyHelper"
                         params:@{@"sessionId": self.sessionId}
                     completion:^(NSDictionary * _Nullable result, NSError * _Nullable error) {
        completion(result, error);
    }];
}

#pragma mark - Tools, Permissions and Commands RPCs

- (void)reportToolProgressForRequest:(NSString *)requestId
                             message:(NSString *)message
                          completion:(void (^)(NSError * _Nullable))completion {
    [self.rpcClient sendRequest:@"session.tools.reportProgress"
                         params:@{@"sessionId": self.sessionId, @"requestId": requestId, @"message": message}
                     completion:^(NSDictionary * _Nullable result, NSError * _Nullable error) {
        completion(error);
    }];
}

- (void)getPermissionCapabilitiesWithCompletion:(void (^)(CPPermissionsCapabilities * _Nullable,
                                                          NSError * _Nullable))completion {
    [self.rpcClient sendRequest:@"session.permissions.getCapabilities"
                         params:@{@"sessionId": self.sessionId}
                     completion:^(NSDictionary * _Nullable result, NSError * _Nullable error) {
        if (error) {
            completion(nil, error);
            return;
        }
        completion([[CPPermissionsCapabilities alloc] initWithDictionary:result ?: @{}], nil);
    }];
}

- (void)configurePermissions:(NSDictionary<NSString *, id> *)params
                  completion:(void (^)(BOOL, NSError * _Nullable))completion {
    NSMutableDictionary *wire = [NSMutableDictionary dictionaryWithDictionary:params ?: @{}];
    wire[@"sessionId"] = self.sessionId;
    [self.rpcClient sendRequest:@"session.permissions.configure"
                         params:wire
                     completion:^(NSDictionary * _Nullable result, NSError * _Nullable error) {
        id success = result[@"success"];
        completion([success isKindOfClass:[NSNumber class]] && [success boolValue], error);
    }];
}

#pragma mark - Broadcast Requests (tools, permissions, elicitation, commands, MCP OAuth)
//
// SDK protocol 4 runtimes never send `tool.call` or `permission.request` requests: tool calls,
// permission prompts, elicitations, slash commands and MCP OAuth prompts reach every attached
// client as session events, and the client that owns the handler answers with the matching
// `session.*.handlePending*` RPC.

/// Called by the client on the transport's read queue, in event order. Bookkeeping happens
/// here; handlers run on a global queue.
- (void)handleBroadcastEvent:(CPSessionEvent *)event {
    NSDictionary *data = event.rawData;
    if (!data || self.detached) return;
    NSString *type = event.type;
    if ([type isEqualToString:@"external_tool.requested"]) {
        [self startExternalToolRequest:data];
        return;
    }
    if ([type isEqualToString:@"external_tool.completed"]) {
        // The runtime settled a call this client has not answered yet: never answer it.
        NSString *requestId = CPStringOrNil(data[@"requestId"]);
        if (requestId) {
            @synchronized (self.pendingExternalTools) {
                [self.pendingExternalTools removeObjectForKey:requestId];
            }
        }
        return;
    }
    void (^work)(void) = nil;
    if ([type isEqualToString:@"permission.requested"]) {
        work = ^{ [self handlePermissionRequested:data]; };
    } else if ([type isEqualToString:@"elicitation.requested"]) {
        work = ^{ [self handleElicitationRequested:data]; };
    } else if ([type isEqualToString:@"command.execute"]) {
        work = ^{ [self handleCommandExecute:data]; };
    } else if ([type isEqualToString:@"mcp.oauth_required"]) {
        work = ^{ [self handleMcpOAuthRequired:data]; };
    }
    if (!work) return;
    dispatch_async(dispatch_get_global_queue(DISPATCH_QUEUE_PRIORITY_DEFAULT, 0), ^{
        if (!self.detached) work();
    });
}

/// Handler of a tool defined with `CPDefineTool` in `CPSessionConfig.tools`, if any.
- (nullable CPToolHandler)toolHandlerNamed:(NSString *)name {
    for (id tool in self.config.tools) {
        if (![tool isKindOfClass:[NSDictionary class]]) continue;
        NSDictionary *definition = tool;
        if (![definition[@"name"] isEqual:name]) continue;
        id handler = definition[@"_handler"];
        return handler;
    }
    return nil;
}

/// Starts the tool handler for `external_tool.requested`. Tools this client does not own
/// (no handler here, or `hasHandler: false`) belong to another connection and are never
/// answered; a request id already running is ignored.
- (void)startExternalToolRequest:(NSDictionary *)data {
    if ([data[@"hasHandler"] isEqual:@NO]) return;
    NSString *requestId = CPStringOrNil(data[@"requestId"]);
    NSString *toolName = CPStringOrNil(data[@"toolName"]);
    if (!requestId || !toolName) return;
    CPToolHandler handler = [self toolHandlerNamed:toolName];
    if (!handler) return;
    CPOnceGuard *pending = [[CPOnceGuard alloc] init];
    @synchronized (self.pendingExternalTools) {
        if (self.pendingExternalTools[requestId]) return;
        self.pendingExternalTools[requestId] = pending;
    }
    dispatch_async(dispatch_get_global_queue(DISPATCH_QUEUE_PRIORITY_DEFAULT, 0), ^{
        [self runExternalTool:data handler:handler requestId:requestId toolName:toolName pending:pending];
    });
}

/// Takes ownership of an external tool call so this invocation alone answers it. Done before
/// the answer is sent: `external_tool.completed` for the request can arrive before the
/// answer's own response.
- (BOOL)claimExternalTool:(NSString *)requestId pending:(CPOnceGuard *)pending {
    @synchronized (self.pendingExternalTools) {
        if (self.detached || self.pendingExternalTools[requestId] != pending) return NO;
        [self.pendingExternalTools removeObjectForKey:requestId];
    }
    return [pending claim];
}

/// Runs a tool handler and answers with `session.tools.handlePendingToolCall`: `result`, or
/// `error` when the handler raises or completes with nil. `{success: false}` (another client
/// answered first) is not an error.
- (void)runExternalTool:(NSDictionary *)data
                handler:(CPToolHandler)handler
              requestId:(NSString *)requestId
               toolName:(NSString *)toolName
                pending:(CPOnceGuard *)pending {
    NSString *sessionId = self.sessionId;
    CPJsonRpcClient *rpc = self.rpcClient;
    __weak CPCopilotSession *weakSelf = self;
    id arguments = data[@"arguments"];
    if ([arguments isKindOfClass:[NSString class]]) {
        // Arguments sent as JSON text are parsed; anything but an object is dropped.
        NSData *json = [(NSString *)arguments dataUsingEncoding:NSUTF8StringEncoding];
        arguments = json ? [NSJSONSerialization JSONObjectWithData:json options:0 error:nil] : nil;
    }
    CPToolInvocation *invocation =
        [[CPToolInvocation alloc] initWithSessionId:sessionId
                                         toolCallId:CPStringOrNil(data[@"toolCallId"]) ?: @""
                                           toolName:toolName
                                          arguments:CPDictionaryOrNil(arguments)
                                          requestId:requestId
                                     progressSender:^(NSString *message, void (^done)(void)) {
            void (^settled)(void) = ^{
                if (done) dispatch_async(dispatch_get_global_queue(DISPATCH_QUEUE_PRIORITY_DEFAULT, 0), done);
            };
            CPCopilotSession *session = weakSelf;
            if (!session || session.detached) {
                settled();
                return;
            }
            // Best effort: failures (for example -32601 on older runtimes) are ignored.
            [rpc sendRequest:@"session.tools.reportProgress"
                      params:@{@"sessionId": sessionId, @"requestId": requestId, @"message": message}
                  completion:^(NSDictionary * _Nullable response, NSError * _Nullable error) {
                settled();
            }];
        }];

    void (^sendError)(NSString *) = ^(NSString *message) {
        [rpc sendRequest:@"session.tools.handlePendingToolCall"
                  params:@{@"sessionId": sessionId, @"requestId": requestId, @"error": message}
              completion:^(NSDictionary * _Nullable response, NSError * _Nullable error) {}];
    };
    void (^complete)(CPToolResult *) = ^(CPToolResult *result) {
        [invocation disableProgressReporting];
        CPCopilotSession *session = weakSelf;
        if (!session || ![session claimExternalTool:requestId pending:pending]) return;
        if (!result) {
            sendError(@"Tool handler returned no result");
            return;
        }
        [rpc sendRequest:@"session.tools.handlePendingToolCall"
                  params:@{@"sessionId": sessionId, @"requestId": requestId, @"result": [result toDictionary]}
              completion:^(NSDictionary * _Nullable response, NSError * _Nullable error) {
            // The result never reached the runtime, which still waits: answer with the error.
            if (error && !weakSelf.detached) {
                sendError(error.localizedDescription.length > 0 ? error.localizedDescription : @"Error");
            }
        }];
    };

    @try {
        handler(invocation, complete);
    } @catch (NSException *exception) {
        [invocation disableProgressReporting];
        if ([self claimExternalTool:requestId pending:pending]) sendError(CPExceptionMessage(exception));
    }
}

/// Runs the permission handler for `permission.requested` and answers with
/// `session.permissions.handlePendingPermissionRequest`. `onPermissionRequest` takes
/// precedence over `permissionHandler`; a raised handler answers `user-not-available`.
- (void)handlePermissionRequested:(NSDictionary *)data {
    NSString *requestId = CPStringOrNil(data[@"requestId"]);
    if (!requestId || [data[@"resolvedByHook"] isEqual:@YES]) return;
    CPPermissionRequestHandler decisionHandler = self.config.onPermissionRequest;
    CPPermissionHandler legacyHandler = self.config.permissionHandler;
    if (!decisionHandler && !legacyHandler) return;

    NSString *sessionId = self.sessionId;
    NSDictionary *decisionContext = self.config.decisionContext;
    CPJsonRpcClient *rpc = self.rpcClient;
    __weak CPCopilotSession *weakSelf = self;
    CPOnceGuard *once = [[CPOnceGuard alloc] init];
    void (^send)(NSDictionary *) = ^(NSDictionary *result) {
        NSMutableDictionary *params = [NSMutableDictionary dictionary];
        params[@"sessionId"] = sessionId;
        params[@"requestId"] = requestId;
        params[@"result"] = result;
        if (decisionContext) params[@"decisionContext"] = decisionContext;
        [rpc sendRequest:@"session.permissions.handlePendingPermissionRequest"
                  params:params
              completion:^(NSDictionary * _Nullable response, NSError * _Nullable error) {
            if (!error || weakSelf.detached || [result[@"kind"] isEqual:@"user-not-available"]) return;
            [rpc sendRequest:@"session.permissions.handlePendingPermissionRequest"
                      params:@{@"sessionId": sessionId, @"requestId": requestId,
                               @"result": @{@"kind": @"user-not-available"}}
                  completion:^(NSDictionary * _Nullable retryResponse, NSError * _Nullable retryError) {}];
        }];
    };
    void (^answer)(NSDictionary *) = ^(NSDictionary *result) {
        if (![once claim] || !result || weakSelf.detached) return;
        send(result);
    };

    @try {
        if (decisionHandler) {
            CPPermissionRequest *request = [[CPPermissionRequest alloc] initWithSessionId:sessionId eventData:data];
            decisionHandler(request, ^(CPPermissionDecision * _Nullable decision) {
                answer(CPPermissionDecisionResult(decision));
            });
        } else {
            NSDictionary *requestDict = CPDictionaryOrNil(data[@"permissionRequest"]) ?: @{};
            legacyHandler(requestDict, sessionId, ^(CPPermissionKind kind) {
                answer(CPPermissionKindResult(kind));
            });
        }
    } @catch (NSException *exception) {
        answer(@{@"kind": @"user-not-available"});
    }
}

/// Runs `CPSessionConfig.elicitationHandler` for `elicitation.requested` and answers with
/// `session.ui.handlePendingElicitation`; a failed or empty answer is `cancel`.
- (void)handleElicitationRequested:(NSDictionary *)data {
    CPElicitationHandler handler = self.config.elicitationHandler;
    NSString *requestId = CPStringOrNil(data[@"requestId"]);
    if (!handler || !requestId) return;

    NSString *sessionId = self.sessionId;
    CPJsonRpcClient *rpc = self.rpcClient;
    __weak CPCopilotSession *weakSelf = self;
    CPOnceGuard *once = [[CPOnceGuard alloc] init];
    NSDictionary *cancel = @{@"action": @"cancel"};
    void (^answer)(NSDictionary *) = ^(NSDictionary *answerResult) {
        if (![once claim] || weakSelf.detached) return;
        NSDictionary *source = CPDictionaryOrNil(answerResult);
        NSString *action = CPStringOrNil(source[@"action"]);
        NSMutableDictionary *result = [NSMutableDictionary dictionary];
        result[@"action"] = action ?: @"cancel";
        if (action && CPDictionaryOrNil(source[@"content"])) result[@"content"] = source[@"content"];
        if (action && source[@"_meta"]) result[@"_meta"] = source[@"_meta"];
        [rpc sendRequest:@"session.ui.handlePendingElicitation"
                  params:@{@"sessionId": sessionId, @"requestId": requestId, @"result": result}
              completion:^(NSDictionary * _Nullable response, NSError * _Nullable error) {
            if (!error || weakSelf.detached || [result[@"action"] isEqual:@"cancel"]) return;
            [rpc sendRequest:@"session.ui.handlePendingElicitation"
                      params:@{@"sessionId": sessionId, @"requestId": requestId, @"result": cancel}
                  completion:^(NSDictionary * _Nullable retryResponse, NSError * _Nullable retryError) {}];
        }];
    };

    @try {
        handler(data, sessionId, answer);
    } @catch (NSException *exception) {
        answer(cancel);
    }
}

/// Handler of a command defined with `CPDefineCommand` in `CPSessionConfig.commands`, if any.
- (nullable CPCommandHandler)commandHandlerNamed:(NSString *)name {
    for (id command in self.config.commands) {
        if (![command isKindOfClass:[NSDictionary class]]) continue;
        NSDictionary *definition = command;
        if (![definition[@"name"] isEqual:name]) continue;
        id handler = definition[@"_handler"];
        if (handler) return handler;
    }
    return nil;
}

/// Runs the slash command handler for `command.execute` and answers with
/// `session.commands.handlePendingCommand` (with `error` when it fails or is unknown).
- (void)handleCommandExecute:(NSDictionary *)data {
    NSString *requestId = CPStringOrNil(data[@"requestId"]);
    if (!requestId) return;
    NSString *sessionId = self.sessionId;
    CPJsonRpcClient *rpc = self.rpcClient;
    CPCommandContext *context = [[CPCommandContext alloc] initWithSessionId:sessionId eventData:data];
    CPCommandHandler handler = [self commandHandlerNamed:context.commandName];
    if (!handler) {
        NSString *message = [NSString stringWithFormat:@"Unknown command: %@", context.commandName];
        [rpc sendRequest:@"session.commands.handlePendingCommand"
                  params:@{@"sessionId": sessionId, @"requestId": requestId, @"error": message}
              completion:^(NSDictionary * _Nullable response, NSError * _Nullable error) {}];
        return;
    }

    __weak CPCopilotSession *weakSelf = self;
    CPOnceGuard *once = [[CPOnceGuard alloc] init];
    void (^done)(NSString *) = ^(NSString *failure) {
        if (![once claim] || weakSelf.detached) return;
        NSMutableDictionary *params = [NSMutableDictionary dictionary];
        params[@"sessionId"] = sessionId;
        params[@"requestId"] = requestId;
        if (failure) params[@"error"] = failure;
        [rpc sendRequest:@"session.commands.handlePendingCommand"
                  params:params
              completion:^(NSDictionary * _Nullable response, NSError * _Nullable error) {}];
    };

    @try {
        handler(context, ^(NSError * _Nullable error) {
            NSString *failure = nil;
            if (error) failure = error.localizedDescription.length > 0 ? error.localizedDescription : @"Error";
            done(failure);
        });
    } @catch (NSException *exception) {
        done(CPExceptionMessage(exception));
    }
}

/// Runs `CPSessionConfig.onMcpAuthRequest` for `mcp.oauth_required` and answers with
/// `session.mcp.oauth.handlePendingRequest`: the token, or `cancelled` without one.
- (void)handleMcpOAuthRequired:(NSDictionary *)data {
    CPMcpAuthHandler handler = self.config.onMcpAuthRequest;
    NSString *requestId = CPStringOrNil(data[@"requestId"]);
    if (!handler || !requestId) return;

    NSString *sessionId = self.sessionId;
    CPJsonRpcClient *rpc = self.rpcClient;
    __weak CPCopilotSession *weakSelf = self;
    CPOnceGuard *once = [[CPOnceGuard alloc] init];
    void (^answer)(NSString *) = ^(NSString *token) {
        if (![once claim] || weakSelf.detached) return;
        NSDictionary *result = token.length > 0 ? @{@"kind": @"token", @"accessToken": token}
                                                : @{@"kind": @"cancelled"};
        [rpc sendRequest:@"session.mcp.oauth.handlePendingRequest"
                  params:@{@"sessionId": sessionId, @"requestId": requestId, @"result": result}
              completion:^(NSDictionary * _Nullable response, NSError * _Nullable error) {}];
    };

    CPProviderTokenArgs *args = [[CPProviderTokenArgs alloc] init];
    args.sessionId = sessionId;
    @try {
        handler(args, ^(NSString * _Nullable token) {
            answer(token);
        });
    } @catch (NSException *exception) {
        answer(nil);
    }
}

#pragma mark - Host Policy Pre-Check

/// Answers a `hostPolicy.preCheck` request with `CPSessionConfig.hostPolicyPreCheck`. Called
/// by the client off the transport's read queue. Detaching fails a pending request.
- (void)handleHostPolicyPreCheck:(CPHostPolicyPreCheckRequest *)request
                         respond:(void (^)(NSDictionary * _Nullable result, NSDictionary * _Nullable error))respond {
    CPHostPolicyPreCheckHandler handler = self.detached ? nil : self.config.hostPolicyPreCheck.onRequest;
    if (!handler) {
        respond(nil, @{@"code": @(-32600), @"message": @"Host policy pre-check owner is unavailable"});
        return;
    }
    NSUUID *key = [NSUUID UUID];
    CPOnceGuard *once = [[CPOnceGuard alloc] init];
    void (^finish)(NSDictionary *, NSDictionary *) = ^(NSDictionary *result, NSDictionary *error) {
        if (![once claim]) return;
        respond(result, error);
    };
    @synchronized (self.pendingHostPolicyPreChecks) {
        self.pendingHostPolicyPreChecks[key] = finish;
    }
    __weak CPCopilotSession *weakSelf = self;
    void (^complete)(NSDictionary *, NSDictionary *) = ^(NSDictionary *result, NSDictionary *error) {
        CPCopilotSession *session = weakSelf;
        if (session) {
            @synchronized (session.pendingHostPolicyPreChecks) {
                [session.pendingHostPolicyPreChecks removeObjectForKey:key];
            }
        }
        finish(result, error);
    };
    @try {
        handler(request, ^(CPHostPolicyPreCheckResult * _Nullable result, NSError * _Nullable error) {
            if (error || !result) {
                NSString *message = error.localizedDescription.length > 0 ? error.localizedDescription
                                                                           : @"Host policy pre-check failed";
                complete(nil, @{@"code": @(-32603), @"message": message});
            } else {
                complete([result toDictionary], nil);
            }
        });
    } @catch (NSException *exception) {
        complete(nil, @{@"code": @(-32603), @"message": CPExceptionMessage(exception)});
    }
}
@end
