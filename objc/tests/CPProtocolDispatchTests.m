/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

#import <XCTest/XCTest.h>
#import "../src/CPCopilotClient.h"
#import "../src/CPCopilotSession.h"
#import "../src/CPDefineTool.h"
#import "../src/CPTypes.h"

/// Connects a client to already-open pipes (implemented in CPCopilotClient.m for tests).
@interface CPCopilotClient (CPTesting)
- (void)connectForTestingWithReadHandle:(NSFileHandle *)readHandle writeHandle:(NSFileHandle *)writeHandle;
@end

typedef NSDictionary * _Nullable (^CPMockResponder)(NSString *method, NSDictionary *params);

#pragma mark - Scripted runtime

/// A JSON-RPC peer standing in for the Copilot CLI: it records the client's requests, answers
/// them (session lifecycle and `handlePending*` calls succeed by default), and sends events and
/// requests to the client.
@interface CPMockRuntime : NSObject
@property (nonatomic, strong, readonly) NSPipe *toClient;
@property (nonatomic, strong, readonly) NSPipe *toRuntime;
/// Returns `@{@"result": ...}` or `@{@"error": ...}` for a client request, or nil for the default.
@property (atomic, copy, nullable) CPMockResponder responder;
- (void)start;
- (NSArray<NSDictionary *> *)requestsForMethod:(NSString *)method;
- (nullable NSDictionary *)waitForRequest:(NSString *)method;
- (void)sendEvent:(NSString *)sessionId type:(NSString *)type data:(NSDictionary *)data;
/// Sends a request with a numeric id and returns the client's whole response message.
- (nullable NSDictionary *)request:(NSString *)method params:(NSDictionary *)params;
@end

@implementation CPMockRuntime {
    NSMutableArray<NSDictionary *> *_received;
    NSMutableDictionary<NSString *, NSNumber *> *_consumed;
    NSMutableDictionary<NSNumber *, NSDictionary *> *_responses;
    NSMutableData *_buffer;
    NSInteger _nextId;
}

- (instancetype)init {
    self = [super init];
    if (self) {
        _toClient = [NSPipe pipe];
        _toRuntime = [NSPipe pipe];
        _received = [NSMutableArray array];
        _consumed = [NSMutableDictionary dictionary];
        _responses = [NSMutableDictionary dictionary];
        _buffer = [NSMutableData data];
        _nextId = 1000;
    }
    return self;
}

- (void)start {
    NSFileHandle *handle = [self.toRuntime fileHandleForReading];
    __weak CPMockRuntime *weakSelf = self;
    [NSThread detachNewThreadWithBlock:^{
        while (YES) {
            NSData *chunk = [handle availableData];
            if (chunk.length == 0) return;
            CPMockRuntime *runtime = weakSelf;
            if (!runtime) return;
            [runtime consume:chunk];
        }
    }];
}

- (NSArray<NSDictionary *> *)requestsForMethod:(NSString *)method {
    NSMutableArray *params = [NSMutableArray array];
    @synchronized (self) {
        for (NSDictionary *message in _received) {
            if ([message[@"method"] isEqual:method]) [params addObject:message[@"params"] ?: @{}];
        }
    }
    return params;
}

- (nullable NSDictionary *)waitForRequest:(NSString *)method {
    NSDate *deadline = [NSDate dateWithTimeIntervalSinceNow:10];
    while ([deadline timeIntervalSinceNow] > 0) {
        @synchronized (self) {
            NSArray *matching = [self requestsForMethod:method];
            NSUInteger index = [_consumed[method] unsignedIntegerValue];
            if (index < matching.count) {
                _consumed[method] = @(index + 1);
                return matching[index];
            }
        }
        [NSThread sleepForTimeInterval:0.01];
    }
    return nil;
}

- (void)sendEvent:(NSString *)sessionId type:(NSString *)type data:(NSDictionary *)data {
    [self write:@{
        @"jsonrpc": @"2.0",
        @"method": @"session.event",
        @"params": @{
            @"sessionId": sessionId,
            @"event": @{@"id": [[NSUUID UUID] UUIDString], @"timestamp": @"2026-11-25T00:00:00Z",
                        @"type": type, @"data": data},
        },
    }];
}

- (nullable NSDictionary *)request:(NSString *)method params:(NSDictionary *)params {
    NSNumber *requestId = nil;
    @synchronized (self) {
        requestId = @(++_nextId);
    }
    [self write:@{@"jsonrpc": @"2.0", @"id": requestId, @"method": method, @"params": params}];
    NSDate *deadline = [NSDate dateWithTimeIntervalSinceNow:10];
    while ([deadline timeIntervalSinceNow] > 0) {
        @synchronized (self) {
            NSDictionary *response = _responses[requestId];
            if (response) return response;
        }
        [NSThread sleepForTimeInterval:0.01];
    }
    return nil;
}

- (void)consume:(NSData *)chunk {
    NSMutableArray<NSDictionary *> *messages = [NSMutableArray array];
    @synchronized (self) {
        [_buffer appendData:chunk];
        NSData *separator = [@"\r\n\r\n" dataUsingEncoding:NSUTF8StringEncoding];
        while (YES) {
            NSRange headerEnd = [_buffer rangeOfData:separator options:0 range:NSMakeRange(0, _buffer.length)];
            if (headerEnd.location == NSNotFound) break;
            NSString *header = [[NSString alloc] initWithData:[_buffer subdataWithRange:NSMakeRange(0, headerEnd.location)]
                                                     encoding:NSUTF8StringEncoding];
            NSInteger length = [[[header lowercaseString] stringByReplacingOccurrencesOfString:@"content-length:"
                                                                                    withString:@""] integerValue];
            NSUInteger bodyStart = headerEnd.location + headerEnd.length;
            if (_buffer.length < bodyStart + (NSUInteger)length) break;
            NSData *body = [_buffer subdataWithRange:NSMakeRange(bodyStart, (NSUInteger)length)];
            NSUInteger consumed = bodyStart + (NSUInteger)length;
            _buffer = [[_buffer subdataWithRange:NSMakeRange(consumed, _buffer.length - consumed)] mutableCopy];
            id message = [NSJSONSerialization JSONObjectWithData:body options:0 error:nil];
            if ([message isKindOfClass:[NSDictionary class]]) [messages addObject:message];
        }
    }
    for (NSDictionary *message in messages) [self handle:message];
}

- (void)handle:(NSDictionary *)message {
    NSString *method = message[@"method"];
    id messageId = message[@"id"];
    if (!method) {
        if ([messageId isKindOfClass:[NSNumber class]]) {
            @synchronized (self) {
                _responses[messageId] = message;
            }
        }
        return;
    }
    @synchronized (self) {
        [_received addObject:message];
    }
    if (!messageId) return;
    NSDictionary *params = message[@"params"] ?: @{};
    CPMockResponder responder = self.responder;
    NSDictionary *answer = responder ? responder(method, params) : nil;
    if (!answer) answer = [self defaultAnswer:method params:params];
    NSMutableDictionary *response = [answer mutableCopy];
    response[@"jsonrpc"] = @"2.0";
    response[@"id"] = messageId;
    [self write:response];
}

- (NSDictionary *)defaultAnswer:(NSString *)method params:(NSDictionary *)params {
    if ([method isEqualToString:@"session.create"] || [method isEqualToString:@"session.resume"]) {
        return @{@"result": @{@"sessionId": params[@"sessionId"] ?: @"session-1"}};
    }
    if ([method isEqualToString:@"session.permissions.getCapabilities"]) {
        return @{@"result": @{@"assistedApproval": @NO, @"bypassPermissions": @NO}};
    }
    return @{@"result": @{@"success": @YES}};
}

- (void)write:(NSDictionary *)message {
    NSData *body = [NSJSONSerialization dataWithJSONObject:message options:0 error:nil];
    NSString *header = [NSString stringWithFormat:@"Content-Length: %lu\r\n\r\n", (unsigned long)body.length];
    NSMutableData *frame = [[header dataUsingEncoding:NSUTF8StringEncoding] mutableCopy];
    [frame appendData:body];
    @synchronized (self.toClient) {
        [[self.toClient fileHandleForWriting] writeData:frame];
    }
}

@end

#pragma mark - Tests

/// SDK protocol 4 dispatch tests against a scripted runtime (no CLI or proxy needed). Tool
/// calls, permission prompts, elicitations and slash commands arrive as broadcast session
/// events answered with `session.*.handlePending*` RPCs.
@interface CPProtocolDispatchTests : XCTestCase
@property (nonatomic, strong) CPMockRuntime *runtime;
@property (nonatomic, strong) CPCopilotClient *client;
@end

@implementation CPProtocolDispatchTests

- (void)setUp {
    [super setUp];
    self.runtime = [[CPMockRuntime alloc] init];
    [self.runtime start];
    self.client = [[CPCopilotClient alloc] initWithOptions:nil];
    [self.client connectForTestingWithReadHandle:[self.runtime.toClient fileHandleForReading]
                                     writeHandle:[self.runtime.toRuntime fileHandleForWriting]];
}

- (void)tearDown {
    XCTestExpectation *stopped = [self expectationWithDescription:@"stopped"];
    [self.client stopWithCompletion:^(NSError *error) {
        [stopped fulfill];
    }];
    [self waitForExpectationsWithTimeout:10 handler:nil];
    [[self.runtime.toClient fileHandleForWriting] closeAndReturnError:nil];
    [super tearDown];
}

- (CPCopilotSession *)createSession:(CPSessionConfig *)config {
    __block CPCopilotSession *created = nil;
    XCTestExpectation *done = [self expectationWithDescription:@"session created"];
    [self.client createSession:config completion:^(CPCopilotSession *session, NSError *error) {
        XCTAssertNil(error);
        created = session;
        [done fulfill];
    }];
    [self waitForExpectationsWithTimeout:10 handler:nil];
    return created;
}

- (NSDictionary *)encryptTool:(void (^)(CPToolInvocation *invocation, void (^done)(CPToolResult *)))body {
    NSDictionary *parameters = @{
        @"type": @"object",
        @"properties": @{@"input": @{@"type": @"string", @"description": @"String to encrypt"}},
        @"required": @[@"input"],
    };
    return CPDefineTool(@"encrypt_string", @"Encrypts a string", parameters, body);
}

- (NSDictionary *)toolRequested:(NSString *)sessionId requestId:(NSString *)requestId toolName:(NSString *)toolName {
    return @{@"requestId": requestId, @"sessionId": sessionId, @"toolCallId": @"toolcall_0",
             @"toolName": toolName, @"arguments": @{@"input": @"Hello"}};
}

/// Waits briefly so that events which must not be answered had their chance to be.
- (void)settle {
    [NSThread sleepForTimeInterval:0.3];
}

#pragma mark Session payloads

- (void)testCreatePayloadDeclaresEventPathHandlersAndV32Options {
    CPSessionConfig *config = [[CPSessionConfig alloc] init];
    config.model = @"claude-sonnet-4.5";
    config.tools = @[[self encryptTool:^(CPToolInvocation *invocation, void (^done)(CPToolResult *)) {
        done([CPToolResult successWithText:@"HELLO"]);
    }]];
    config.onPermissionRequest = ^(CPPermissionRequest *request, void (^completion)(CPPermissionDecision *)) {
        completion([CPPermissionDecision approveOnce]);
    };
    config.elicitationHandler = ^(NSDictionary *request, NSString *sessionId, void (^completion)(NSDictionary *)) {
        completion(@{@"action": @"cancel"});
    };
    config.commands = @[CPDefineCommand(@"deploy", @"Deploy", ^(CPCommandContext *context, void (^done)(NSError *)) {
        done(nil);
    })];
    config.mcpServers = @{
        @"deferred": @{@"type": @"local", @"command": @"srv", @"tools": @[@"*"], CPMcpServerDeferToolsKey: CPToolDeferNever},
        @"plain": @{@"type": @"http", @"url": @"https://example.test/mcp", @"tools": @[@"*"]},
    };
    CPExtensionSources *sources = [[CPExtensionSources alloc] init];
    sources.plugins = @NO;
    config.extensionSources = sources;
    config.extensionPaths = @[];

    CPCopilotSession *session = [self createSession:config];
    NSDictionary *create = [self.runtime waitForRequest:@"session.create"];

    XCTAssertEqualObjects(create[@"sessionId"], session.sessionId);
    NSDictionary *tool = create[@"tools"][@"definitions"][0];
    XCTAssertEqualObjects(tool[@"name"], @"encrypt_string");
    XCTAssertEqualObjects(tool[@"hasHandler"], @YES);
    XCTAssertNil(tool[@"_handler"]);
    XCTAssertEqualObjects(create[@"permissions"][@"request"], @YES);
    XCTAssertEqualObjects(create[@"interaction"][@"requestElicitation"], @YES);
    XCTAssertEqualObjects(create[@"interaction"][@"commands"], (@[@{@"name": @"deploy", @"description": @"Deploy"}]));
    XCTAssertEqualObjects(create[@"extensionSources"], @{@"plugins": @NO});
    XCTAssertEqualObjects(create[@"extensionPaths"], @[]);
    XCTAssertEqualObjects(create[@"mcp"][@"servers"][@"deferred"][@"deferTools"], @"never");
    XCTAssertNil(create[@"mcp"][@"servers"][@"plain"][@"deferTools"]);
    XCTAssertNil(create[@"hostPolicyPreCheck"]);
}

- (void)testResumeSendsExtensionPathsOnlyWhenSupplied {
    CPSessionConfig *withPaths = [[CPSessionConfig alloc] init];
    withPaths.extensionPaths = @[];
    XCTestExpectation *first = [self expectationWithDescription:@"first resume"];
    [self.client resumeSession:@"resumed-1" config:withPaths completion:^(CPCopilotSession *session, NSError *error) {
        XCTAssertNil(error);
        [first fulfill];
    }];
    [self waitForExpectationsWithTimeout:10 handler:nil];
    NSDictionary *resumed = [self.runtime waitForRequest:@"session.resume"];
    XCTAssertEqualObjects(resumed[@"extensionPaths"], @[]);
    XCTAssertNil(resumed[@"extensionSources"]);

    CPSessionConfig *withSources = [[CPSessionConfig alloc] init];
    CPExtensionSources *sources = [[CPExtensionSources alloc] init];
    sources.user = @YES;
    sources.project = @NO;
    withSources.extensionSources = sources;
    XCTestExpectation *second = [self expectationWithDescription:@"second resume"];
    [self.client resumeSession:@"resumed-2" config:withSources completion:^(CPCopilotSession *session, NSError *error) {
        XCTAssertNil(error);
        [second fulfill];
    }];
    [self waitForExpectationsWithTimeout:10 handler:nil];
    NSDictionary *again = [self.runtime waitForRequest:@"session.resume"];
    XCTAssertNil(again[@"extensionPaths"]);
    XCTAssertEqualObjects(again[@"extensionSources"], (@{@"user": @YES, @"project": @NO}));
}

#pragma mark External tools

- (void)testExternalToolRequestedRunsHandlerAndAnswersWithResult {
    __block NSString *seenRequestId = nil;
    __block NSDictionary *seenArguments = nil;
    CPSessionConfig *config = [[CPSessionConfig alloc] init];
    config.tools = @[[self encryptTool:^(CPToolInvocation *invocation, void (^done)(CPToolResult *)) {
        seenRequestId = invocation.requestId;
        seenArguments = invocation.arguments;
        done([CPToolResult successWithText:@"HELLO"]);
    }]];
    CPCopilotSession *session = [self createSession:config];

    [self.runtime sendEvent:session.sessionId type:@"external_tool.requested"
                       data:[self toolRequested:session.sessionId requestId:@"req-1" toolName:@"encrypt_string"]];

    NSDictionary *answer = [self.runtime waitForRequest:@"session.tools.handlePendingToolCall"];
    XCTAssertEqualObjects(answer[@"sessionId"], session.sessionId);
    XCTAssertEqualObjects(answer[@"requestId"], @"req-1");
    XCTAssertEqualObjects(answer[@"result"][@"textResultForLlm"], @"HELLO");
    XCTAssertEqualObjects(answer[@"result"][@"resultType"], @"success");
    XCTAssertNil(answer[@"error"]);
    XCTAssertEqualObjects(seenRequestId, @"req-1");
    XCTAssertEqualObjects(seenArguments[@"input"], @"Hello");

    // Arguments sent as JSON text reach the handler parsed.
    NSMutableDictionary *textArguments =
        [[self toolRequested:session.sessionId requestId:@"req-2" toolName:@"encrypt_string"] mutableCopy];
    textArguments[@"arguments"] = @"{\"input\":\"World\"}";
    [self.runtime sendEvent:session.sessionId type:@"external_tool.requested" data:textArguments];
    XCTAssertEqualObjects([self.runtime waitForRequest:@"session.tools.handlePendingToolCall"][@"requestId"], @"req-2");
    XCTAssertEqualObjects(seenArguments[@"input"], @"World");
}

- (void)testFailingToolHandlersAnswerWithError {
    CPSessionConfig *config = [[CPSessionConfig alloc] init];
    config.tools = @[[self encryptTool:^(CPToolInvocation *invocation, void (^done)(CPToolResult *)) {
        if ([invocation.requestId isEqualToString:@"raises"]) {
            [NSException raise:NSInvalidArgumentException format:@"boom"];
        }
        CPToolResult *noResult = nil;
        done(noResult);
    }]];
    CPCopilotSession *session = [self createSession:config];

    [self.runtime sendEvent:session.sessionId type:@"external_tool.requested"
                       data:[self toolRequested:session.sessionId requestId:@"raises" toolName:@"encrypt_string"]];
    NSDictionary *raised = [self.runtime waitForRequest:@"session.tools.handlePendingToolCall"];
    XCTAssertEqualObjects(raised[@"requestId"], @"raises");
    XCTAssertEqualObjects(raised[@"error"], @"boom");
    XCTAssertNil(raised[@"result"]);

    [self.runtime sendEvent:session.sessionId type:@"external_tool.requested"
                       data:[self toolRequested:session.sessionId requestId:@"no-result" toolName:@"encrypt_string"]];
    NSDictionary *empty = [self.runtime waitForRequest:@"session.tools.handlePendingToolCall"];
    XCTAssertEqualObjects(empty[@"requestId"], @"no-result");
    XCTAssertEqualObjects(empty[@"error"], @"Tool handler returned no result");
}

- (void)testToolEventsThisClientDoesNotOwnAreNotAnswered {
    CPSessionConfig *config = [[CPSessionConfig alloc] init];
    config.tools = @[[self encryptTool:^(CPToolInvocation *invocation, void (^done)(CPToolResult *)) {
        done([CPToolResult successWithText:@"HELLO"]);
    }]];
    CPCopilotSession *session = [self createSession:config];
    NSMutableDictionary *noHandler = [[self toolRequested:session.sessionId requestId:@"no-handler"
                                                 toolName:@"encrypt_string"] mutableCopy];
    noHandler[@"hasHandler"] = @NO;

    [self.runtime sendEvent:session.sessionId type:@"external_tool.requested"
                       data:[self toolRequested:session.sessionId requestId:@"other" toolName:@"not_mine"]];
    [self.runtime sendEvent:session.sessionId type:@"external_tool.requested" data:noHandler];
    [self.runtime sendEvent:session.sessionId type:@"external_tool.requested"
                       data:[self toolRequested:session.sessionId requestId:@"mine" toolName:@"encrypt_string"]];

    NSDictionary *answer = [self.runtime waitForRequest:@"session.tools.handlePendingToolCall"];
    XCTAssertEqualObjects(answer[@"requestId"], @"mine");
    [self settle];
    XCTAssertEqual([self.runtime requestsForMethod:@"session.tools.handlePendingToolCall"].count, 1u);
}

- (void)testCompletedEventBeforeAnswerResponseDoesNotBreakTheAnswer {
    __weak CPMockRuntime *runtime = self.runtime;
    self.runtime.responder = ^NSDictionary *(NSString *method, NSDictionary *params) {
        if (![method isEqualToString:@"session.tools.handlePendingToolCall"]) return nil;
        // The runtime settles the call before answering the RPC; another client already won.
        [runtime sendEvent:params[@"sessionId"] type:@"external_tool.completed" data:@{@"requestId": params[@"requestId"]}];
        return @{@"result": @{@"success": @NO}};
    };
    CPSessionConfig *config = [[CPSessionConfig alloc] init];
    config.tools = @[[self encryptTool:^(CPToolInvocation *invocation, void (^done)(CPToolResult *)) {
        done([CPToolResult successWithText:@"HELLO"]);
    }]];
    CPCopilotSession *session = [self createSession:config];

    [self.runtime sendEvent:session.sessionId type:@"external_tool.requested"
                       data:[self toolRequested:session.sessionId requestId:@"race" toolName:@"encrypt_string"]];

    NSDictionary *answer = [self.runtime waitForRequest:@"session.tools.handlePendingToolCall"];
    XCTAssertNotNil(answer[@"result"]);
    [self settle];
    // `success: false` is not an error: no fallback error answer follows.
    XCTAssertEqual([self.runtime requestsForMethod:@"session.tools.handlePendingToolCall"].count, 1u);
}

- (void)testCompletedEventForARunningCallSuppressesTheAnswer {
    __block void (^finish)(CPToolResult *) = nil;
    CPSessionConfig *config = [[CPSessionConfig alloc] init];
    config.tools = @[[self encryptTool:^(CPToolInvocation *invocation, void (^done)(CPToolResult *)) {
        finish = done;
    }]];
    CPCopilotSession *session = [self createSession:config];

    [self.runtime sendEvent:session.sessionId type:@"external_tool.requested"
                       data:[self toolRequested:session.sessionId requestId:@"late" toolName:@"encrypt_string"]];
    [self settle];
    [self.runtime sendEvent:session.sessionId type:@"external_tool.completed" data:@{@"requestId": @"late"}];
    [self settle];
    XCTAssertNotNil(finish);
    if (finish) finish([CPToolResult successWithText:@"TOO LATE"]);
    [self settle];
    XCTAssertEqual([self.runtime requestsForMethod:@"session.tools.handlePendingToolCall"].count, 0u);
}

#pragma mark Tool progress

- (void)testReportProgressIsBestEffortAndStopsAfterCompletion {
    self.runtime.responder = ^NSDictionary *(NSString *method, NSDictionary *params) {
        if (![method isEqualToString:@"session.tools.reportProgress"]) return nil;
        return @{@"error": @{@"code": @(-32601), @"message": @"Unhandled method session.tools.reportProgress"}};
    };
    __block CPToolInvocation *retained = nil;
    __block BOOL progressSettled = NO;
    CPSessionConfig *config = [[CPSessionConfig alloc] init];
    config.tools = @[[self encryptTool:^(CPToolInvocation *invocation, void (^done)(CPToolResult *)) {
        retained = invocation;
        // The completion runs after the runtime's answer (here -32601) and never fails the call.
        [invocation reportProgress:@"encrypting" completion:^{
            progressSettled = YES;
            done([CPToolResult successWithText:@"HELLO"]);
        }];
    }]];
    CPCopilotSession *session = [self createSession:config];

    [self.runtime sendEvent:session.sessionId type:@"external_tool.requested"
                       data:[self toolRequested:session.sessionId requestId:@"req-progress" toolName:@"encrypt_string"]];

    NSDictionary *progress = [self.runtime waitForRequest:@"session.tools.reportProgress"];
    XCTAssertEqualObjects(progress[@"sessionId"], session.sessionId);
    XCTAssertEqualObjects(progress[@"requestId"], @"req-progress");
    XCTAssertEqualObjects(progress[@"message"], @"encrypting");
    // A failing progress RPC never fails the tool call.
    NSDictionary *answer = [self.runtime waitForRequest:@"session.tools.handlePendingToolCall"];
    XCTAssertTrue(progressSettled);
    XCTAssertEqualObjects(answer[@"result"][@"textResultForLlm"], @"HELLO");

    // After the handler completed, reports are dropped and their completion still runs.
    XCTestExpectation *dropped = [self expectationWithDescription:@"dropped report settled"];
    [retained reportProgress:@"after completion" completion:^{
        [dropped fulfill];
    }];
    [self waitForExpectationsWithTimeout:10 handler:nil];
    [retained reportProgress:@"after completion"];
    [self settle];
    XCTAssertEqual([self.runtime requestsForMethod:@"session.tools.reportProgress"].count, 1u);
    // Invocations created outside the SDK report nothing.
    [[[CPToolInvocation alloc] initWithSessionId:@"s" toolCallId:@"t" toolName:@"n" arguments:nil] reportProgress:@"x"];
}

#pragma mark Permissions

- (void)testLegacyPermissionKindsAreSentAsProtocol4Decisions {
    NSDictionary<NSString *, NSNumber *> *kinds = @{
        @"approve": @(CPPermissionKindApproved),
        @"deny": @(CPPermissionKindDeniedByUser),
        @"rules": @(CPPermissionKindDeniedByRules),
        @"session": @(CPPermissionKindApproveForSession),
        @"skip": @(CPPermissionKindNoResult),
    };
    CPSessionConfig *config = [[CPSessionConfig alloc] init];
    config.permissionHandler = ^(NSDictionary *request, NSString *sessionId, void (^completion)(CPPermissionKind)) {
        NSString *marker = request[@"marker"];
        if ([marker isEqualToString:@"raises"]) [NSException raise:NSInvalidArgumentException format:@"handler failed"];
        completion((CPPermissionKind)[kinds[marker] integerValue]);
    };
    CPCopilotSession *session = [self createSession:config];
    NSDictionary *create = [self.runtime waitForRequest:@"session.create"];
    XCTAssertEqualObjects(create[@"permissions"][@"request"], @YES);

    NSArray *expected = @[
        @[@"approve", @{@"kind": @"approve-once"}],
        @[@"deny", @{@"kind": @"reject"}],
        @[@"rules", @{@"kind": @"reject"}],
        @[@"session", @{@"kind": @"approve-for-session"}],
        @[@"raises", @{@"kind": @"user-not-available"}],
    ];
    for (NSArray *pair in expected) {
        [self.runtime sendEvent:session.sessionId type:@"permission.requested"
                           data:@{@"requestId": pair[0],
                                  @"permissionRequest": @{@"kind": @"custom-tool", @"marker": pair[0]}}];
        NSDictionary *answer = [self.runtime waitForRequest:@"session.permissions.handlePendingPermissionRequest"];
        XCTAssertEqualObjects(answer[@"sessionId"], session.sessionId);
        XCTAssertEqualObjects(answer[@"requestId"], pair[0]);
        XCTAssertEqualObjects(answer[@"result"], pair[1]);
    }

    [self.runtime sendEvent:session.sessionId type:@"permission.requested"
                       data:@{@"requestId": @"skip", @"permissionRequest": @{@"kind": @"read", @"marker": @"skip"}}];
    [self.runtime sendEvent:session.sessionId type:@"permission.requested"
                       data:@{@"requestId": @"hook", @"resolvedByHook": @YES,
                              @"permissionRequest": @{@"kind": @"read", @"marker": @"approve"}}];
    [self settle];
    XCTAssertEqual([self.runtime requestsForMethod:@"session.permissions.handlePendingPermissionRequest"].count,
                   expected.count);
}

- (void)testPermissionRequestHandlerReceivesTheRequestAndSendsFeedback {
    __block CPPermissionRequest *seen = nil;
    CPSessionConfig *config = [[CPSessionConfig alloc] init];
    config.onPermissionRequest = ^(CPPermissionRequest *request, void (^completion)(CPPermissionDecision *)) {
        seen = request;
        completion([CPPermissionDecision rejectWithFeedback:@"not now"]);
    };
    CPCopilotSession *session = [self createSession:config];

    [self.runtime sendEvent:session.sessionId type:@"permission.requested"
                       data:@{@"requestId": @"p1", @"agentMode": @"interactive",
                              @"permissionRequest": @{@"kind": @"custom-tool", @"toolCallId": @"tc"},
                              @"promptRequest": @{@"kind": @"custom-tool"}}];

    NSDictionary *answer = [self.runtime waitForRequest:@"session.permissions.handlePendingPermissionRequest"];
    XCTAssertEqualObjects(answer[@"result"], (@{@"kind": @"reject", @"feedback": @"not now"}));
    XCTAssertEqualObjects(seen.requestId, @"p1");
    XCTAssertEqualObjects(seen.sessionId, session.sessionId);
    XCTAssertEqualObjects(seen.kind, @"custom-tool");
    XCTAssertEqualObjects(seen.toolCallId, @"tc");
    XCTAssertEqualObjects(seen.agentMode, @"interactive");
    XCTAssertEqualObjects(seen.promptRequest[@"kind"], @"custom-tool");
}

#pragma mark Elicitation and commands

- (void)testElicitationRequestedAnswersWithTheHandlerResult {
    CPSessionConfig *config = [[CPSessionConfig alloc] init];
    config.elicitationHandler = ^(NSDictionary *request, NSString *sessionId, void (^completion)(NSDictionary *)) {
        if ([request[@"message"] isEqual:@"fail"]) [NSException raise:NSInvalidArgumentException format:@"no"];
        completion(@{@"action": @"accept", @"content": @{@"name": @"Ada"}});
    };
    CPCopilotSession *session = [self createSession:config];

    [self.runtime sendEvent:session.sessionId type:@"elicitation.requested"
                       data:@{@"requestId": @"e1", @"message": @"Who?", @"mode": @"form"}];
    NSDictionary *accepted = [self.runtime waitForRequest:@"session.ui.handlePendingElicitation"];
    XCTAssertEqualObjects(accepted[@"sessionId"], session.sessionId);
    XCTAssertEqualObjects(accepted[@"requestId"], @"e1");
    XCTAssertEqualObjects(accepted[@"result"], (@{@"action": @"accept", @"content": @{@"name": @"Ada"}}));

    [self.runtime sendEvent:session.sessionId type:@"elicitation.requested"
                       data:@{@"requestId": @"e2", @"message": @"fail"}];
    NSDictionary *cancelled = [self.runtime waitForRequest:@"session.ui.handlePendingElicitation"];
    XCTAssertEqualObjects(cancelled[@"requestId"], @"e2");
    XCTAssertEqualObjects(cancelled[@"result"], @{@"action": @"cancel"});
}

- (void)testCommandExecuteAnswersSuccessFailureAndUnknownCommands {
    __block NSString *ranWith = nil;
    CPSessionConfig *config = [[CPSessionConfig alloc] init];
    config.commands = @[
        CPDefineCommand(@"deploy", nil, ^(CPCommandContext *context, void (^done)(NSError *)) {
            ranWith = context.args;
            done(nil);
        }),
        CPDefineCommand(@"broken", nil, ^(CPCommandContext *context, void (^done)(NSError *)) {
            done([NSError errorWithDomain:@"test" code:1 userInfo:@{NSLocalizedDescriptionKey: @"deploy failed"}]);
        }),
    ];
    CPCopilotSession *session = [self createSession:config];
    NSDictionary *create = [self.runtime waitForRequest:@"session.create"];
    XCTAssertEqualObjects(create[@"interaction"][@"commands"][0], (@{@"name": @"deploy", @"description": @""}));

    [self.runtime sendEvent:session.sessionId type:@"command.execute"
                       data:@{@"requestId": @"c1", @"command": @"/deploy prod", @"commandName": @"deploy", @"args": @"prod"}];
    NSDictionary *ok = [self.runtime waitForRequest:@"session.commands.handlePendingCommand"];
    XCTAssertEqualObjects(ok, (@{@"sessionId": session.sessionId, @"requestId": @"c1"}));
    XCTAssertEqualObjects(ranWith, @"prod");

    [self.runtime sendEvent:session.sessionId type:@"command.execute"
                       data:@{@"requestId": @"c2", @"command": @"/broken", @"commandName": @"broken", @"args": @""}];
    NSDictionary *failed = [self.runtime waitForRequest:@"session.commands.handlePendingCommand"];
    XCTAssertEqualObjects(failed[@"requestId"], @"c2");
    XCTAssertEqualObjects(failed[@"error"], @"deploy failed");

    [self.runtime sendEvent:session.sessionId type:@"command.execute"
                       data:@{@"requestId": @"c3", @"command": @"/nope", @"commandName": @"nope", @"args": @""}];
    NSDictionary *unknown = [self.runtime waitForRequest:@"session.commands.handlePendingCommand"];
    XCTAssertEqualObjects(unknown[@"requestId"], @"c3");
    XCTAssertEqualObjects(unknown[@"error"], @"Unknown command: nope");
}

#pragma mark Host policy pre-check

- (void)testHostPolicyPreCheckIsConfiguredOnlyWhenSupportedAndRoutesRequests {
    __block BOOL supported = NO;
    self.runtime.responder = ^NSDictionary *(NSString *method, NSDictionary *params) {
        if (![method isEqualToString:@"session.permissions.getCapabilities"]) return nil;
        NSMutableDictionary *result = [@{@"assistedApproval": @YES, @"bypassPermissions": @NO} mutableCopy];
        if (supported) result[@"hostPolicyPreCheck"] = @YES;
        return @{@"result": result};
    };
    CPHostPolicyPreCheckOptions *options = [[CPHostPolicyPreCheckOptions alloc] init];
    options.policyRevision = 7;
    options.onRequest = ^(CPHostPolicyPreCheckRequest *request,
                          void (^completion)(CPHostPolicyPreCheckResult *, NSError *)) {
        NSString *decision = [request.requestId isEqualToString:@"approve-me"] ? CPHostPolicyPreCheckDecisionApprove
                                                                             : CPHostPolicyPreCheckDecisionDefer;
        completion([CPHostPolicyPreCheckResult resultWithDecision:decision policyRevision:request.policyRevision], nil);
    };
    CPSessionConfig *config = [[CPSessionConfig alloc] init];
    config.hostPolicyPreCheck = options;

    [self createSession:config];
    XCTAssertNotNil([self.runtime waitForRequest:@"session.permissions.getCapabilities"]);
    [self settle];
    XCTAssertEqual([self.runtime requestsForMethod:@"session.permissions.configure"].count, 0u);

    supported = YES;
    CPCopilotSession *session = [self createSession:config];
    NSDictionary *configure = [self.runtime waitForRequest:@"session.permissions.configure"];
    XCTAssertEqualObjects(configure, (@{@"sessionId": session.sessionId,
                                        @"hostPolicyPreCheck": @{@"enabled": @YES, @"policyRevision": @7}}));
    XCTAssertNil([self.runtime requestsForMethod:@"session.create"].lastObject[@"hostPolicyPreCheck"]);

    NSDictionary *approved = [self.runtime request:@"hostPolicy.preCheck"
                                            params:@{@"sessionId": session.sessionId, @"requestId": @"approve-me",
                                                     @"policyRevision": @7, @"permissionRequest": @{@"kind": @"read"},
                                                     @"promptRequest": @{@"kind": @"read"}}];
    XCTAssertEqualObjects(approved[@"result"], (@{@"decision": @"approve", @"policyRevision": @7}));
    // The response echoes the request's numeric id unchanged.
    XCTAssertTrue([approved[@"id"] isKindOfClass:[NSNumber class]]);

    NSDictionary *unknown = [self.runtime request:@"hostPolicy.preCheck"
                                           params:@{@"sessionId": @"missing", @"requestId": @"r", @"policyRevision": @7,
                                                    @"permissionRequest": @{}, @"promptRequest": @{}}];
    XCTAssertEqualObjects(unknown[@"error"][@"code"], @(-32600));
    XCTAssertEqualObjects(unknown[@"error"][@"message"], @"Host policy pre-check owner is unavailable");

    CPCopilotSession *plain = [self createSession:[[CPSessionConfig alloc] init]];
    NSDictionary *noHandler = [self.runtime request:@"hostPolicy.preCheck"
                                             params:@{@"sessionId": plain.sessionId, @"requestId": @"r", @"policyRevision": @7,
                                                      @"permissionRequest": @{}, @"promptRequest": @{}}];
    XCTAssertEqualObjects(noHandler[@"error"][@"code"], @(-32600));
    XCTAssertEqualObjects(noHandler[@"error"][@"message"], @"Host policy pre-check owner is unavailable");
}

#pragma mark Server-scoped RPCs and events

- (void)testRuntimeCommandCatalogAndContextBoardPrompt {
    self.runtime.responder = ^NSDictionary *(NSString *method, NSDictionary *params) {
        if ([method isEqualToString:@"commands.list"]) {
            return @{@"result": @{@"commands": @[@{@"name": @"add-dir", @"description": @"Add a directory",
                                                    @"kind": @"builtin", @"allowDuringAgentExecution": @YES}]}};
        }
        if ([method isEqualToString:@"contextBoard.getConsolidationPrompt"]) {
            return @{@"result": @{@"prompt": @"Consolidate the board."}};
        }
        return nil;
    };

    __block NSArray *commands = nil;
    XCTestExpectation *listed = [self expectationWithDescription:@"listed"];
    [self.client listCommandsIncludingUnavailable:@YES forgeAgentEnabled:nil completion:^(NSArray *result, NSError *error) {
        XCTAssertNil(error);
        commands = result;
        [listed fulfill];
    }];
    [self waitForExpectationsWithTimeout:10 handler:nil];
    XCTAssertEqualObjects([self.runtime waitForRequest:@"commands.list"], @{@"includeUnavailable": @YES});
    XCTAssertEqualObjects(commands.firstObject[@"name"], @"add-dir");

    __block NSString *prompt = nil;
    XCTestExpectation *fetched = [self expectationWithDescription:@"prompt"];
    [self.client getContextBoardConsolidationPromptWithCompletion:^(NSString *result, NSError *error) {
        XCTAssertNil(error);
        prompt = result;
        [fetched fulfill];
    }];
    [self waitForExpectationsWithTimeout:10 handler:nil];
    XCTAssertEqualObjects(prompt, @"Consolidate the board.");
    XCTAssertEqualObjects([self.runtime waitForRequest:@"contextBoard.getConsolidationPrompt"], @{});
}

- (void)testEventEnvelopeExposesOccurredAtAndProgressMessage {
    CPSessionEvent *forwarded = [[CPSessionEvent alloc] initWithEnvelope:@{
        @"id": @"e1", @"timestamp": @"2026-11-25T10:00:01Z", @"occurredAt": @"2026-11-25T10:00:00Z",
        @"type": CPEventTypeToolExecutionProgress,
        @"data": @{@"toolCallId": @"toolcall_0", @"progressMessage": @"encrypting"},
    }];
    XCTAssertEqualObjects(forwarded.occurredAt, @"2026-11-25T10:00:00Z");
    XCTAssertEqualObjects(forwarded.toolCallId, @"toolcall_0");
    XCTAssertEqualObjects(forwarded.progressMessage, @"encrypting");

    CPSessionEvent *live = [[CPSessionEvent alloc] initWithEnvelope:@{@"id": @"e2", @"type": @"session.idle", @"data": @{}}];
    XCTAssertNil(live.occurredAt);
}

@end
