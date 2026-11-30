/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

// Protocol conformance client for the Objective-C SDK. Implements every scenario of
// test/conformance/README.md with the SDK's public API and prints one
// `CONFORMANCE_RESULT <json>` line. Build it with conformance/build.sh, then run it through
// the runner from the objc/ directory:
//
//     node ../test/conformance/run.mjs --scenario all -- bash conformance/client.sh

#import <Foundation/Foundation.h>
#import "CPCopilotClient.h"
#import "CPCopilotSession.h"
#import "CPDefineTool.h"
#import "CPTypes.h"

static NSString * const kModel = @"claude-sonnet-4.5";
static NSString * const kToolPrompt = @"Use encrypt_string to encrypt this string: Hello";
static NSString * const kAskUserPrompt =
    @"Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing.";

static NSArray<NSString *> *CPConformanceScenarios(void) {
    return @[@"tools", @"permission-reject", @"tool-progress", @"ask-user"];
}

#pragma mark - Recorder

/// Thread-safe record of what the scenario observed, serialized as the result JSON.
@interface CPConformanceRecorder : NSObject
- (instancetype)initWithScenario:(NSString *)scenario;
- (void)toolCalled:(NSString *)name arguments:(NSDictionary *)arguments;
- (void)permissionRequested:(NSString *)kind;
- (void)userInputRequested:(NSString *)question;
/// Keeps the first error.
- (void)fail:(NSString *)message;
- (void)markSent;
- (void)recordEvent:(CPSessionEvent *)event;
/// Waits until the turn's `session.idle`; NO on timeout.
- (BOOL)waitForIdleWithTimeout:(NSTimeInterval)seconds;
- (NSString *)json;
@end

@implementation CPConformanceRecorder {
    NSString *_scenario;
    NSMutableArray *_toolCalls;
    NSMutableArray *_permissionRequests;
    NSMutableArray *_progressMessages;
    NSMutableArray *_userInputRequests;
    NSString *_finalMessage;
    NSString *_error;
    BOOL _sent;
    BOOL _idle;
    dispatch_semaphore_t _idleSignal;
}

- (instancetype)initWithScenario:(NSString *)scenario {
    self = [super init];
    if (self) {
        _scenario = [scenario copy];
        _toolCalls = [NSMutableArray array];
        _permissionRequests = [NSMutableArray array];
        _progressMessages = [NSMutableArray array];
        _userInputRequests = [NSMutableArray array];
        _finalMessage = @"";
        _idleSignal = dispatch_semaphore_create(0);
    }
    return self;
}

- (void)toolCalled:(NSString *)name arguments:(NSDictionary *)arguments {
    @synchronized (self) {
        [_toolCalls addObject:@{@"name": name ?: @"", @"arguments": arguments ?: @{}}];
    }
}

- (void)permissionRequested:(NSString *)kind {
    @synchronized (self) {
        [_permissionRequests addObject:@{@"kind": kind ?: @""}];
    }
}

- (void)userInputRequested:(NSString *)question {
    @synchronized (self) {
        [_userInputRequests addObject:@{@"question": question ?: @""}];
    }
}

- (void)fail:(NSString *)message {
    @synchronized (self) {
        if (!_error) _error = [message copy];
    }
}

- (void)markSent {
    @synchronized (self) {
        _sent = YES;
    }
}

- (void)recordEvent:(CPSessionEvent *)event {
    // Sub-agent events never end the main turn.
    if (event.agentId.length > 0) return;
    BOOL becameIdle = NO;
    @synchronized (self) {
        NSString *type = event.type;
        if ([type isEqualToString:@"assistant.message"]) {
            _finalMessage = event.content ?: @"";
        } else if ([type isEqualToString:CPEventTypeToolExecutionProgress]) {
            if (event.progressMessage) [_progressMessages addObject:event.progressMessage];
        } else if ([type isEqualToString:@"session.error"]) {
            if (!_error) _error = [NSString stringWithFormat:@"session.error: %@", event.message ?: @""];
        } else if ([type isEqualToString:@"session.idle"] && _sent && !_idle) {
            _idle = YES;
            becameIdle = YES;
        }
    }
    if (becameIdle) dispatch_semaphore_signal(_idleSignal);
}

- (BOOL)waitForIdleWithTimeout:(NSTimeInterval)seconds {
    dispatch_time_t deadline = dispatch_time(DISPATCH_TIME_NOW, (int64_t)(seconds * NSEC_PER_SEC));
    return dispatch_semaphore_wait(_idleSignal, deadline) == 0;
}

- (NSString *)json {
    NSDictionary *result = nil;
    @synchronized (self) {
        result = @{
            @"scenario": _scenario,
            @"toolCalls": [_toolCalls copy],
            @"permissionRequests": [_permissionRequests copy],
            @"progressMessages": [_progressMessages copy],
            @"userInputRequests": [_userInputRequests copy],
            @"finalMessage": _finalMessage,
            @"error": _error ?: (id)[NSNull null],
        };
    }
    NSData *data = [NSJSONSerialization isValidJSONObject:result]
        ? [NSJSONSerialization dataWithJSONObject:result options:0 error:nil]
        : nil;
    NSString *text = data ? [[NSString alloc] initWithData:data encoding:NSUTF8StringEncoding] : nil;
    if (text) return text;
    NSData *scenario = [NSJSONSerialization dataWithJSONObject:@[_scenario] options:0 error:nil];
    NSString *quoted = [[NSString alloc] initWithData:scenario encoding:NSUTF8StringEncoding];
    quoted = [quoted substringWithRange:NSMakeRange(1, quoted.length - 2)];
    return [NSString stringWithFormat:
        @"{\"scenario\":%@,\"toolCalls\":[],\"permissionRequests\":[],\"progressMessages\":[],"
        @"\"userInputRequests\":[],\"finalMessage\":\"\",\"error\":\"could not encode the result\"}", quoted];
}

@end

#pragma mark - Scenario

/// Runs `body` and waits until it calls `done`; NO when `seconds` pass first.
static BOOL CPConformanceAwait(NSTimeInterval seconds, void (^body)(dispatch_block_t done)) {
    dispatch_semaphore_t semaphore = dispatch_semaphore_create(0);
    body(^{
        dispatch_semaphore_signal(semaphore);
    });
    dispatch_time_t deadline = dispatch_time(DISPATCH_TIME_NOW, (int64_t)(MAX(seconds, 1) * NSEC_PER_SEC));
    return dispatch_semaphore_wait(semaphore, deadline) == 0;
}

static NSString *CPConformanceDescribe(NSError *error) {
    NSString *message = error.localizedDescription.length > 0 ? error.localizedDescription : @"unknown error";
    if ([error.domain isEqualToString:@"CPJsonRpcErrorDomain"] && error.code != -1) {
        return [NSString stringWithFormat:@"JSON-RPC error %ld: %@", (long)error.code, message];
    }
    return message;
}

/// The `encrypt_string` tool of the tool scenarios: records the call and returns `HELLO`.
static NSDictionary *CPConformanceEncryptTool(NSString *scenario, CPConformanceRecorder *recorder) {
    BOOL reportsProgress = [scenario isEqualToString:@"tool-progress"];
    NSDictionary *parameters = @{
        @"type": @"object",
        @"properties": @{@"input": @{@"type": @"string", @"description": @"String to encrypt"}},
        @"required": @[@"input"],
    };
    return CPDefineTool(@"encrypt_string", @"Encrypts a string", parameters,
        ^(CPToolInvocation *invocation, void (^done)(CPToolResult *result)) {
            [recorder toolCalled:invocation.toolName arguments:invocation.arguments ?: @{}];
            if (!reportsProgress) {
                done([CPToolResult successWithText:@"HELLO"]);
                return;
            }
            // Best effort: the completion also runs when the runtime lacks
            // session.tools.reportProgress, and the report reaches the runtime before the result.
            [invocation reportProgress:@"encrypting" completion:^{
                done([CPToolResult successWithText:@"HELLO"]);
            }];
        });
}

static void CPConformanceRun(NSString *scenario, NSDictionary<NSString *, NSString *> *environment,
                             CPConformanceRecorder *recorder) {
    NSString *cliPath = environment[@"COPILOT_CLI_PATH"];
    if (cliPath.length == 0) {
        [recorder fail:@"COPILOT_CLI_PATH is not set"];
        return;
    }
    NSString *workDir = environment[@"CONFORMANCE_WORK_DIR"];
    if (workDir.length == 0) {
        [recorder fail:@"CONFORMANCE_WORK_DIR is not set"];
        return;
    }
    // Report our own timeout before the runner's per-scenario limit kills the process.
    double limit = [environment[@"CONFORMANCE_TIMEOUT_SECONDS"] doubleValue];
    if (limit <= 0) limit = 180;
    NSTimeInterval waitSeconds = MAX(10, limit - 20);
    NSDate *deadline = [NSDate dateWithTimeIntervalSinceNow:waitSeconds];

    // Spawn the CLI over stdio with the inherited environment (the runner's proxy settings,
    // fake tokens and isolated COPILOT_HOME): no token, no environment override.
    CPCopilotClientOptions *options = [CPCopilotClientOptions defaultOptions];
    options.cliPath = cliPath;
    options.cwd = workDir;
    CPCopilotClient *client = [[CPCopilotClient alloc] initWithOptions:options];

    __block NSError *failure = nil;
    BOOL finished = CPConformanceAwait([deadline timeIntervalSinceNow], ^(dispatch_block_t done) {
        [client startWithCompletion:^(NSError *error) {
            failure = error;
            done();
        }];
    });
    if (!finished || failure) {
        [recorder fail:finished ? CPConformanceDescribe(failure) : @"timed out waiting for the client to start"];
    } else {
        CPSessionConfig *config = [[CPSessionConfig alloc] init];
        config.model = kModel;
        config.workingDirectory = workDir;
        BOOL reject = [scenario isEqualToString:@"permission-reject"];
        config.onPermissionRequest = ^(CPPermissionRequest *request,
                                       void (^completion)(CPPermissionDecision *decision)) {
            [recorder permissionRequested:request.kind];
            completion(reject ? [CPPermissionDecision reject] : [CPPermissionDecision approveOnce]);
        };
        if ([scenario isEqualToString:@"ask-user"]) {
            config.userInputHandler = ^(CPUserInputRequest *request, NSString *sessionId,
                                        void (^completion)(CPUserInputResponse *response)) {
                [recorder userInputRequested:request.question ?: @""];
                CPUserInputResponse *response = [[CPUserInputResponse alloc] init];
                response.answer = @"Option A";
                response.wasFreeform = NO;
                completion(response);
            };
        } else {
            config.tools = @[CPConformanceEncryptTool(scenario, recorder)];
        }

        __block CPCopilotSession *session = nil;
        finished = CPConformanceAwait([deadline timeIntervalSinceNow], ^(dispatch_block_t done) {
            [client createSession:config completion:^(CPCopilotSession *created, NSError *error) {
                session = created;
                failure = error;
                done();
            }];
        });
        if (!finished || !session) {
            [recorder fail:finished ? CPConformanceDescribe(failure) : @"timed out waiting for session.create"];
        } else {
            [session onEvent:^(CPSessionEvent *event) {
                [recorder recordEvent:event];
            }];
            [recorder markSent];
            CPMessageOptions *message = [[CPMessageOptions alloc] init];
            message.prompt = [scenario isEqualToString:@"ask-user"] ? kAskUserPrompt : kToolPrompt;
            failure = nil;
            finished = CPConformanceAwait([deadline timeIntervalSinceNow], ^(dispatch_block_t done) {
                [session send:message completion:^(NSString *messageId, NSError *error) {
                    failure = error;
                    done();
                }];
            });
            if (finished && failure) {
                [recorder fail:CPConformanceDescribe(failure)];
            } else if (![recorder waitForIdleWithTimeout:MAX(1, [deadline timeIntervalSinceNow])]) {
                [recorder fail:[NSString stringWithFormat:@"timed out after %.0fs waiting for session.idle",
                                                          waitSeconds]];
            }
            CPConformanceAwait(10, ^(dispatch_block_t done) {
                [session disconnectWithCompletion:^(NSError *error) {
                    done();
                }];
            });
        }
    }

    // Stops the client and the CLI it spawned.
    CPConformanceAwait(30, ^(dispatch_block_t done) {
        [client stopWithCompletion:^(NSError *error) {
            done();
        }];
    });
}

int main(int argc, const char *argv[]) {
    @autoreleasepool {
        NSDictionary<NSString *, NSString *> *environment = [[NSProcessInfo processInfo] environment];
        NSString *scenario = environment[@"CONFORMANCE_SCENARIO"] ?: @"";
        CPConformanceRecorder *recorder = [[CPConformanceRecorder alloc] initWithScenario:scenario];
        if ([CPConformanceScenarios() containsObject:scenario]) {
            @try {
                CPConformanceRun(scenario, environment, recorder);
            } @catch (NSException *exception) {
                [recorder fail:[NSString stringWithFormat:@"%@: %@", exception.name, exception.reason ?: @""]];
            }
        } else {
            [recorder fail:[NSString stringWithFormat:@"unknown scenario \"%@\"; expected one of %@", scenario,
                                                      [CPConformanceScenarios() componentsJoinedByString:@", "]]];
        }
        NSString *line = [NSString stringWithFormat:@"CONFORMANCE_RESULT %@\n", [recorder json]];
        [[NSFileHandle fileHandleWithStandardOutput] writeData:[line dataUsingEncoding:NSUTF8StringEncoding]];
    }
    return 0;
}
