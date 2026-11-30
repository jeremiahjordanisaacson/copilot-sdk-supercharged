/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

#import <Foundation/Foundation.h>
#import "CPTypes.h"

NS_ASSUME_NONNULL_BEGIN

/// Block called for each session event.
typedef void (^CPSessionEventHandler)(CPSessionEvent *event);

/// A conversation session with the Copilot CLI.
///
/// Created via `[CPCopilotClient createSession:completion:]` or
/// `[CPCopilotClient resumeSession:config:completion:]`.
///
/// Use `-send:completion:` to send messages asynchronously (events arrive via handlers),
/// or `-sendAndWait:timeout:completion:` to block until the assistant responds.
@interface CPCopilotSession : NSObject

/// The unique session identifier assigned by the server.
@property (nonatomic, copy, readonly) NSString *sessionId;

/// The workspace path for infinite sessions, or nil.
@property (nonatomic, copy, readonly, nullable) NSString *workspacePath;

/// Registers a block to receive all session events.
/// Returns a handler ID that can be passed to `-removeHandler:`.
- (NSInteger)onEvent:(CPSessionEventHandler)handler;

/// Registers a block to receive only events of the given type.
/// Returns a handler ID that can be passed to `-removeHandler:`.
- (NSInteger)onEventType:(NSString *)eventType handler:(CPSessionEventHandler)handler;

/// Removes a previously registered event handler.
- (void)removeHandler:(NSInteger)handlerId;

/// Sends a message to the session. The completion block receives a message ID or error.
/// Responses arrive asynchronously via event handlers.
- (void)send:(CPMessageOptions *)options
  completion:(void (^)(NSString * _Nullable messageId, NSError * _Nullable error))completion;

/// Sends a message and waits (up to `timeoutMs` milliseconds) until the session becomes idle.
/// If `timeoutMs` is 0, defaults to 60000ms.
/// The completion block receives the final assistant message content or an error.
- (void)sendAndWait:(CPMessageOptions *)options
            timeout:(NSTimeInterval)timeoutMs
         completion:(void (^)(NSString * _Nullable content, NSError * _Nullable error))completion;

/// Aborts the currently processing message in this session.
/// Failures (for example an unknown session) are reported as errors.
- (void)abortWithCompletion:(void (^)(NSError * _Nullable error))completion;

/// Disconnects this session from the server (`session.detach`). On-disk session state is
/// kept, so the session can be resumed later.
- (void)disconnectWithCompletion:(void (^)(NSError * _Nullable error))completion;

/// Releases this session on the server with `session.detach` (falling back to
/// `session.destroy` on CLIs that predate it) and drops its GitHub token provider.
/// The session stays resumable.
- (void)detachWithCompletion:(void (^)(NSError * _Nullable error))completion;

/// Retrieves metadata for this session.
- (void)getMetadataWithCompletion:(void (^)(NSDictionary<NSString *, id> * _Nullable metadata,
                                            NSError * _Nullable error))completion;

/// Changes the Auto routing tier (`CPAutoTierFast`, ...) without changing the selected model
/// (`session.model.switchAutoTier`). Pass nil to return to provider-default routing.
- (void)setAutoTier:(nullable NSString *)autoTier
         completion:(void (^)(NSError * _Nullable error))completion;

/// Requests a permission mode (`CPPermissionModeManual`, `CPPermissionModeAssisted`,
/// `CPPermissionModeAllowAll`) via `session.permissions.setMode`. When managed policy refuses
/// the change, `result.success` is NO and `result.reason` is `CPPermissionModeRefusalReasonManagedPolicy`.
- (void)setPermissionMode:(NSString *)mode
               completion:(void (^)(CPPermissionModeResult * _Nullable result,
                                    NSError * _Nullable error))completion;

/// Returns the effective managed settings snapshot (`session.managedSettings.get`).
/// Read a Policy Helper failure from it with `+[CPPolicyHelperFailure failureFromDictionary:]`.
- (void)getManagedSettingsWithCompletion:(void (^)(NSDictionary<NSString *, id> * _Nullable settings,
                                                   NSError * _Nullable error))completion;

/// Re-runs the managed-settings Policy Helper (`session.managedSettings.recheckPolicyHelper`).
- (void)recheckPolicyHelperWithCompletion:(void (^)(NSDictionary<NSString *, id> * _Nullable result,
                                                    NSError * _Nullable error))completion;

#pragma mark - Tools and Permissions RPCs (experimental)

/// Reports progress for a pending external tool call (`session.tools.reportProgress`). Tool
/// handlers normally use `-[CPToolInvocation reportProgress:]`, which never fails; this raw
/// wrapper reports errors, including method-not-found on runtimes without the method.
/// `requestId` is the `requestId` of the `external_tool.requested` event.
- (void)reportToolProgressForRequest:(NSString *)requestId
                             message:(NSString *)message
                          completion:(void (^)(NSError * _Nullable error))completion;

/// Returns the session's permission capabilities (`session.permissions.getCapabilities`).
- (void)getPermissionCapabilitiesWithCompletion:(void (^)(CPPermissionsCapabilities * _Nullable capabilities,
                                                          NSError * _Nullable error))completion;

/// Applies a patch of permission policy fields (`session.permissions.configure`). Every
/// `PermissionsConfigureParams` field is optional and only the given keys are sent, for example
/// `@{@"hostPolicyPreCheck": @{@"enabled": @YES, @"policyRevision": @1}}`,
/// `approveAllToolPermissionRequests`, `approveAllReadPermissionRequests`,
/// `assistedApprovalInstructions`, or `hostPolicyPermissionHandler`. The completion receives
/// the runtime's `success` flag.
- (void)configurePermissions:(NSDictionary<NSString *, id> *)params
                  completion:(void (^)(BOOL success, NSError * _Nullable error))completion;

@end

NS_ASSUME_NONNULL_END
