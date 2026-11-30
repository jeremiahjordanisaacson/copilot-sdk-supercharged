---------------------------------------------------------------------------------------------
--  Copyright (c) Microsoft Corporation. All rights reserved.
---------------------------------------------------------------------------------------------

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Copilot Session management.
--
-- A 'CopilotSession' represents a single conversation session with the
-- Copilot CLI. It supports sending messages, subscribing to events,
-- registering tools, and handling permission\/user-input\/hook requests.
module Copilot.Session
  ( -- * Session type
    CopilotSession
  , newCopilotSession
  , sessionId
  , workspacePath

    -- * Errors
  , SessionError (..)

    -- * Sending messages
  , send
  , sendAndWait

    -- * Session controls
  , switchAutoTier
  , detachSession
  , recheckPolicyHelper
  , setPermissionMode

    -- * Event subscription
  , onSessionEvent
  , dispatchSessionEvent

    -- * Tool registration (internal)
  , registerSessionTools
  , getSessionToolHandler

    -- * Tool progress (experimental)
  , reportToolProgress
  , toolRequestId

    -- * Permission capabilities and configuration
  , getPermissionsCapabilities
  , configurePermissions

    -- * Permission / user-input / hooks handlers (internal)
  , registerSessionPermissionHandler
  , registerSessionUserInputHandler
  , registerSessionUserInputImageHandler
  , registerSessionHooks
  , handleSessionPermissionRequest
  , handleSessionUserInputRequest
  , handleSessionUserInputImageRequest
  , handleSessionHooksInvoke

    -- * Elicitation / commands / MCP auth / host policy (internal)
  , registerSessionElicitationHandler
  , registerSessionCommands
  , registerSessionMcpAuthHandler
  , registerSessionHostPolicyPreCheck
  , getSessionHostPolicyPreCheck
  , markSessionDisconnected

    -- * Shell authentication / memory store handlers (internal)
  , registerSessionShellAuthenticationHandler
  , handleSessionShellAuthenticationRequest
  , registerSessionStoreMemoryHandler
  , handleSessionStoreMemory

    -- * Exit plan mode (internal)
  , registerExitPlanModeHandler
  , handleExitPlanModeRequest

    -- * Trace context (internal)
  , registerTraceContextProvider
  , injectTraceContext

    -- * Release callbacks (internal)
  , addSessionCloseCallback
  , runSessionCloseCallbacks

    -- * Lifecycle
  , destroySession
  , abortSession
  , getMessages
  , getMetadata
  ) where

import           Control.Concurrent        (forkIO, killThread, threadDelay)
import           Control.Concurrent.STM    (atomically, check, newEmptyTMVarIO, newTVarIO, orElse,
                                            readTMVar, readTVar, tryPutTMVar, writeTVar)
import           Control.Exception         (ErrorCall (..), SomeException, bracket_, catch, evaluate,
                                            finally, fromException, try, throwIO, Exception,
                                            displayException)
import           Control.Monad             (forM_, unless, void, when)
import           Data.Aeson                (Value (..), object, (.=), (.:), (.:?), withObject)
import qualified Data.Aeson                as Aeson
import           Data.Aeson.Key            (fromText)
import qualified Data.Aeson.KeyMap         as KM
import           Data.Aeson.Types          (Pair, parseJSON, parseMaybe)
import qualified Data.ByteString.Lazy      as LBS
import           Data.IORef
import qualified Data.Map.Strict           as Map
import           Data.Maybe                (fromMaybe)
import           Data.Text                 (Text)
import qualified Data.Text                 as T
import           Data.Unique               (Unique, newUnique)
import           System.IO.Unsafe          (unsafePerformIO)

import           Copilot.JsonRpc           (JsonRpcClient, JsonRpcError (..),
                                            sendRequest)
import           Copilot.Types

-- ============================================================================
-- Session Error
-- ============================================================================

-- | Errors raised by session operations: a failed request, a 'sendAndWait'
-- timeout (in milliseconds), or a @session.error@ event (message and stack).
data SessionError
  = SessionRpcError Text
  | SessionTimeout Int
  | SessionErrorEvent Text (Maybe Text)
  deriving (Show)

instance Exception SessionError

-- ============================================================================
-- Session Type
-- ============================================================================

-- | A single conversation session with the Copilot CLI.
data CopilotSession = CopilotSession
  { csSessionId         :: !Text
  , csWorkspacePath     :: !(Maybe Text)
  , csJsonRpc           :: !JsonRpcClient
  , csEventHandlers     :: !(IORef [SessionEventHandler])
  , csToolHandlers      :: !(IORef (Map.Map Text ToolHandler))
  , csPermissionHandler :: !(IORef (Maybe PermissionHandler))
  , csUserInputHandler  :: !(IORef (Maybe UserInputHandler))
  , csUserInputImageHandler :: !(IORef (Maybe UserInputImageHandler))
  , csHooks             :: !(IORef (Maybe SessionHooks))
  , csExitPlanModeHandler :: !(IORef (Maybe ExitPlanModeHandler))
  , csTraceContextProvider :: !(IORef (Maybe TraceContextProvider))
  , csShellAuthHandler  :: !(IORef (Maybe ShellAuthenticationHandler))
  , csStoreMemoryHandler :: !(IORef (Maybe StoreMemoryHandler))
  , csCloseCallbacks    :: !(IORef [IO ()])
  , csPendingTools      :: !(IORef (Map.Map Text Unique))  -- ^ Tool calls in flight, by request ID
  , csElicitationHandler :: !(IORef (Maybe ElicitationHandler))
  , csCommandHandlers   :: !(IORef (Map.Map Text CommandHandler))
  , csMcpAuthHandler    :: !(IORef (Maybe McpAuthHandler))
  , csHostPolicyPreCheck :: !(IORef (Maybe HostPolicyPreCheckHandler))
  , csDisconnected      :: !(IORef Bool)
  }

-- | Create a new session.
newCopilotSession :: Text -> JsonRpcClient -> Maybe Text -> IO CopilotSession
newCopilotSession sid rpc wsp = do
  handlers   <- newIORef []
  toolH      <- newIORef Map.empty
  permH      <- newIORef Nothing
  userInputH <- newIORef Nothing
  userInputImageH <- newIORef Nothing
  hooksRef   <- newIORef Nothing
  exitPlanH  <- newIORef Nothing
  traceCtxP  <- newIORef Nothing
  shellAuthH <- newIORef Nothing
  memoryH    <- newIORef Nothing
  closeCbs   <- newIORef []
  pendingTools <- newIORef Map.empty
  elicitationH <- newIORef Nothing
  commandHs  <- newIORef Map.empty
  mcpAuthH   <- newIORef Nothing
  hostPolicyH <- newIORef Nothing
  disconnected <- newIORef False
  pure CopilotSession
    { csSessionId         = sid
    , csWorkspacePath     = wsp
    , csJsonRpc           = rpc
    , csEventHandlers     = handlers
    , csToolHandlers      = toolH
    , csPermissionHandler = permH
    , csUserInputHandler  = userInputH
    , csUserInputImageHandler = userInputImageH
    , csHooks             = hooksRef
    , csExitPlanModeHandler = exitPlanH
    , csTraceContextProvider = traceCtxP
    , csShellAuthHandler  = shellAuthH
    , csStoreMemoryHandler = memoryH
    , csCloseCallbacks    = closeCbs
    , csPendingTools      = pendingTools
    , csElicitationHandler = elicitationH
    , csCommandHandlers   = commandHs
    , csMcpAuthHandler    = mcpAuthH
    , csHostPolicyPreCheck = hostPolicyH
    , csDisconnected      = disconnected
    }

-- | Get the session ID.
sessionId :: CopilotSession -> Text
sessionId = csSessionId

-- | Get the workspace path (when infinite sessions are enabled).
workspacePath :: CopilotSession -> Maybe Text
workspacePath = csWorkspacePath

-- ============================================================================
-- Sending Messages
-- ============================================================================

-- | Send a message to the session.
-- Returns the message ID.
--
-- 'moSource' and 'moClientTurnId' are sent as @source@ and @clientTurnId@;
-- 'moResponseSchema' requests structured output (see
-- 'structuredResponseFormat'). The legacy 'moResponseFormat' is not sent.
send :: CopilotSession -> MessageOptions -> IO Text
send session opts = do
  let reqParams = object $ filter ((/= Null) . snd)
        [ "sessionId"      .= csSessionId session
        , "prompt"         .= moPrompt opts
        , "attachments"    .= moAttachments opts
        , "mode"           .= moMode opts
        , "agentMode"      .= moAgentMode opts
        , "displayPrompt"  .= moDisplayPrompt opts
        , "requestHeaders" .= moRequestHeaders opts
        , "imageOptions"   .= moImageOptions opts
        , "source"         .= moSource opts
        , "clientTurnId"   .= moClientTurnId opts
        , "responseFormat" .= (structuredResponseFormat <$> moResponseSchema opts)
        ]
  result <- sendRequest (csJsonRpc session) "session.send" reqParams
  case result of
    Left err -> throwIO $ SessionRpcError (jreMessage err)
    Right val -> do
      let mMsgId = parseMaybe (withObject "" $ \o -> o .: "messageId") val :: Maybe Text
      case mMsgId of
        Just mid -> pure mid
        Nothing  -> throwIO $ SessionRpcError "No messageId in send response"

-- | Send a message and wait for the session to become idle.
--
-- Returns the last @assistant.message@ event received, or 'Nothing' if none
-- was emitted before the session went idle. A @session.error@ event raises
-- 'SessionErrorEvent'.
--
-- The timeout is in microseconds (default: 60 seconds = 60000000).
sendAndWait :: CopilotSession -> MessageOptions -> Maybe Int -> IO (Maybe SessionEvent)
sendAndWait session opts mTimeout = do
  let timeoutUs = maybe 60000000 id mTimeout

  -- The first idle or error event settles the wait.
  outcome <- newEmptyTMVarIO
  lastMsgRef <- newIORef (Nothing :: Maybe SessionEvent)

  -- Subscribe to events BEFORE sending to avoid race conditions
  let handler evt = do
        case seType evt of
          "assistant.message" -> writeIORef lastMsgRef (Just evt)
          "session.idle"      -> atomically $ void $ tryPutTMVar outcome Nothing
          "session.error"     -> do
            let mMsg = parseMaybe (withObject "" $ \o -> o .: "message") (seData evt) :: Maybe Text
                mStack = parseMaybe (withObject "" $ \o -> o .:? "stack") (seData evt) :: Maybe (Maybe Text)
            atomically $ void $ tryPutTMVar outcome $
              Just (SessionErrorEvent (maybe "session error" id mMsg) (maybe Nothing id mStack))
          _ -> pure ()

  unsubscribe <- onSessionEvent session handler

  flip finally unsubscribe $ do
    -- Send the message
    sendResult <- try $ send session opts
    case sendResult of
      Left (e :: SomeException) -> throwIO $ SessionRpcError (T.pack $ show e)
      Right _ -> pure ()

    -- Wait for idle, error, or timeout in one STM transaction, so a signal
    -- that arrives as the deadline passes is never lost.
    deadline <- newTVarIO False
    timer <- forkIO $ threadDelay timeoutUs >> atomically (writeTVar deadline True)
    result <- atomically
      ((Just <$> readTMVar outcome) `orElse` (readTVar deadline >>= check >> pure Nothing))
      `finally` killThread timer

    case result of
      Nothing -> throwIO $ SessionTimeout (timeoutUs `div` 1000)
      Just (Just err) -> throwIO (err :: SessionError)
      Just Nothing -> readIORef lastMsgRef

-- ============================================================================
-- Event Subscription
-- ============================================================================

-- | Subscribe to session events.
-- Returns an IO action that unsubscribes when called.
onSessionEvent :: CopilotSession -> SessionEventHandler -> IO (IO ())
onSessionEvent session handler = do
  -- Use an IORef as a unique "alive" flag for this subscription
  aliveRef <- newIORef True
  let wrappedHandler evt = do
        alive <- readIORef aliveRef
        when alive $ handler evt
  modifyIORef (csEventHandlers session) (wrappedHandler :)
  pure $ writeIORef aliveRef False

-- | Dispatch an event to all registered handlers. (Internal)
--
-- Protocol 4 broadcast requests (@external_tool.requested@,
-- @permission.requested@, @elicitation.requested@, @command.execute@,
-- @mcp.oauth_required@) are first answered by this session's handlers on
-- their own threads, so the transport's reader never waits on a handler.
dispatchSessionEvent :: CopilotSession -> SessionEvent -> IO ()
dispatchSessionEvent session evt = do
  handleBroadcastEvent session evt
  handlers <- readIORef (csEventHandlers session)
  forM_ handlers $ \h ->
    catch (h evt) (\(_ :: SomeException) -> pure ())

-- ============================================================================
-- Tool Registration
-- ============================================================================

-- | Register tools for this session. (Internal)
registerSessionTools :: CopilotSession -> [Tool] -> IO ()
registerSessionTools session tools = do
  let m = Map.fromList [ (toolName t, toolHandler t) | t <- tools ]
  writeIORef (csToolHandlers session) m

-- | Get a tool handler by name. (Internal)
getSessionToolHandler :: CopilotSession -> Text -> IO (Maybe ToolHandler)
getSessionToolHandler session name = do
  handlers <- readIORef (csToolHandlers session)
  pure $ Map.lookup name handlers

-- ============================================================================
-- Protocol 4 broadcast requests
-- ============================================================================

-- | Answer the broadcast request carried by a session event, if any. Handlers
-- run on their own threads; their answers are session RPCs.
handleBroadcastEvent :: CopilotSession -> SessionEvent -> IO ()
handleBroadcastEvent session evt = do
  disconnected <- readIORef (csDisconnected session)
  unless disconnected $ case seType evt of
    "external_tool.requested" -> onExternalToolRequested session (seData evt)
    "external_tool.completed" -> onExternalToolCompleted session (seData evt)
    "permission.requested"    -> onPermissionRequested session (seData evt)
    "elicitation.requested"   -> onElicitationRequested session (seData evt)
    "command.execute"         -> onCommandExecute session (seData evt)
    "mcp.oauth_required"      -> onMcpOauthRequired session (seData evt)
    _                         -> pure ()

-- | Send a session-scoped request; @sessionId@ is added to the parameters.
sessionRequest :: CopilotSession -> Text -> [Pair] -> IO (Either JsonRpcError Value)
sessionRequest session method pairs =
  sendRequest (csJsonRpc session) method (object (("sessionId" .= csSessionId session) : pairs))

-- | A member of an event's data object; a JSON null counts as absent.
dataField :: Text -> Value -> Maybe Value
dataField key (Object o) = case KM.lookup (fromText key) o of
  Just Null -> Nothing
  other     -> other
dataField _ _ = Nothing

dataText :: Text -> Value -> Maybe Text
dataText key v = case dataField key v of
  Just (String t) -> Just t
  _               -> Nothing

dataBool :: Text -> Value -> Maybe Bool
dataBool key v = case dataField key v of
  Just (Bool b) -> Just b
  _             -> Nothing

-- | Fully encode a JSON value, so a value that cannot be encoded raises here
-- instead of being dropped by the transport.
evaluateJson :: Value -> IO Value
evaluateJson v = evaluate (LBS.length (Aeson.encode v)) >> pure v

-- | A non-empty error message for an exception.
exceptionText :: SomeException -> Text
exceptionText e = nonEmptyText $ case fromException e of
  Just (ErrorCall msg) -> T.pack msg
  Nothing              -> T.pack (displayException e)

nonEmptyText :: Text -> Text
nonEmptyText t = if T.null (T.strip t) then "Error" else t

onExternalToolRequested :: CopilotSession -> Value -> IO ()
onExternalToolRequested session dat =
  case (dataText "requestId" dat, dataText "toolName" dat) of
    -- hasHandler false: declared without a handler. A tool this session did
    -- not register belongs to another connection and is never answered here.
    (Just requestId, Just name) | dataBool "hasHandler" dat /= Just False -> do
      mHandler <- getSessionToolHandler session name
      forM_ mHandler $ \handler -> do
        token <- newUnique
        started <- atomicModifyIORef' (csPendingTools session) $ \pending ->
          if Map.member requestId pending
            then (pending, False)
            else (Map.insert requestId token pending, True)
        when started $ void $ forkIO $
          executeToolAndRespond session requestId token name
            (fromMaybe "" (dataText "toolCallId" dat))
            (fromMaybe Null (dataField "arguments" dat))
            handler
    _ -> pure ()

-- | The runtime settled the call (answered by any connection, or cancelled):
-- a call that is still running here is no longer answered.
onExternalToolCompleted :: CopilotSession -> Value -> IO ()
onExternalToolCompleted session dat =
  forM_ (dataText "requestId" dat) $ \requestId ->
    atomicModifyIORef' (csPendingTools session) $ \pending -> (Map.delete requestId pending, ())

-- | Claim a tool call for answering. Only the run that still owns the request
-- answers it, and never after the session disconnected.
claimPendingTool :: CopilotSession -> Text -> Unique -> IO Bool
claimPendingTool session requestId token = do
  disconnected <- readIORef (csDisconnected session)
  if disconnected
    then pure False
    else atomicModifyIORef' (csPendingTools session) $ \pending ->
      case Map.lookup requestId pending of
        Just owner | owner == token -> (Map.delete requestId pending, True)
        _                           -> (pending, False)

executeToolAndRespond
  :: CopilotSession -> Text -> Unique -> Text -> Text -> Value -> ToolHandler -> IO ()
executeToolAndRespond session requestId token name toolCallId args handler = do
  let invocation = ToolInvocation
        { tiSessionId  = csSessionId session
        , tiToolCallId = toolCallId
        , tiToolName   = name
        , tiArguments  = args
        }
  active <- newIORef True
  let report message = do
        stillActive <- readIORef active
        disconnected <- readIORef (csDisconnected session)
        -- Best effort: failures (including method-not-found on older
        -- runtimes) never reach the handler or fail the call.
        when (stillActive && not disconnected) $
          void (sessionRequest session "session.tools.reportProgress"
                  [ "requestId" .= requestId, "message" .= message ])
            `catch` \(_ :: SomeException) -> pure ()
  outcome <- withToolCallContext invocation requestId report $
    try (handler args invocation >>= wireToolResult) `finally` writeIORef active False
  -- Claimed before answering: external_tool.completed can arrive before the
  -- answer's response and must not cancel this answer.
  claimed <- claimPendingTool session requestId token
  when claimed $ case outcome of
    Right result -> do
      answered <- sessionRequest session "session.tools.handlePendingToolCall"
        [ "requestId" .= requestId, "result" .= result ]
      -- {"success": false} (another connection answered first) is not an
      -- error; a JSON-RPC error leaves the call pending, so answer with it.
      case answered of
        Left err -> void $ answerError (jreMessage err)
        Right _  -> pure ()
    Left (e :: SomeException) -> void $ answerError (exceptionText e)
  where
    answerError message = sessionRequest session "session.tools.handlePendingToolCall"
      [ "requestId" .= requestId, "error" .= nonEmptyText message ]

-- | A tool result as sent on the wire: unset (null) members are omitted.
wireToolResult :: ToolResult -> IO Value
wireToolResult result = evaluateJson $ case Aeson.toJSON result of
  Object o -> Object (KM.filter (/= Null) o)
  other    -> other

-- | A running tool call, found by 'reportToolProgress' and 'toolRequestId'.
data ToolCallContext = ToolCallContext
  { tccToken     :: !Unique
  , tccRequestId :: !Text
  , tccReport    :: Text -> IO ()
  }

-- | Running tool calls by (session ID, tool call ID).
activeToolCalls :: IORef (Map.Map (Text, Text) [ToolCallContext])
activeToolCalls = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE activeToolCalls #-}

withToolCallContext :: ToolInvocation -> Text -> (Text -> IO ()) -> IO a -> IO a
withToolCallContext invocation requestId report action = do
  token <- newUnique
  let key = (tiSessionId invocation, tiToolCallId invocation)
      context = ToolCallContext token requestId report
      dropContext contexts = case filter ((/= token) . tccToken) contexts of
        []   -> Nothing
        rest -> Just rest
  bracket_
    (atomicModifyIORef' activeToolCalls $ \calls -> (Map.insertWith (++) key [context] calls, ()))
    (atomicModifyIORef' activeToolCalls $ \calls -> (Map.update dropContext key calls, ()))
    action

-- | Report progress for a running tool call (experimental). Call it from a
-- tool handler with the 'ToolInvocation' the handler received:
--
-- @
-- \\args inv -> do
--   reportToolProgress inv "Fetching data"
--   ...
-- @
--
-- The runtime turns each report into a @tool.execution_progress@ session
-- event with the call's tool call ID and the message as @progressMessage@.
-- Reporting is best effort: failures, including runtimes without
-- @session.tools.reportProgress@, are ignored and never fail the tool call.
-- Calls after the handler returned or the session disconnected, and calls
-- with an invocation that does not belong to a running call, do nothing.
reportToolProgress :: ToolInvocation -> Text -> IO ()
reportToolProgress invocation message = do
  calls <- readIORef activeToolCalls
  case Map.lookup (tiSessionId invocation, tiToolCallId invocation) calls of
    Just (context : _) -> tccReport context message `catch` \(_ :: SomeException) -> pure ()
    _                  -> pure ()

-- | The runtime's pending request ID of a running tool call (the
-- @requestId@ of its @external_tool.requested@ event), while its handler
-- runs.
toolRequestId :: ToolInvocation -> IO (Maybe Text)
toolRequestId invocation = do
  calls <- readIORef activeToolCalls
  pure $ case Map.lookup (tiSessionId invocation, tiToolCallId invocation) calls of
    Just (context : _) -> Just (tccRequestId context)
    _                  -> Nothing

onPermissionRequested :: CopilotSession -> Value -> IO ()
onPermissionRequested session dat
  -- Already settled by a permissionRequest hook; no answer is needed.
  | dataBool "resolvedByHook" dat == Just True = pure ()
  | otherwise = do
      mHandler <- readIORef (csPermissionHandler session)
      case (mHandler, dataText "requestId" dat, dataField "permissionRequest" dat) of
        (Just handler, Just requestId, Just request) -> void $ forkIO $ do
          let answer kind = do
                disconnected <- readIORef (csDisconnected session)
                if disconnected
                  then pure (Right Null)
                  else sessionRequest session "session.permissions.handlePendingPermissionRequest"
                         [ "requestId" .= requestId, "result" .= object [ "kind" .= kind ] ]
          decided <- try $ do
            result <- handler (toPermissionRequest request) (csSessionId session)
            evaluate (permissionKindToWire (prrKind result))
          case decided of
            Right kind
              | kind == permissionNoResult -> pure ()
              | otherwise -> do
                  answered <- answer kind
                  case answered of
                    Left _  -> void $ answer permissionUserNotAvailable
                    Right _ -> pure ()
            Left (_ :: SomeException) -> void $ answer permissionUserNotAvailable
        _ -> pure ()

-- | The 'PermissionRequest' passed to a permission handler.
toPermissionRequest :: Value -> PermissionRequest
toPermissionRequest v = case Aeson.fromJSON v of
  Aeson.Success request -> request
  Aeson.Error _ ->
    PermissionRequest (fromMaybe "unknown" (dataText "kind" v)) (dataText "toolCallId" v) Map.empty

onElicitationRequested :: CopilotSession -> Value -> IO ()
onElicitationRequested session dat = do
  mHandler <- readIORef (csElicitationHandler session)
  case (mHandler, dataText "requestId" dat) of
    (Just handler, Just requestId) -> void $ forkIO $ do
      let context = ElicitationContext
            { ecSessionId         = csSessionId session
            , ecMessage           = fromMaybe "" (dataText "message" dat)
            , ecRequestedSchema   = dataField "requestedSchema" dat >>= parseMaybe parseJSON
            , ecMode              = dataText "mode" dat
            , ecElicitationSource = dataText "elicitationSource" dat
            , ecUrl               = dataText "url" dat
            }
          answer result = sessionRequest session "session.ui.handlePendingElicitation"
            [ "requestId" .= requestId, "result" .= result ]
          cancel = object [ "action" .= ("cancel" :: Text) ]
      outcome <- try (handler context >>= evaluateJson . elicitationResultToWire)
      case outcome of
        Right result -> do
          answered <- answer result
          case answered of
            Left _  -> void $ answer cancel
            Right _ -> pure ()
        Left (_ :: SomeException) -> void $ answer cancel
    _ -> pure ()

elicitationResultToWire :: ElicitationResult -> Value
elicitationResultToWire result = object $
  ("action" .= erAction result) : [ "content" .= content | Just content <- [erContent result] ]

onCommandExecute :: CopilotSession -> Value -> IO ()
onCommandExecute session dat =
  forM_ (dataText "requestId" dat) $ \requestId -> void $ forkIO $ do
    let name = fromMaybe "" (dataText "commandName" dat)
        answer extra = sessionRequest session "session.commands.handlePendingCommand"
          (("requestId" .= requestId) : extra)
    handlers <- readIORef (csCommandHandlers session)
    case Map.lookup name handlers of
      Nothing -> void $ answer [ "error" .= ("Unknown command: " <> name) ]
      Just handler -> do
        outcome <- try $ handler CommandContext
          { ccSessionId   = csSessionId session
          , ccCommand     = fromMaybe "" (dataText "command" dat)
          , ccCommandName = name
          , ccArgs        = fromMaybe "" (dataText "args" dat)
          }
        disconnected <- readIORef (csDisconnected session)
        unless disconnected $ case outcome of
          Right () -> void $ answer []
          Left (e :: SomeException) -> void $ answer [ "error" .= exceptionText e ]

onMcpOauthRequired :: CopilotSession -> Value -> IO ()
onMcpOauthRequired session dat = do
  mHandler <- readIORef (csMcpAuthHandler session)
  case (mHandler, dataText "requestId" dat) of
    (Just handler, Just requestId) -> void $ forkIO $ do
      let answer result = sessionRequest session "session.mcp.oauth.handlePendingRequest"
            [ "requestId" .= requestId, "result" .= result ]
          refreshSupported = dataBool "runtimeRefreshSupported" dat == Just True
      outcome <- try (handler dat >>= evaluateJson . mcpAuthResultToWire refreshSupported)
      case outcome of
        Right result -> do
          answered <- answer result
          case answered of
            Left _  -> void $ answer mcpAuthCancelled
            Right _ -> pure ()
        Left (_ :: SomeException) -> void $ answer mcpAuthCancelled
    _ -> pure ()

mcpAuthCancelled :: Value
mcpAuthCancelled = object [ "kind" .= ("cancelled" :: Text) ]

-- | An MCP auth handler's answer as sent: a non-empty @accessToken@ is a
-- token, @runtimeRefresh@ only when the request supports it, anything else
-- cancels.
mcpAuthResultToWire :: Bool -> Value -> Value
mcpAuthResultToWire refreshSupported result = case result of
  Object o
    | KM.lookup "kind" o == Just (String "cancelled") -> mcpAuthCancelled
    | Just (String token) <- KM.lookup "accessToken" o, not (T.null token) ->
        Object (KM.insert "kind" (String "token") o)
    | KM.lookup "kind" o == Just (String "runtimeRefresh"), refreshSupported ->
        object [ "kind" .= ("runtimeRefresh" :: Text) ]
  _ -> mcpAuthCancelled

-- | Register an elicitation handler. (Internal)
registerSessionElicitationHandler :: CopilotSession -> ElicitationHandler -> IO ()
registerSessionElicitationHandler session handler =
  writeIORef (csElicitationHandler session) (Just handler)

-- | Register slash command handlers by name. (Internal)
registerSessionCommands :: CopilotSession -> [CommandDefinition] -> IO ()
registerSessionCommands session commands =
  writeIORef (csCommandHandlers session) (Map.fromList [ (cdName c, cdHandler c) | c <- commands ])

-- | Register an MCP OAuth handler. (Internal)
registerSessionMcpAuthHandler :: CopilotSession -> McpAuthHandler -> IO ()
registerSessionMcpAuthHandler session handler =
  writeIORef (csMcpAuthHandler session) (Just handler)

-- | Register a host policy pre-check handler. (Internal)
registerSessionHostPolicyPreCheck :: CopilotSession -> HostPolicyPreCheckHandler -> IO ()
registerSessionHostPolicyPreCheck session handler =
  writeIORef (csHostPolicyPreCheck session) (Just handler)

-- | The session's host policy pre-check handler; 'Nothing' when it has none
-- or disconnected. (Internal)
getSessionHostPolicyPreCheck :: CopilotSession -> IO (Maybe HostPolicyPreCheckHandler)
getSessionHostPolicyPreCheck session = do
  mHandler <- readIORef (csHostPolicyPreCheck session)
  disconnected <- readIORef (csDisconnected session)
  pure $ if disconnected then Nothing else mHandler

-- | Stop answering the session's broadcast requests: running tool calls are
-- not answered, progress reports do nothing, and the host policy pre-check
-- handler is dropped. (Internal)
markSessionDisconnected :: CopilotSession -> IO ()
markSessionDisconnected session = do
  writeIORef (csDisconnected session) True
  writeIORef (csPendingTools session) Map.empty
  writeIORef (csHostPolicyPreCheck session) Nothing

-- | The session's permission capabilities
-- (@session.permissions.getCapabilities@).
getPermissionsCapabilities :: CopilotSession -> IO PermissionsCapabilities
getPermissionsCapabilities session = do
  result <- sessionRequest session "session.permissions.getCapabilities" []
  case result of
    Left err  -> throwIO $ SessionRpcError (jreMessage err)
    Right val -> case Aeson.fromJSON val of
      Aeson.Success caps -> pure caps
      Aeson.Error e      -> throwIO $ SessionRpcError (T.pack e)

-- | Configure the session's permissions (@session.permissions.configure@)
-- with a JSON object of @PermissionsConfigureParams@ members, for example
-- @object [ "approveAllReadPermissionRequests" .= True ]@ or
-- @object [ "hostPolicyPreCheck" .= object [ "enabled" .= True, "policyRevision" .= (3 :: Int) ] ]@.
-- Null members are not sent. Returns the runtime's @success@ flag.
configurePermissions :: CopilotSession -> Value -> IO Bool
configurePermissions session params = do
  let members = case params of
        Object o -> [ (k, v) | (k, v) <- KM.toList o, v /= Null, k /= "sessionId" ]
        _        -> []
  result <- sendRequest (csJsonRpc session) "session.permissions.configure"
    (Object (KM.fromList (("sessionId", String (csSessionId session)) : members)))
  case result of
    Left err  -> throwIO $ SessionRpcError (jreMessage err)
    Right val -> pure $ fromMaybe False (dataBool "success" val)

-- ============================================================================
-- Permission Handler
-- ============================================================================

-- | Register a permission handler. (Internal)
registerSessionPermissionHandler :: CopilotSession -> PermissionHandler -> IO ()
registerSessionPermissionHandler session handler =
  writeIORef (csPermissionHandler session) (Just handler)

-- | Handle a permission request. (Internal)
handleSessionPermissionRequest :: CopilotSession -> Value -> Text -> IO PermissionRequestResult
handleSessionPermissionRequest session reqVal sid = do
  mHandler <- readIORef (csPermissionHandler session)
  case mHandler of
    Nothing -> pure $ PermissionRequestResult "denied-no-approval-rule-and-could-not-request-from-user" Nothing
    Just handler -> do
      case Aeson.fromJSON reqVal of
        Aeson.Success permReq -> handler permReq sid
        Aeson.Error _ ->
          -- Try to at least get the kind
          let mKind = parseMaybe (withObject "" $ \o -> o .: "kind") reqVal :: Maybe Text
          in case mKind of
            Just kind -> handler (PermissionRequest kind Nothing Map.empty) sid
            Nothing   -> pure $ PermissionRequestResult "denied-no-approval-rule-and-could-not-request-from-user" Nothing

-- ============================================================================
-- User Input Handler
-- ============================================================================

-- | Register a user input handler. (Internal)
registerSessionUserInputHandler :: CopilotSession -> UserInputHandler -> IO ()
registerSessionUserInputHandler session handler =
  writeIORef (csUserInputHandler session) (Just handler)

-- | Handle a user input request. (Internal)
handleSessionUserInputRequest :: CopilotSession -> UserInputRequest -> Text -> IO UserInputResponse
handleSessionUserInputRequest session req sid = do
  mHandler <- readIORef (csUserInputHandler session)
  case mHandler of
    Nothing -> throwIO $ SessionRpcError "No user input handler registered"
    Just handler -> handler req sid

-- | Register a user input handler that can answer with image attachments.
-- (Internal)
registerSessionUserInputImageHandler :: CopilotSession -> UserInputImageHandler -> IO ()
registerSessionUserInputImageHandler session handler =
  writeIORef (csUserInputImageHandler session) (Just handler)

-- | Handle a user input request with the image-capable handler when one is
-- registered, otherwise with the plain handler (whose text-only answer carries
-- no attachments). (Internal)
handleSessionUserInputImageRequest :: CopilotSession -> UserInputRequest -> Text -> IO UserInputImageResponse
handleSessionUserInputImageRequest session req sid = do
  mImageHandler <- readIORef (csUserInputImageHandler session)
  case mImageHandler of
    Just handler -> handler req sid
    Nothing -> do
      resp <- handleSessionUserInputRequest session req sid
      pure UserInputImageResponse
        { uiirAnswer      = uirAnswer resp
        , uiirWasFreeform = uirWasFreeform resp
        , uiirAttachments = []
        }

-- ============================================================================
-- Hooks
-- ============================================================================

-- | Register hooks. (Internal)
registerSessionHooks :: CopilotSession -> SessionHooks -> IO ()
registerSessionHooks session hooks =
  writeIORef (csHooks session) (Just hooks)

-- | Handle a hooks invocation. (Internal)
handleSessionHooksInvoke :: CopilotSession -> Text -> Value -> Text -> IO (Maybe Value)
handleSessionHooksInvoke session hookType input sid = do
  mHooks <- readIORef (csHooks session)
  case mHooks of
    Nothing -> pure Nothing
    Just hooks -> do
      let inv = HookInvocation { hiSessionId = sid }
      case hookType of
        "preToolUse" -> case shOnPreToolUse hooks of
          Nothing -> pure Nothing
          Just handler -> do
            case Aeson.fromJSON input of
              Aeson.Success inp -> do
                result <- handler inp inv
                pure $ fmap Aeson.toJSON result
              Aeson.Error _ -> pure Nothing

        "postToolUse" -> case shOnPostToolUse hooks of
          Nothing -> pure Nothing
          Just handler -> do
            case Aeson.fromJSON input of
              Aeson.Success inp -> do
                result <- handler inp inv
                pure $ fmap Aeson.toJSON result
              Aeson.Error _ -> pure Nothing

        "preMcpToolCall" -> case shOnPreMcpToolCall hooks of
          Nothing -> pure Nothing
          Just handler -> do
            case Aeson.fromJSON input of
              Aeson.Success inp -> do
                result <- handler inp inv
                pure $ fmap Aeson.toJSON result
              Aeson.Error _ -> pure Nothing

        "userPromptSubmitted" -> case shOnUserPromptSubmitted hooks of
          Nothing -> pure Nothing
          Just handler -> do
            case Aeson.fromJSON input of
              Aeson.Success inp -> do
                result <- handler inp inv
                pure $ fmap Aeson.toJSON result
              Aeson.Error _ -> pure Nothing

        "userPromptTransformed" -> case shOnUserPromptTransformed hooks of
          Nothing -> pure Nothing
          Just handler -> do
            case Aeson.fromJSON input of
              Aeson.Success inp -> do
                result <- handler inp inv
                pure $ fmap Aeson.toJSON result
              Aeson.Error _ -> pure Nothing

        "sessionStart" -> case shOnSessionStart hooks of
          Nothing -> pure Nothing
          Just handler -> do
            case Aeson.fromJSON input of
              Aeson.Success inp -> do
                result <- handler inp inv
                pure $ fmap Aeson.toJSON result
              Aeson.Error _ -> pure Nothing

        "sessionEnd" -> case shOnSessionEnd hooks of
          Nothing -> pure Nothing
          Just handler -> do
            case Aeson.fromJSON input of
              Aeson.Success inp -> do
                result <- handler inp inv
                pure $ fmap Aeson.toJSON result
              Aeson.Error _ -> pure Nothing

        "errorOccurred" -> case shOnErrorOccurred hooks of
          Nothing -> pure Nothing
          Just handler -> do
            case Aeson.fromJSON input of
              Aeson.Success inp -> do
                result <- handler inp inv
                pure $ fmap Aeson.toJSON result
              Aeson.Error _ -> pure Nothing

        "subagentStart" -> case shOnSubagentStart hooks of
          Nothing -> pure Nothing
          Just handler -> do
            case Aeson.fromJSON input of
              Aeson.Success inp -> do
                result <- handler inp inv
                pure $ fmap Aeson.toJSON result
              Aeson.Error _ -> pure Nothing

        "subagentStop" -> case shOnSubagentStop hooks of
          Nothing -> pure Nothing
          Just handler -> do
            case Aeson.fromJSON input of
              Aeson.Success inp -> do
                result <- handler inp inv
                pure $ fmap Aeson.toJSON result
              Aeson.Error _ -> pure Nothing

        _ -> pure Nothing

-- ============================================================================
-- Shell Authentication / Memory Store
-- ============================================================================

-- | Register a shell authentication handler. (Internal)
registerSessionShellAuthenticationHandler :: CopilotSession -> ShellAuthenticationHandler -> IO ()
registerSessionShellAuthenticationHandler session handler =
  writeIORef (csShellAuthHandler session) (Just handler)

-- | Answer a shell authentication request; cancels when no handler is
-- registered. (Internal)
handleSessionShellAuthenticationRequest :: CopilotSession -> ShellAuthenticationRequest -> IO ShellAuthenticationResponse
handleSessionShellAuthenticationRequest session req = do
  mHandler <- readIORef (csShellAuthHandler session)
  case mHandler of
    Nothing      -> pure ShellAuthenticationCancel
    Just handler -> handler req

-- | Register a store-memory handler. (Internal)
registerSessionStoreMemoryHandler :: CopilotSession -> StoreMemoryHandler -> IO ()
registerSessionStoreMemoryHandler session handler =
  writeIORef (csStoreMemoryHandler session) (Just handler)

-- | Hand a memory the agent asked to keep to the session's handler. (Internal)
handleSessionStoreMemory :: CopilotSession -> StoredMemory -> IO ()
handleSessionStoreMemory session memory = do
  mHandler <- readIORef (csStoreMemoryHandler session)
  case mHandler of
    Nothing      -> throwIO $ SessionRpcError "No memory store handler registered"
    Just handler -> handler memory

-- ============================================================================
-- Exit Plan Mode
-- ============================================================================

-- | Register an exit plan mode handler. (Internal)
registerExitPlanModeHandler :: CopilotSession -> ExitPlanModeHandler -> IO ()
registerExitPlanModeHandler session handler =
  writeIORef (csExitPlanModeHandler session) (Just handler)

-- | Handle an exit plan mode request. (Internal)
handleExitPlanModeRequest :: CopilotSession -> Value -> IO ExitPlanModeResponse
handleExitPlanModeRequest session reqVal = do
  mHandler <- readIORef (csExitPlanModeHandler session)
  case mHandler of
    Nothing -> pure $ ExitPlanModeResponse True
    Just handler -> do
      case Aeson.fromJSON reqVal of
        Aeson.Success req -> handler req
        Aeson.Error _ ->
          let mSid = parseMaybe (withObject "" $ \o -> o .: "sessionId") reqVal :: Maybe Text
          in case mSid of
            Just sid -> handler (ExitPlanModeRequest sid)
            Nothing  -> pure $ ExitPlanModeResponse True

-- ============================================================================
-- Trace Context
-- ============================================================================

-- | Register a trace context provider. (Internal)
registerTraceContextProvider :: CopilotSession -> TraceContextProvider -> IO ()
registerTraceContextProvider session provider =
  writeIORef (csTraceContextProvider session) (Just provider)

-- | Inject trace context into request params. (Internal)
injectTraceContext :: CopilotSession -> Value -> IO Value
injectTraceContext session params = do
  mProvider <- readIORef (csTraceContextProvider session)
  case mProvider of
    Nothing -> pure params
    Just provider -> do
      ctx <- provider `catch` (\(_ :: SomeException) -> pure $ TraceContext Nothing Nothing)
      let addField key mVal obj = case mVal of
            Nothing -> obj
            Just v  -> case obj of
              Object hm -> Object (KM.insert (fromText key) (String v) hm)
              _         -> obj
      pure $ addField "traceparent" (tcTraceparent ctx) $ addField "tracestate" (tcTracestate ctx) params

-- ============================================================================
-- Lifecycle
-- ============================================================================

-- | Release this session: detach from it (@session.detach@, falling back to
-- @session.destroy@ on runtimes without detach) and drop its handlers.
-- Session state on disk is kept, so the session can be resumed later.
destroySession :: CopilotSession -> IO ()
destroySession = detachSession

-- | Detach from this session (@session.detach@) and release its handlers and
-- registrations (for example a GitHub token provider). Session state on disk
-- is kept, so the session can be resumed later with
-- 'Copilot.Client.resumeSession'.
detachSession :: CopilotSession -> IO ()
detachSession session = do
  let params = object [ "sessionId" .= csSessionId session ]
  detached <- sendRequest (csJsonRpc session) "session.detach" params
  result <- case detached of
    Left err | jreCode err == (-32601) ->
      sendRequest (csJsonRpc session) "session.destroy" params
    other -> pure other
  case result of
    Left err -> throwIO $ SessionRpcError (jreMessage err)
    Right val -> do
      let mSuccess = parseMaybe (withObject "" $ \o -> o .:? "success") val :: Maybe (Maybe Bool)
          mError   = parseMaybe (withObject "" $ \o -> o .:? "error") val :: Maybe (Maybe Text)
      case mSuccess of
        Just (Just False) ->
          throwIO $ SessionRpcError $ "Failed to detach session " <> csSessionId session
            <> ": " <> maybe "Unknown error" id (maybe Nothing id mError)
        _ -> do
          markSessionDisconnected session
          writeIORef (csEventHandlers session) []
          writeIORef (csToolHandlers session) Map.empty
          writeIORef (csPermissionHandler session) Nothing
          writeIORef (csUserInputHandler session) Nothing
          writeIORef (csUserInputImageHandler session) Nothing
          writeIORef (csHooks session) Nothing
          writeIORef (csExitPlanModeHandler session) Nothing
          writeIORef (csTraceContextProvider session) Nothing
          writeIORef (csShellAuthHandler session) Nothing
          writeIORef (csStoreMemoryHandler session) Nothing
          writeIORef (csElicitationHandler session) Nothing
          writeIORef (csCommandHandlers session) Map.empty
          writeIORef (csMcpAuthHandler session) Nothing
          runSessionCloseCallbacks session

-- | Register an action to run once when the session is released. (Internal)
addSessionCloseCallback :: CopilotSession -> IO () -> IO ()
addSessionCloseCallback session callback =
  modifyIORef (csCloseCallbacks session) (callback :)

-- | Run and clear the session's release actions. (Internal)
runSessionCloseCallbacks :: CopilotSession -> IO ()
runSessionCloseCallbacks session = do
  callbacks <- atomicModifyIORef' (csCloseCallbacks session) (\cbs -> ([], cbs))
  forM_ callbacks $ \cb -> cb `catch` (\(_ :: SomeException) -> pure ())

-- | Change the Auto routing preference without changing the model
-- (@session.model.switchAutoTier@, experimental). Pass a tier such as
-- 'autoTierFast', 'autoTierEfficiency', 'autoTierBalance', or
-- 'autoTierIntelligence'; 'Nothing' returns to the provider's default
-- routing. Returns the runtime's acknowledgement.
switchAutoTier :: CopilotSession -> Maybe Text -> IO Value
switchAutoTier session tier = do
  let params = object
        [ "sessionId" .= csSessionId session
        , "autoTier"  .= tier
        ]
  result <- sendRequest (csJsonRpc session) "session.model.switchAutoTier" params
  case result of
    Left err  -> throwIO $ SessionRpcError (jreMessage err)
    Right val -> pure val

-- | Re-run the managed-settings policy helper for this session
-- (@session.managedSettings.recheckPolicyHelper@).
recheckPolicyHelper :: CopilotSession -> IO Value
recheckPolicyHelper session = do
  let params = object [ "sessionId" .= csSessionId session ]
  result <- sendRequest (csJsonRpc session) "session.managedSettings.recheckPolicyHelper" params
  case result of
    Left err  -> throwIO $ SessionRpcError (jreMessage err)
    Right val -> pure val

-- | Set the session permission mode (@session.permissions.setMode@). When the
-- runtime refuses the mode, 'pmrReason' explains why (for example
-- 'permissionModeRefusalManagedPolicy').
setPermissionMode :: CopilotSession -> Text -> IO PermissionModeResult
setPermissionMode session mode = do
  let params = object
        [ "sessionId" .= csSessionId session
        , "mode"      .= mode
        ]
  result <- sendRequest (csJsonRpc session) "session.permissions.setMode" params
  case result of
    Left err  -> throwIO $ SessionRpcError (jreMessage err)
    Right val -> case Aeson.fromJSON val of
      Aeson.Success r -> pure r
      Aeson.Error e   -> throwIO $ SessionRpcError (T.pack e)

-- | Abort the currently processing message.
abortSession :: CopilotSession -> IO ()
abortSession session = do
  let params = object [ "sessionId" .= csSessionId session ]
  result <- sendRequest (csJsonRpc session) "session.abort" params
  case result of
    Left err -> throwIO $ SessionRpcError (jreMessage err)
    Right _  -> pure ()

-- | Retrieve metadata for this session.
getMetadata :: CopilotSession -> IO Value
getMetadata session = do
  let params = object [ "sessionId" .= csSessionId session ]
  result <- sendRequest (csJsonRpc session) "session.getMetadata" params
  case result of
    Left err -> throwIO $ SessionRpcError (jreMessage err)
    Right val -> pure val

-- | Retrieve all events/messages from the session history.
getMessages :: CopilotSession -> IO [SessionEvent]
getMessages session = do
  let params = object [ "sessionId" .= csSessionId session ]
  result <- sendRequest (csJsonRpc session) "session.getMessages" params
  case result of
    Left err -> throwIO $ SessionRpcError (jreMessage err)
    Right val -> do
      let mEvents = parseMaybe (withObject "" $ \o -> o .: "events") val :: Maybe [SessionEvent]
      pure $ maybe [] id mEvents

