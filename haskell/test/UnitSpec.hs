{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Unit tests for the SDK protocol 4 event dispatch and the v3.2.0 options,
-- run against an in-process fake server over pipes (no CLI or proxy needed).
module Main (main) where

import           Control.Concurrent       (forkIO)
import           Control.Concurrent.Async (wait, withAsync)
import           Control.Concurrent.MVar
import           Control.Concurrent.STM
import           Control.Exception        (SomeException, finally, try)
import           Control.Monad            (forM_, void)
import           Data.Aeson               (Value (..), object, toJSON, (.=))
import qualified Data.Aeson               as Aeson
import qualified Data.Aeson.Key           as K
import qualified Data.Aeson.KeyMap        as KM
import           Data.Aeson.Types         (Pair)
import qualified Data.ByteString          as BS
import qualified Data.ByteString.Char8    as BS8
import qualified Data.ByteString.Lazy     as LBS
import           Data.Foldable            (toList)
import           Data.IORef
import qualified Data.Map.Strict          as Map
import           Data.Text                (Text)
import qualified Data.Text                as T
import           System.IO
import           System.Process           (createPipe)
import           System.Timeout           (timeout)
import           Test.Hspec

import           Copilot.Client
import           Copilot.DefineTool       (defineTool)
import qualified Copilot.JsonRpc          as JR
import           Copilot.Session
import           Copilot.Types

main :: IO ()
main = hspec spec

-- ============================================================================
-- Fake server
-- ============================================================================

-- | The server end of a JSON-RPC connection: frames written to 'fakeOut'
-- reach the client, and every frame the client writes lands in 'fakeInbox'.
data Fake = Fake
  { fakeOut   :: Handle
  , fakeInbox :: TChan Value
  }

-- | A fake server plus the handles the client uses (to server, from server).
newFake :: IO (Fake, Handle, Handle)
newFake = do
  (fromServer, serverOut) <- createPipe
  (serverIn, toServer)    <- createPipe
  mapM_ (\h -> hSetBinaryMode h True >> hSetBuffering h NoBuffering) [serverOut, serverIn]
  inbox <- newTChanIO
  _ <- forkIO $ readFrames serverIn inbox
  pure (Fake serverOut inbox, toServer, fromServer)

readFrames :: Handle -> TChan Value -> IO ()
readFrames h inbox = void (try loop :: IO (Either SomeException ()))
  where
    loop = do
      len <- headers 0
      body <- BS.hGet h len
      mapM_ (atomically . writeTChan inbox) (Aeson.decodeStrict body :: Maybe Value)
      loop
    headers :: Int -> IO Int
    headers n = do
      line <- BS8.filter (/= '\r') <$> BS8.hGetLine h
      if BS.null line
        then pure n
        else headers $ maybe n (read . BS8.unpack) (BS8.stripPrefix "Content-Length: " line)

writeFrame :: Handle -> Value -> IO ()
writeFrame h v = do
  let body = LBS.toStrict (Aeson.encode v)
  BS.hPut h (BS8.pack ("Content-Length: " ++ show (BS.length body) ++ "\r\n\r\n") <> body)
  hFlush h

failWith :: String -> IO a
failWith message = expectationFailure message >> error message

nextMessage :: Fake -> IO Value
nextMessage fake =
  timeout 10000000 (atomically (readTChan (fakeInbox fake)))
    >>= maybe (failWith "no message from the client within 10 s") pure

-- | No message from the client for a while.
expectSilence :: Fake -> IO ()
expectSilence fake =
  timeout 500000 (atomically (readTChan (fakeInbox fake)))
    >>= mapM_ (\msg -> expectationFailure ("unexpected message: " ++ show msg))

field :: Text -> Value -> Value
field key (Object o) = maybe Null id (KM.lookup (K.fromText key) o)
field _ _            = Null

hasField :: Text -> Value -> Bool
hasField key (Object o) = KM.member (K.fromText key) o
hasField _ _            = False

-- | The client's next message must be a request for this method; returns its
-- id and params.
expectRequest :: Fake -> Text -> IO (Value, Value)
expectRequest fake method = do
  msg <- nextMessage fake
  field "method" msg `shouldBe` String method
  pure (field "id" msg, field "params" msg)

respond :: Fake -> Value -> Value -> IO ()
respond fake rid result = writeFrame (fakeOut fake) $ object
  [ "jsonrpc" .= ("2.0" :: Text), "id" .= rid, "result" .= result ]

respondError :: Fake -> Value -> Int -> Text -> IO ()
respondError fake rid code message = writeFrame (fakeOut fake) $ object
  [ "jsonrpc" .= ("2.0" :: Text), "id" .= rid
  , "error" .= object [ "code" .= code, "message" .= message ] ]

notify :: Fake -> Text -> Value -> IO ()
notify fake method params = writeFrame (fakeOut fake) $ object
  [ "jsonrpc" .= ("2.0" :: Text), "method" .= method, "params" .= params ]

-- | Send a server-to-client request; returns the client's response message.
request :: Fake -> Int -> Text -> Value -> IO Value
request fake rid method params = do
  writeFrame (fakeOut fake) $ object
    [ "jsonrpc" .= ("2.0" :: Text), "id" .= rid, "method" .= method, "params" .= params ]
  msg <- nextMessage fake
  field "id" msg `shouldBe` toJSON rid
  pure msg

success :: Value
success = object [ "success" .= True ]

-- | A session "s1" on a fake connection.
withSession :: (Fake -> CopilotSession -> IO a) -> IO a
withSession body = do
  (fake, toServer, fromServer) <- newFake
  rpc <- JR.newJsonRpcClient toServer fromServer
  JR.startClient rpc
  session <- newCopilotSession "s1" rpc Nothing
  body fake session `finally` (hClose (fakeOut fake) >> hClose toServer)

-- | A client connected to a fake server (the handshake is answered).
withClient :: (Fake -> CopilotClient -> IO a) -> IO a
withClient body = do
  (fake, toServer, fromServer) <- newFake
  client <- newCopilotClient defaultClientOptions
  withAsync (startClientOnHandles client toServer fromServer) $ \starting -> do
    (rid, _) <- expectRequest fake "connect"
    respond fake rid (object [ "protocolVersion" .= (4 :: Int) ])
    wait starting
  body fake client `finally` (hClose (fakeOut fake) >> hClose toServer)

-- | Create session "s1" on a fake client and return the session.create params.
createS1 :: Fake -> CopilotClient -> SessionConfig -> IO Value
createS1 fake client config =
  withAsync (createSession client config) $ \creating -> do
    (rid, params) <- expectRequest fake "session.create"
    respond fake rid (object [ "sessionId" .= ("s1" :: Text) ])
    void (wait creating)
    pure params

-- ============================================================================
-- Fixtures
-- ============================================================================

event :: Text -> [Pair] -> SessionEvent
event ty pairs = SessionEvent "evt-1" "2026-11-25T00:00:00.000Z" Nothing Nothing Nothing ty (object pairs)

encryptTool :: (Value -> ToolInvocation -> IO ToolResult) -> Tool
encryptTool = defineTool "encrypt_string" (Just "Encrypts a string") $ Just $ object
  [ "type" .= ("object" :: Text)
  , "properties" .= object
      [ "input" .= object [ "type" .= ("string" :: Text), "description" .= ("String to encrypt" :: Text) ] ]
  , "required" .= ([ "input" ] :: [Text])
  ]

upperInput :: Value -> ToolResult
upperInput args = ToolResultText $ case field "input" args of
  String s -> T.toUpper s
  _        -> ""

toolRequested :: Text -> Text -> [Pair] -> SessionEvent
toolRequested requestId toolName extra = event "external_tool.requested" $
  [ "requestId"  .= requestId
  , "sessionId"  .= ("s1" :: Text)
  , "toolCallId" .= ("toolcall_0" :: Text)
  , "toolName"   .= toolName
  , "arguments"  .= object [ "input" .= ("Hello" :: Text) ]
  ] ++ extra

toolCompleted :: Text -> SessionEvent
toolCompleted requestId = event "external_tool.completed" [ "requestId" .= requestId ]

permissionRequested :: [Pair] -> SessionEvent
permissionRequested extra = event "permission.requested" $
  [ "requestId" .= ("perm-1" :: Text)
  , "permissionRequest" .= object
      [ "kind" .= ("custom-tool" :: Text)
      , "toolCallId" .= ("toolcall_0" :: Text)
      , "toolName" .= ("encrypt_string" :: Text)
      ]
  ] ++ extra

-- | The params a permission handler result is answered with.
permissionAnswer :: IO PermissionRequestResult -> IO Value
permissionAnswer decide = withSession $ \fake session -> do
  registerSessionPermissionHandler session (\_ _ -> decide)
  dispatchSessionEvent session (permissionRequested [])
  (rid, params) <- expectRequest fake "session.permissions.handlePendingPermissionRequest"
  respond fake rid success
  pure params

-- ============================================================================
-- Specs
-- ============================================================================

spec :: Spec
spec = do
  describe "external_tool.requested" $ do
    it "runs the handler and answers with session.tools.handlePendingToolCall" $
      withSession $ \fake session -> do
        registerSessionTools session [encryptTool (\args _ -> pure (upperInput args))]
        dispatchSessionEvent session (toolRequested "req-1" "encrypt_string" [])
        (rid, params) <- expectRequest fake "session.tools.handlePendingToolCall"
        params `shouldBe` object
          [ "sessionId" .= ("s1" :: Text), "requestId" .= ("req-1" :: Text), "result" .= ("HELLO" :: Text) ]
        respond fake rid success
        expectSilence fake

    it "sends a structured result without unset members" $
      withSession $ \fake session -> do
        registerSessionTools session [encryptTool (\_ _ -> pure $ ToolResultStruct ToolResultObject
          { troTextResultForLlm = "done", troBinaryResultsForLlm = Nothing, troResultType = Success
          , troError = Nothing, troSessionLog = Nothing, troToolTelemetry = Nothing })]
        dispatchSessionEvent session (toolRequested "req-1" "encrypt_string" [])
        (rid, params) <- expectRequest fake "session.tools.handlePendingToolCall"
        field "result" params `shouldBe` object
          [ "textResultForLlm" .= ("done" :: Text), "resultType" .= ("success" :: Text) ]
        respond fake rid success

    it "answers a failing handler with error" $
      withSession $ \fake session -> do
        registerSessionTools session [encryptTool (\_ _ -> error "boom")]
        dispatchSessionEvent session (toolRequested "req-1" "encrypt_string" [])
        (rid, params) <- expectRequest fake "session.tools.handlePendingToolCall"
        field "error" params `shouldBe` String "boom"
        hasField "result" params `shouldBe` False
        respond fake rid success

    it "never answers a tool it does not own or one declared without a handler" $
      withSession $ \fake session -> do
        registerSessionTools session [encryptTool (\args _ -> pure (upperInput args))]
        dispatchSessionEvent session (toolRequested "req-1" "someone_elses_tool" [])
        dispatchSessionEvent session (toolRequested "req-2" "encrypt_string" [ "hasHandler" .= False ])
        expectSilence fake

    it "runs a duplicate request only once" $
      withSession $ \fake session -> do
        calls <- newIORef (0 :: Int)
        gate <- newEmptyMVar
        registerSessionTools session [encryptTool $ \args _ -> do
          atomicModifyIORef' calls (\n -> (n + 1, ()))
          readMVar gate
          pure (upperInput args)]
        dispatchSessionEvent session (toolRequested "req-1" "encrypt_string" [])
        dispatchSessionEvent session (toolRequested "req-1" "encrypt_string" [])
        putMVar gate ()
        (rid, _) <- expectRequest fake "session.tools.handlePendingToolCall"
        respond fake rid success
        expectSilence fake
        readIORef calls `shouldReturn` 1

    it "keeps its answer when external_tool.completed arrives first, and success false is not an error" $
      withSession $ \fake session -> do
        registerSessionTools session [encryptTool (\args _ -> pure (upperInput args))]
        dispatchSessionEvent session (toolRequested "req-1" "encrypt_string" [])
        (rid, _) <- expectRequest fake "session.tools.handlePendingToolCall"
        dispatchSessionEvent session (toolCompleted "req-1")
        respond fake rid (object [ "success" .= False ])
        expectSilence fake

    it "does not answer a call the runtime completed while the handler ran" $
      withSession $ \fake session -> do
        started <- newEmptyMVar
        gate <- newEmptyMVar
        registerSessionTools session [encryptTool $ \args _ -> do
          putMVar started ()
          takeMVar gate
          pure (upperInput args)]
        dispatchSessionEvent session (toolRequested "req-1" "encrypt_string" [])
        takeMVar started
        dispatchSessionEvent session (toolCompleted "req-1")
        putMVar gate ()
        expectSilence fake

  describe "tool progress" $
    it "reports best effort while the handler runs and nothing after it returns" $
      withSession $ \fake session -> do
        retained <- newEmptyMVar
        registerSessionTools session [encryptTool $ \args inv -> do
          reportToolProgress inv "encrypting"
          requestId <- toolRequestId inv
          putMVar retained (inv, requestId)
          pure (upperInput args)]
        dispatchSessionEvent session (toolRequested "req-1" "encrypt_string" [])
        (pid, progress) <- expectRequest fake "session.tools.reportProgress"
        progress `shouldBe` object
          [ "sessionId" .= ("s1" :: Text), "requestId" .= ("req-1" :: Text), "message" .= ("encrypting" :: Text) ]
        -- Older runtimes answer method-not-found; the call still succeeds.
        respondError fake pid (-32601) "Unhandled method session.tools.reportProgress"
        (rid, params) <- expectRequest fake "session.tools.handlePendingToolCall"
        field "result" params `shouldBe` String "HELLO"
        respond fake rid success
        (inv, requestIdDuringCall) <- takeMVar retained
        requestIdDuringCall `shouldBe` Just "req-1"
        reportToolProgress inv "too late"
        expectSilence fake
        toolRequestId inv `shouldReturn` Nothing

  describe "permission.requested" $ do
    it "passes the request to the handler and maps the legacy approval to approve-once" $ do
      seen <- newEmptyMVar
      params <- withSession $ \fake session -> do
        registerSessionPermissionHandler session $ \req sid -> do
          putMVar seen (prKind req, prToolCallId req, sid)
          pure (PermissionRequestResult "approved" Nothing)
        dispatchSessionEvent session (permissionRequested [])
        (rid, params) <- expectRequest fake "session.permissions.handlePendingPermissionRequest"
        respond fake rid success
        pure params
      params `shouldBe` object
        [ "sessionId" .= ("s1" :: Text), "requestId" .= ("perm-1" :: Text)
        , "result" .= object [ "kind" .= ("approve-once" :: Text) ] ]
      takeMVar seen `shouldReturn` ("custom-tool", Just "toolcall_0", "s1")

    it "maps every legacy denial to reject" $
      forM_ [ "denied-interactively-by-user", "denied-by-rules"
            , "denied-no-approval-rule-and-could-not-request-from-user", "DeniedByUser", "deny" ] $ \kind -> do
        params <- permissionAnswer (pure (PermissionRequestResult kind Nothing))
        field "result" params `shouldBe` object [ "kind" .= ("reject" :: Text) ]

    it "sends protocol 4 kinds unchanged" $ do
      params <- permissionAnswer (pure (PermissionRequestResult permissionApproveForSession Nothing))
      field "result" params `shouldBe` object [ "kind" .= ("approve-for-session" :: Text) ]

    it "answers user-not-available when the handler throws" $ do
      params <- permissionAnswer (ioError (userError "no"))
      field "result" params `shouldBe` object [ "kind" .= ("user-not-available" :: Text) ]

    it "does not answer no-result, a request resolved by a hook, or without a handler" $ do
      withSession $ \fake session -> do
        registerSessionPermissionHandler session (\_ _ -> pure (PermissionRequestResult permissionNoResult Nothing))
        dispatchSessionEvent session (permissionRequested [])
        dispatchSessionEvent session (permissionRequested [ "resolvedByHook" .= True ])
        expectSilence fake
      withSession $ \fake session -> do
        dispatchSessionEvent session (permissionRequested [])
        expectSilence fake

  describe "elicitation.requested" $ do
    let elicitation = event "elicitation.requested"
          [ "requestId" .= ("el-1" :: Text), "message" .= ("Your name?" :: Text)
          , "requestedSchema" .= object [ "type" .= ("object" :: Text) ], "mode" .= ("form" :: Text) ]
    it "answers with session.ui.handlePendingElicitation" $
      withSession $ \fake session -> do
        registerSessionElicitationHandler session $ \ctx ->
          pure (ElicitationResult "accept" (Just (Map.fromList [ ("name", String (ecMessage ctx)) ])))
        dispatchSessionEvent session elicitation
        (rid, params) <- expectRequest fake "session.ui.handlePendingElicitation"
        params `shouldBe` object
          [ "sessionId" .= ("s1" :: Text), "requestId" .= ("el-1" :: Text)
          , "result" .= object
              [ "action" .= ("accept" :: Text), "content" .= object [ "name" .= ("Your name?" :: Text) ] ] ]
        respond fake rid success

    it "cancels when the handler fails" $
      withSession $ \fake session -> do
        registerSessionElicitationHandler session (\_ -> ioError (userError "no"))
        dispatchSessionEvent session elicitation
        (rid, params) <- expectRequest fake "session.ui.handlePendingElicitation"
        field "result" params `shouldBe` object [ "action" .= ("cancel" :: Text) ]
        respond fake rid success

  describe "command.execute" $
    it "answers with session.commands.handlePendingCommand" $
      withSession $ \fake session -> do
        ran <- newEmptyMVar
        registerSessionCommands session
          [ CommandDefinition "deploy" Nothing (putMVar ran . ccArgs)
          , CommandDefinition "broken" Nothing (\_ -> ioError (userError "nope"))
          ]
        let execute :: Text -> Text -> IO ()
            execute requestId name = dispatchSessionEvent session $ event "command.execute"
              [ "requestId" .= requestId, "command" .= ("/" <> name <> " prod")
              , "commandName" .= name, "args" .= ("prod" :: Text) ]
        execute "c-1" "deploy"
        (rid1, ok) <- expectRequest fake "session.commands.handlePendingCommand"
        ok `shouldBe` object [ "sessionId" .= ("s1" :: Text), "requestId" .= ("c-1" :: Text) ]
        takeMVar ran `shouldReturn` "prod"
        respond fake rid1 success
        execute "c-2" "broken"
        (rid2, failed) <- expectRequest fake "session.commands.handlePendingCommand"
        field "error" failed `shouldBe` String "user error (nope)"
        respond fake rid2 success
        execute "c-3" "missing"
        (rid3, unknown) <- expectRequest fake "session.commands.handlePendingCommand"
        field "error" unknown `shouldBe` String "Unknown command: missing"
        respond fake rid3 success

  describe "client" $ do
    it "sends the protocol 4 handler flags and the v3.2 options in session.create" $
      withClient $ \fake client -> do
        let config = defaultSessionConfig
              { scTools = [encryptTool (\args _ -> pure (upperInput args))]
              , scOnPermissionRequest = Just (\_ _ -> pure (PermissionRequestResult permissionApproveOnce Nothing))
              , scOnElicitationRequest = Just (\_ -> pure (ElicitationResult "cancel" Nothing))
              , scCommands = Just [CommandDefinition "deploy" (Just "Deploy it") (\_ -> pure ())]
              , scMcpServers = Just $ Map.fromList
                  [ ("docs", MCPHTTP (MCPHTTPServerConfig ["*"] "http" Nothing "https://example.com/mcp" Nothing))
                  , ("local", MCPStdio (MCPStdioServerConfig ["*"] Nothing Nothing "server" [] Nothing Nothing))
                  , ("plain", MCPStdio (MCPStdioServerConfig ["*"] Nothing Nothing "other" [] Nothing Nothing))
                  ]
              , scMcpDeferTools = Just (Map.fromList [ ("docs", mcpDeferToolsNever), ("local", mcpDeferToolsAuto) ])
              , scExtensionSources = Just defaultExtensionSources { esPlugins = Just False }
              , scExtensionPaths = Just []
              }
        params <- createS1 fake client config
        field "request" (field "permissions" params) `shouldBe` Bool True
        case field "definitions" (field "tools" params) of
          Array definitions | [definition] <- toList definitions -> do
            field "name" definition `shouldBe` String "encrypt_string"
            field "hasHandler" definition `shouldBe` Bool True
          other -> expectationFailure ("unexpected tools.definitions: " ++ show other)
        field "requestElicitation" (field "interaction" params) `shouldBe` Bool True
        field "commands" (field "interaction" params) `shouldBe` toJSON
          [ object [ "name" .= ("deploy" :: Text), "description" .= ("Deploy it" :: Text) ] ]
        let servers = field "servers" (field "mcp" params)
        field "deferTools" (field "docs" servers) `shouldBe` String "never"
        field "deferTools" (field "local" servers) `shouldBe` String "auto"
        hasField "deferTools" (field "plain" servers) `shouldBe` False
        field "extensionSources" params `shouldBe` object [ "plugins" .= False ]
        field "extensionPaths" params `shouldBe` toJSON ([] :: [Text])

    it "omits unset v3.2 options and sends extensionPaths whenever supplied on resume" $
      withClient $ \fake client -> do
        withAsync (resumeSession client "s1" defaultResumeSessionConfig) $ \resuming -> do
          (rid, params) <- expectRequest fake "session.resume"
          hasField "extensionSources" params `shouldBe` False
          hasField "extensionPaths" params `shouldBe` False
          field "request" (field "permissions" params) `shouldBe` Bool False
          respond fake rid (object [ "sessionId" .= ("s1" :: Text) ])
          void (wait resuming)
        let config = defaultResumeSessionConfig
              { rscExtensionPaths = Just [], rscExtensionSources = Just defaultExtensionSources { esUser = Just True } }
        withAsync (resumeSession client "s1" config) $ \resuming -> do
          (rid, params) <- expectRequest fake "session.resume"
          field "extensionPaths" params `shouldBe` toJSON ([] :: [Text])
          field "extensionSources" params `shouldBe` object [ "user" .= True ]
          respond fake rid (object [ "sessionId" .= ("s1" :: Text) ])
          void (wait resuming)

    it "routes session.event notifications to the session's handlers" $
      withClient $ \fake client -> do
        let config = defaultSessionConfig
              { scTools = [encryptTool (\args _ -> pure (upperInput args))]
              , scOnPermissionRequest = Just (\_ _ -> pure (PermissionRequestResult "approved" Nothing))
              }
        _ <- createS1 fake client config
        notify fake "session.event" $ object
          [ "sessionId" .= ("s1" :: Text), "event" .= permissionRequested [] ]
        (pid, permission) <- expectRequest fake "session.permissions.handlePendingPermissionRequest"
        field "result" permission `shouldBe` object [ "kind" .= ("approve-once" :: Text) ]
        respond fake pid success
        notify fake "session.event" $ object
          [ "sessionId" .= ("s1" :: Text), "event" .= toolRequested "req-1" "encrypt_string" [] ]
        (rid, tool) <- expectRequest fake "session.tools.handlePendingToolCall"
        field "result" tool `shouldBe` String "HELLO"
        respond fake rid success

    it "enables the host policy pre-check and routes hostPolicy.preCheck" $
      withClient $ \fake client -> do
        seen <- newEmptyMVar
        let options = HostPolicyPreCheckOptions 7 $ \req -> do
              putMVar seen req
              pure (HostPolicyPreCheckResult HostPolicyApprove 7)
        withAsync (createSession client defaultSessionConfig { scHostPolicyPreCheck = Just options }) $ \creating -> do
          (rid, params) <- expectRequest fake "session.create"
          hasField "hostPolicyPreCheck" params `shouldBe` False
          hasField "hostPolicyPreCheck" (field "permissions" params) `shouldBe` False
          respond fake rid (object [ "sessionId" .= ("s1" :: Text) ])
          (cid, capsParams) <- expectRequest fake "session.permissions.getCapabilities"
          capsParams `shouldBe` object [ "sessionId" .= ("s1" :: Text) ]
          respond fake cid $ object
            [ "assistedApproval" .= True, "bypassPermissions" .= True, "hostPolicyPreCheck" .= True ]
          (fid, configure) <- expectRequest fake "session.permissions.configure"
          configure `shouldBe` object
            [ "sessionId" .= ("s1" :: Text)
            , "hostPolicyPreCheck" .= object [ "enabled" .= True, "policyRevision" .= (7 :: Int) ] ]
          respond fake fid success
          void (wait creating)
        let preCheck :: Text -> Value
            preCheck sid = object
              [ "sessionId" .= sid, "requestId" .= ("hp-1" :: Text)
              , "permissionRequest" .= object [ "kind" .= ("shell" :: Text) ]
              , "promptRequest" .= object [ "kind" .= ("shell" :: Text) ]
              , "policyRevision" .= (7 :: Int) ]
        answer <- request fake 900 "hostPolicy.preCheck" (preCheck "s1")
        field "result" answer `shouldBe` object
          [ "decision" .= ("approve" :: Text), "policyRevision" .= (7 :: Int) ]
        req <- takeMVar seen
        (hpcRequestId req, hpcPolicyRevision req) `shouldBe` ("hp-1", 7)
        missing <- request fake 901 "hostPolicy.preCheck" (preCheck "unknown")
        field "error" missing `shouldBe` object
          [ "code" .= (-32600 :: Int), "message" .= ("Host policy pre-check owner is unavailable" :: Text) ]

    it "does not configure the pre-check without the capability, and rejects sessions without a handler" $
      withClient $ \fake client -> do
        let options = HostPolicyPreCheckOptions 1 (\_ -> pure (HostPolicyPreCheckResult HostPolicyDefer 1))
        withAsync (createSession client defaultSessionConfig { scHostPolicyPreCheck = Just options }) $ \creating -> do
          (rid, _) <- expectRequest fake "session.create"
          respond fake rid (object [ "sessionId" .= ("s1" :: Text) ])
          (cid, _) <- expectRequest fake "session.permissions.getCapabilities"
          respond fake cid (object [ "assistedApproval" .= True, "bypassPermissions" .= False ])
          void (wait creating)
        expectSilence fake
        withAsync (createSession client defaultSessionConfig) $ \creating -> do
          (rid, _) <- expectRequest fake "session.create"
          respond fake rid (object [ "sessionId" .= ("s2" :: Text) ])
          void (wait creating)
        missing <- request fake 902 "hostPolicy.preCheck" $ object
          [ "sessionId" .= ("s2" :: Text), "requestId" .= ("hp-2" :: Text)
          , "permissionRequest" .= object [], "promptRequest" .= object [], "policyRevision" .= (1 :: Int) ]
        field "code" (field "error" missing) `shouldBe` Number (-32600)

    it "lists runtime commands, sending includeUnavailable only when set" $
      withClient $ \fake client -> do
        let catalog = object [ "commands" .= ([] :: [Value]) ]
        withAsync (listRuntimeCommands client defaultRuntimeCommandCatalogRequest { rccIncludeUnavailable = Just True }) $ \listing -> do
          (rid, params) <- expectRequest fake "commands.list"
          params `shouldBe` object [ "includeUnavailable" .= True ]
          respond fake rid catalog
          wait listing `shouldReturn` catalog
        withAsync (listRuntimeCommands client defaultRuntimeCommandCatalogRequest) $ \listing -> do
          (rid, params) <- expectRequest fake "commands.list"
          params `shouldBe` object []
          respond fake rid catalog
          wait listing `shouldReturn` catalog

    it "gets the context board consolidation prompt" $
      withClient $ \fake client ->
        withAsync (getContextBoardConsolidationPrompt client) $ \getting -> do
          (rid, params) <- expectRequest fake "contextBoard.getConsolidationPrompt"
          params `shouldBe` object []
          respond fake rid (object [ "prompt" .= ("Consolidate the board." :: Text) ])
          wait getting `shouldReturn` "Consolidate the board."

  describe "SessionEvent" $ do
    it "parses occurredAt when the envelope has it" $ do
      let decoded = Aeson.eitherDecode
            "{\"id\":\"e1\",\"timestamp\":\"2026-11-25T00:00:02Z\",\"occurredAt\":\"2026-11-25T00:00:01Z\",\"type\":\"assistant.message\",\"data\":{}}"
      fmap seOccurredAt decoded `shouldBe` Right (Just "2026-11-25T00:00:01Z")
      fmap seTimestamp decoded `shouldBe` Right "2026-11-25T00:00:02Z"
      fmap (field "occurredAt" . toJSON) decoded `shouldBe` Right (String "2026-11-25T00:00:01Z")

    it "has no occurredAt when the envelope lacks it" $
      fmap seOccurredAt (Aeson.eitherDecode "{\"id\":\"e1\",\"timestamp\":\"t\",\"type\":\"x\",\"data\":null}")
        `shouldBe` Right Nothing

    it "keeps the record syntax, matching, update, and show of SessionEvent" $ do
      let built = SessionEvent
            { seId = "e1", seTimestamp = "t", seParentId = Nothing, seEphemeral = Nothing
            , seAgentId = Nothing, seType = "x", seData = Null }
          updated = built { seType = "y" }
          describeEvent SessionEvent{..} = seId <> ":" <> seType
      describeEvent updated `shouldBe` "e1:y"
      seOccurredAt built `shouldBe` Nothing
      show built `shouldBe`
        "SessionEvent {seId = \"e1\", seTimestamp = \"t\", seParentId = Nothing, seEphemeral = Nothing, seAgentId = Nothing, seType = \"x\", seData = Null}"
