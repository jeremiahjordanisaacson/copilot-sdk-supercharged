{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Conformance client for the protocol conformance suite
-- (@test/conformance/README.md@). It uses only the SDK's public API, so it
-- also shows a complete custom tool, permission, tool progress, and ask_user
-- flow.
module Main (main) where

import           Control.Exception       (SomeException, displayException, finally, fromException, throwIO, try)
import           Control.Monad           (unless, void, when)
import           Data.Aeson              (Value (..), encode, object, (.=))
import qualified Data.Aeson.Key          as Key
import qualified Data.Aeson.KeyMap       as KeyMap
import qualified Data.ByteString.Lazy    as LBS
import           Data.IORef
import           Data.Maybe              (fromMaybe)
import           Data.Text               (Text)
import qualified Data.Text               as T
import           System.Environment      (lookupEnv)
import           System.IO
import           Text.Read               (readMaybe)

import           Copilot.Client
import           Copilot.DefineTool      (defineTool, reportToolProgress)
import           Copilot.Session         (SessionError (..), onSessionEvent, sendAndWait)
import           Copilot.Types

-- | What the scenario observed, reported on the result line.
data Observed = Observed
  { obToolCalls          :: IORef [Value]
  , obPermissionRequests :: IORef [Value]
  , obProgressMessages   :: IORef [Text]
  , obUserInputRequests  :: IORef [Value]
  , obFinalMessage       :: IORef Text
  , obSessionError       :: IORef (Maybe Text)
  }

toolPrompt, askUserPrompt :: Text
toolPrompt    = "Use encrypt_string to encrypt this string: Hello"
askUserPrompt = "Ask me to choose between 'Option A' and 'Option B' using the ask_user tool. Wait for my response before continuing."

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  scenario <- maybe "" T.pack <$> lookupEnv "CONFORMANCE_SCENARIO"
  workDir <- lookupEnv "CONFORMANCE_WORK_DIR"
  limit <- maybe 180 id . (>>= readMaybe) <$> lookupEnv "CONFORMANCE_TIMEOUT_SECONDS"
  observed <- Observed <$> newIORef [] <*> newIORef [] <*> newIORef [] <*> newIORef []
                       <*> newIORef "" <*> newIORef Nothing
  outcome <- try (runScenario scenario workDir (max 10 (limit - 20 :: Int)) observed)
  sessionError <- readIORef (obSessionError observed)
  let failure = case outcome of
        Right () -> ("session.error: " <>) <$> sessionError
        Left (e :: SomeException) -> Just $ case fromException e of
          Just (SessionTimeout _) -> "timed out waiting for session.idle"
          Just (SessionErrorEvent message _) -> "session.error: " <> message
          _ -> maybe (T.pack (displayException e)) ("session.error: " <>) sessionError
  toolCalls <- readIORef (obToolCalls observed)
  permissionRequests <- readIORef (obPermissionRequests observed)
  progressMessages <- readIORef (obProgressMessages observed)
  userInputRequests <- readIORef (obUserInputRequests observed)
  finalMessage <- readIORef (obFinalMessage observed)
  LBS.putStr $ "CONFORMANCE_RESULT " <> encode (object
    [ "scenario"           .= scenario
    , "toolCalls"          .= toolCalls
    , "permissionRequests" .= permissionRequests
    , "progressMessages"   .= progressMessages
    , "userInputRequests"  .= userInputRequests
    , "finalMessage"       .= finalMessage
    , "error"              .= failure
    ]) <> "\n"
  hFlush stdout

runScenario :: Text -> Maybe FilePath -> Int -> Observed -> IO ()
runScenario scenario workDir waitSeconds observed = do
  unless (scenario `elem` ["tools", "permission-reject", "tool-progress", "ask-user"]) $
    throwIO $ userError ("unknown scenario: " <> T.unpack scenario)

  -- The CLI comes from COPILOT_CLI_PATH and inherits this process's
  -- environment; no token is configured.
  client <- newCopilotClient defaultClientOptions { ccoCwd = workDir }
  startClient client
  flip finally (void (stopClient client)) $ do
    let record ref value = atomicModifyIORef' ref (\values -> (values ++ [value], ()))

        encryptString = defineTool "encrypt_string" (Just "Encrypts a string")
          (Just $ object
            [ "type" .= ("object" :: Text)
            , "properties" .= object
                [ "input" .= object
                    [ "type" .= ("string" :: Text), "description" .= ("String to encrypt" :: Text) ] ]
            , "required" .= (["input"] :: [Text])
            ])
          (\args invocation -> do
            record (obToolCalls observed) $
              object [ "name" .= tiToolName invocation, "arguments" .= args ]
            when (scenario == "tool-progress") $
              reportToolProgress invocation "encrypting"
            pure $ ToolResultText $ case args of
              Object o | Just (String input) <- KeyMap.lookup (Key.fromText "input") o -> T.toUpper input
              _ -> "")

        onPermission request _sessionId = do
          record (obPermissionRequests observed) $ object [ "kind" .= prKind request ]
          pure $ PermissionRequestResult
            (if scenario == "permission-reject" then permissionReject else permissionApproveOnce)
            Nothing

        onUserInput request _sessionId = do
          record (obUserInputRequests observed) $ object [ "question" .= uirQuestion request ]
          pure (UserInputResponse "Option A" False)

        askUser = scenario == "ask-user"

    session <- createSession client defaultSessionConfig
      { scModel               = Just "claude-sonnet-4.5"
      , scWorkingDirectory    = T.pack <$> workDir
      , scTools               = [ encryptString | not askUser ]
      , scOnPermissionRequest = Just onPermission
      , scOnUserInputRequest  = if askUser then Just onUserInput else Nothing
      }

    -- Subscribe before sending; sub-agent events (non-empty agentId) are ignored.
    _ <- onSessionEvent session $ \evt ->
      when (fromMaybe "" (seAgentId evt) == "") $ case seType evt of
        "assistant.message" ->
          writeIORef (obFinalMessage observed) (textField "content" (seData evt))
        "tool.execution_progress" ->
          record (obProgressMessages observed) (textField "progressMessage" (seData evt))
        "session.error" ->
          modifyIORef' (obSessionError observed) $
            maybe (Just (textField "message" (seData evt))) Just
        _ -> pure ()

    void $ sendAndWait session
      (defaultMessageOptions (if askUser then askUserPrompt else toolPrompt))
      (Just (waitSeconds * 1000000))

textField :: Text -> Value -> Text
textField key (Object o) = case KeyMap.lookup (Key.fromText key) o of
  Just (String s) -> s
  _               -> ""
textField _ _ = ""
