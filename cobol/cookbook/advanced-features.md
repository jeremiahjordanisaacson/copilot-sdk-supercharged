# Advanced Features in COBOL

System prompts, streaming, agent configuration, and protocol options.

## System Prompts

Customize the assistant's behavior for your domain:

```cobol
       SETUP-BANKING-SESSION.
           MOVE "banking-assistant" TO WS-SESS-AGENT-NAME
           MOVE "2.0.0" TO WS-SESS-AGENT-VER

           STRING
               "You are a COBOL banking assistant. "
               "Help with CICS transactions, DB2 queries, "
               "and JCL job streams. Always validate "
               "account numbers before processing."
               DELIMITED SIZE
               INTO WS-SESS-SYS-PROMPT
           END-STRING

           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT
           .
```

## Streaming Responses

Enable streaming to receive partial responses as they arrive:

```cobol
       SETUP-STREAMING.
           SET STREAMING-ON TO TRUE

           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT

      *    When streaming, you receive delta events
      *    The session module accumulates them for you
           MOVE "Explain VSAM file organization"
               TO WS-SEND-MESSAGE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT

      *    WS-RESULT-MESSAGE contains the full accumulated text
           DISPLAY FUNCTION TRIM(WS-RESULT-MESSAGE)
           .
```

## Custom Agent Identity

Set a unique agent name and version for tracking:

```cobol
       SETUP-CUSTOM-AGENT.
           MOVE "mainframe-modernizer" TO WS-SESS-AGENT-NAME
           MOVE "3.1.0" TO WS-SESS-AGENT-VER

      *    The SDK automatically includes:
      *    - sdkName:         "copilot-sdk-cobol"
      *    - sdkVersion:      from COPILOT-VERSION.cpy
      *    - protocolVersion: from COPILOT-VERSION.cpy
           .
```

## Adjusting History Length

Control how many previous turns the session remembers:

```cobol
      * Keep a short history for quick lookups
       MOVE 10 TO WS-SESS-HISTORY-LEN

      * Or a longer history for complex multi-turn analysis
       MOVE 500 TO WS-SESS-HISTORY-LEN
```

## Choosing the CLI and Starting It Later

The SDK starts the Copilot CLI over stdio: `WS-CLI-PATH`, else the `COPILOT_CLI_PATH`
environment variable, else `copilot` on the PATH. Connecting to an external CLI server
(`WS-CLI-URL`) is not supported; a non-blank URL makes the start fail with -4.

```cobol
       START-LATER.
           MOVE "/opt/copilot/bin/copilot" TO WS-CLI-PATH
           MOVE 0 TO WS-AUTO-START

           CALL "COPILOT-CLIENT-INIT"
               USING WS-CLIENT-OPTIONS WS-RETURN-CODE

           CALL "COPILOT-CLIENT-START" USING WS-RETURN-CODE

           IF NOT RC-SUCCESS
               CALL "COPILOT-CLIENT-STATUS" USING WS-CLIENT-STATE
               DISPLAY "Failed to start the CLI: "
                   FUNCTION TRIM(WS-LAST-ERROR)
               STOP RUN WITH STATUS 1
           END-IF
           .
```

## Using GitHub Token Authentication

```cobol
       SETUP-AUTH.
           MOVE SPACES TO WS-CLI-PATH
           ACCEPT WS-GITHUB-TOKEN FROM ENVIRONMENT "GITHUB_TOKEN"

           IF WS-GITHUB-TOKEN = SPACES
               DISPLAY "WARNING: GITHUB_TOKEN not set"
               DISPLAY "Falling back to gh CLI auth"
           END-IF

           CALL "COPILOT-CLIENT-INIT"
               USING WS-CLIENT-OPTIONS WS-RETURN-CODE
           .
```
