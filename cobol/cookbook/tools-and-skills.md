# Tools and Skills in COBOL

Patterns for defining custom tools and registering them with Copilot sessions.

## Scenario

Your application needs to give the AI assistant the ability to call custom COBOL functions (tools) so it can interact with your data, files, or business logic.

## Defining a Simple Tool

A tool is a CALLable program named in `WS-TOOL-HANDLER-PGM`. The session engine sends the
definition (`WS-TOOL-DEF`) in the create payload, and SDK protocol 4 asks for the tool with an
`external_tool.requested` session event: the engine CALLs your program and answers with
`session.tools.handlePendingToolCall`. Name a permission program as well: without
`permissions.request` the runtime denies custom tools without asking.

```cobol
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TOOL-EXAMPLE.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       COPY "COPILOT-VERSION.cpy".
       COPY "COPILOT-SESSION-WS.cpy".

       PROCEDURE DIVISION.
       MAIN-PARA.
           CALL "COPILOT-CLIENT-INIT"
               USING WS-CLIENT-OPTIONS WS-RETURN-CODE

      *    Define a tool that returns the current date
           MOVE "get_date" TO WS-TOOL-NAME
           MOVE "Returns the current system date"
               TO WS-TOOL-DESCRIPTION
           MOVE '{"type":"object","properties":{}}'
               TO WS-TOOL-SCHEMA
           MOVE "GET-DATE-TOOL" TO WS-TOOL-HANDLER-PGM
           MOVE "APPROVE-TOOLS" TO WS-PERMISSION-PGM

      *    Create the session with the tool
           MOVE "tool-agent" TO WS-SESS-AGENT-NAME
           MOVE "1.0.0" TO WS-SESS-AGENT-VER
           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT

      *    Ask something that triggers the tool
           MOVE "What is today's date?" TO WS-SEND-MESSAGE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           DISPLAY "Response: "
               FUNCTION TRIM(WS-RESULT-MESSAGE)

           PERFORM DESTROY-SESSION THRU DESTROY-SESSION-EXIT
           CALL "COPILOT-CLIENT-STOP" USING WS-RETURN-CODE
           STOP RUN
           .

       COPY "COPILOT-SESSION-PROC.cpy".
```

Link the callback programs with the main program:

```bash
cobc -x -I src -o tool-example tool-example.cob tool-programs.cob \
  src/COPILOT-CLIENT.cob src/copilot_pipe.c
```

## Handling Tool Invocations

The tool program receives the call in `WS-TOOL-INVOCATION` (`WS-INVOKE-NAME`, the raw JSON
arguments in `WS-INVOKE-ARGS`, the tool call id and the pending request id) and fills
`WS-TOOL-RESULT`. `TOOL-FAILED` sends `WS-TRES-OUTPUT` back as the error.

```cobol
       IDENTIFICATION DIVISION.
       PROGRAM-ID. GET-DATE-TOOL.
       DATA DIVISION.
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-TOOL-INVOCATION WS-TOOL-RESULT.
      *    Optional, experimental and best-effort progress report
           MOVE "Reading the system clock" TO WS-INVOKE-PROGRESS
           CALL "COPILOT-REPORT-PROGRESS" USING WS-TOOL-INVOCATION
           SET TOOL-SUCCEEDED TO TRUE
           MOVE FUNCTION CURRENT-DATE(1:8) TO WS-TRES-OUTPUT
           GOBACK.
       END PROGRAM GET-DATE-TOOL.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. APPROVE-TOOLS.
       DATA DIVISION.
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-PERMISSION-REQUEST
           WS-PERMISSION-RESULT.
      *    Protocol 4 decisions: approve-once, approve-for-session,
      *    approve-for-location, reject (optional feedback) or
      *    user-not-available
           IF WS-PRQ-KIND = "custom-tool"
               SET PRS-APPROVE-ONCE TO TRUE
           ELSE
               SET PRS-REJECT TO TRUE
           END-IF
           GOBACK.
       END PROGRAM APPROVE-TOOLS.
```

## Tool with Parameters

```cobol
      * Tool with a required "query" parameter
       DEFINE-SEARCH-TOOL.
           MOVE "search_records" TO WS-TOOL-NAME
           MOVE "Search business records by keyword"
               TO WS-TOOL-DESCRIPTION
           MOVE SPACES TO WS-TOOL-SCHEMA
           STRING
               '{"type":"object",'
               '"properties":{"query":{"type":"string",'
               '"description":"Search keyword"}},'
               '"required":["query"]}'
               DELIMITED SIZE
               INTO WS-TOOL-SCHEMA
           END-STRING
           MOVE "SEARCH-TOOL" TO WS-TOOL-HANDLER-PGM
           .
```

One tool definition (`WS-TOOL-DEF`) is sent per session; a single tool program can serve
several behaviors by inspecting `WS-INVOKE-ARGS`.
