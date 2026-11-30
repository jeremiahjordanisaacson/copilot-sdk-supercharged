      *================================================================*
      * TEST-CLIENT.cob                                                *
      * Unit-style tests for the Copilot SDK COBOL modules.            *
      * Uses EVALUATE TRUE for assertions and PERFORM for test         *
      * orchestration. Reports pass/fail counts at the end.            *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-CLIENT.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       REPOSITORY.
           FUNCTION ALL INTRINSIC.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "COPILOT-TYPES.cpy".
       COPY "COPILOT-VERSION.cpy".

       01  WS-TEST-COUNT            PIC 9(4)    VALUE 0.
       01  WS-PASS-COUNT            PIC 9(4)    VALUE 0.
       01  WS-FAIL-COUNT            PIC 9(4)    VALUE 0.
       01  WS-TEST-NAME             PIC X(64)   VALUE SPACES.
       01  WS-EXPECTED              PIC X(256)  VALUE SPACES.
       01  WS-ACTUAL                PIC X(256)  VALUE SPACES.

       01  WS-JSON-BUFFER           PIC X(8192) VALUE SPACES.
       01  WS-JSON-LEN              PIC 9(5)    VALUE 0.
       01  WS-EXPECTED-JSON         PIC X(1024) VALUE SPACES.

      *    Session engine working storage, with the session options and
      *    the work fields of the protocol 4 payload builder
      *    (COPILOT-SESSION-PROC.cpy is copied at the end).
       COPY "COPILOT-SESSION-WS.cpy".

      *    Callback controls and records (EXTERNAL, shared with
      *    TEST-HANDLERS.cob)
       COPY "TEST-SHARED.cpy".

      *    Scripted transport (tests/fake_pipe.c) work fields
       01  WS-T-METHOD              PIC X(64)   VALUE SPACES.
       01  WS-T-METHOD-CAP          BINARY-LONG        VALUE 64.
       01  WS-T-BODY                PIC X(1024) VALUE SPACES.
       01  WS-T-BODY-CAP            BINARY-LONG        VALUE 1024.
       01  WS-T-MESSAGE             PIC X(4096) VALUE SPACES.
       01  WS-T-MESSAGE-CAP         BINARY-LONG        VALUE 4096.
       01  WS-T-NEEDLE              PIC X(512)  VALUE SPACES.
       01  WS-T-NEEDLE-CAP          BINARY-LONG        VALUE 512.
       01  WS-T-NEEDLE-LEN          PIC 9(4)    VALUE 0.
       01  WS-T-WRITTEN             PIC X(8192) VALUE SPACES.
       01  WS-T-WRITTEN-CAP         BINARY-LONG        VALUE 8192.
       01  WS-T-COUNT               BINARY-LONG        VALUE 0.
       01  WS-T-RC                  BINARY-LONG        VALUE 0.
       01  WS-T-CODE                BINARY-LONG        VALUE 0.
       01  WS-T-EXPECTED-COUNT      PIC S9(9)   VALUE 0.
       01  WS-T-COUNT-ED            PIC -(8)9.
       01  WS-T-OK                  PIC 9       VALUE 0.
       01  WS-T-EVENT-TYPE          PIC X(64)   VALUE SPACES.
       01  WS-T-EVENT-SESSION       PIC X(64)   VALUE "sess-1".
       01  WS-T-EVENT-DATA          PIC X(2048) VALUE SPACES.
       01  WS-T-EVENT-EXTRA         PIC X(256)  VALUE SPACES.
       01  WS-T-RESPONSE            PIC X(8192) VALUE SPACES.
       01  WS-T-SCAN                PIC 9(5)    VALUE 0.

       PROCEDURE DIVISION.
       RUN-ALL-TESTS.
           DISPLAY "========================================"
           DISPLAY " Copilot SDK for COBOL - Test Suite"
           DISPLAY "========================================"
           DISPLAY " "

           PERFORM TEST-VERSION-COPYBOOK
           PERFORM TEST-TYPES-INITIALIZATION
           PERFORM TEST-TYPES-88-LEVELS
           PERFORM TEST-CLIENT-STATE-DEFAULTS
           PERFORM TEST-SESSION-CONFIG-DEFAULTS
           PERFORM TEST-SEND-OPTIONS-DEFAULTS
           PERFORM TEST-SEND-RESULT-DEFAULTS
           PERFORM TEST-RETURN-CODE-VALUES THRU RC-TEST-DONE
           PERFORM TEST-JSON-BUILD-REQUEST
           PERFORM TEST-JSON-BUILD-NOTIFICATION
           PERFORM TEST-SESSION-ID-EMPTY
           PERFORM TEST-TOOL-DEF-INIT
           PERFORM TEST-EVENT-TYPE-INIT
           PERFORM TEST-FRAMING-DEFAULTS
           PERFORM TEST-GROUPED-CREATE-PARAMS
           PERFORM TEST-GROUPED-RESUME-PARAMS
           PERFORM TEST-EMPTY-MODE-NEEDS-TOOLS
           PERFORM TEST-V32-SESSION-PAYLOAD
           PERFORM TEST-EVENT-TOOL-DISPATCH
           PERFORM TEST-TOOL-FAILURE-AND-PROGRESS
           PERFORM TEST-PERMISSION-DISPATCH
           PERFORM TEST-ELICITATION-AND-COMMANDS
           PERFORM TEST-EVENT-ENVELOPE
           PERFORM TEST-HOST-POLICY-PRE-CHECK
           PERFORM TEST-PERMISSION-CONFIGURE
           PERFORM TEST-SERVER-SCOPED-RPCS
           PERFORM TEST-CLIENT-AWAIT-QUEUES-EVENTS
           PERFORM TEST-SEND-TIMEOUT
           CALL "COPILOT-CLIENT-STOP" USING WS-RETURN-CODE

           DISPLAY " "
           DISPLAY "========================================"
           DISPLAY " Results: " WS-PASS-COUNT " passed, "
               WS-FAIL-COUNT " failed out of "
               WS-TEST-COUNT " tests"
           DISPLAY "========================================"

           IF WS-FAIL-COUNT > 0
               DISPLAY "FAIL: Some tests failed!"
               STOP RUN WITH ERROR STATUS 1
           ELSE
               DISPLAY "OK: All tests passed!"
               STOP RUN WITH NORMAL STATUS 0
           END-IF
           .

      *================================================================*
      * INDIVIDUAL TEST PARAGRAPHS                                     *
      *================================================================*

      *----------------------------------------------------------------*
      * TEST-VERSION-COPYBOOK: Verify version constants.               *
      *----------------------------------------------------------------*
       TEST-VERSION-COPYBOOK.
           MOVE "Version copybook values" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           EVALUATE TRUE
               WHEN WS-PROTO-MAJOR = 4
                AND WS-PROTO-MIN = 4
                AND WS-PROTO-MAX = 4
                AND WS-SDK-NAME = "copilot-sdk-cobol"
                AND WS-SDK-VERSION = "3.1.1"
                AND WS-PROTO-STRING = "4"
                   PERFORM RECORD-PASS
               WHEN OTHER
                   MOVE "4, copilot-sdk-cobol, 3.1.1"
                       TO WS-EXPECTED
                   STRING WS-PROTO-MAJOR ", "
                       FUNCTION TRIM(WS-SDK-NAME) ", "
                       FUNCTION TRIM(WS-SDK-VERSION)
                       DELIMITED SIZE INTO WS-ACTUAL
                   END-STRING
                   PERFORM RECORD-FAIL
           END-EVALUATE
           .

      *----------------------------------------------------------------*
      * TEST-TYPES-INITIALIZATION: Verify types default values.        *
      *----------------------------------------------------------------*
       TEST-TYPES-INITIALIZATION.
           MOVE "Types default initialization" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           EVALUATE TRUE
               WHEN WS-CLI-PATH = SPACES
                AND WS-AUTO-START = 1
                AND WS-CLIENT-ACTIVE = 0
                AND WS-REQUEST-ID = 0
                   PERFORM RECORD-PASS
               WHEN OTHER
                   MOVE "SPACES, 1, 0, 0" TO WS-EXPECTED
                   MOVE "Unexpected defaults" TO WS-ACTUAL
                   PERFORM RECORD-FAIL
           END-EVALUATE
           .

      *----------------------------------------------------------------*
      * TEST-TYPES-88-LEVELS: Verify 88-level condition names.         *
      *----------------------------------------------------------------*
       TEST-TYPES-88-LEVELS.
           MOVE "88-level condition names" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           EVALUATE TRUE
               WHEN CLIENT-IS-STOPPED
                AND SESSION-IS-CLOSED
                AND STREAMING-OFF
                AND RESP-IS-OK
                AND RESULT-IS-OK
                   PERFORM RECORD-PASS
               WHEN OTHER
                   MOVE "All false by default" TO WS-EXPECTED
                   MOVE "Some 88-levels wrong" TO WS-ACTUAL
                   PERFORM RECORD-FAIL
           END-EVALUATE
           .

      *----------------------------------------------------------------*
      * TEST-CLIENT-STATE-DEFAULTS: Check client state initialization. *
      *----------------------------------------------------------------*
       TEST-CLIENT-STATE-DEFAULTS.
           MOVE "Client state defaults" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           EVALUATE TRUE
               WHEN WS-CLIENT-PID = 0
                AND WS-STDIN-HANDLE = 0
                AND WS-STDOUT-HANDLE = 0
                AND WS-LAST-ERROR = SPACES
                   PERFORM RECORD-PASS
               WHEN OTHER
                   MOVE "All zeros and spaces" TO WS-EXPECTED
                   MOVE "Non-default values found" TO WS-ACTUAL
                   PERFORM RECORD-FAIL
           END-EVALUATE
           .

      *----------------------------------------------------------------*
      * TEST-SESSION-CONFIG-DEFAULTS: Check session config init.       *
      *----------------------------------------------------------------*
       TEST-SESSION-CONFIG-DEFAULTS.
           MOVE "Session config defaults" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           EVALUATE TRUE
               WHEN WS-SESS-AGENT-NAME = SPACES
                AND WS-SESS-STREAMING = 0
                AND WS-SESS-HISTORY-LEN = 100
                   PERFORM RECORD-PASS
               WHEN OTHER
                   MOVE "SPACES, 0, 100" TO WS-EXPECTED
                   MOVE "Bad session defaults" TO WS-ACTUAL
                   PERFORM RECORD-FAIL
           END-EVALUATE
           .

      *----------------------------------------------------------------*
      * TEST-SEND-OPTIONS-DEFAULTS: Check send options init.           *
      *----------------------------------------------------------------*
       TEST-SEND-OPTIONS-DEFAULTS.
           MOVE "Send options defaults" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           EVALUATE TRUE
               WHEN WS-SEND-MESSAGE = SPACES
                AND WS-SEND-TIMEOUT-MS = 30000
                   PERFORM RECORD-PASS
               WHEN OTHER
                   MOVE "SPACES, 30000" TO WS-EXPECTED
                   MOVE "Bad send defaults" TO WS-ACTUAL
                   PERFORM RECORD-FAIL
           END-EVALUATE
           .

      *----------------------------------------------------------------*
      * TEST-SEND-RESULT-DEFAULTS: Check send result init.             *
      *----------------------------------------------------------------*
       TEST-SEND-RESULT-DEFAULTS.
           MOVE "Send result defaults" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           EVALUATE TRUE
               WHEN WS-RESULT-MESSAGE = SPACES
                AND WS-RESULT-IS-ERROR = 0
                AND RESULT-IS-OK
                   PERFORM RECORD-PASS
               WHEN OTHER
                   MOVE "SPACES, 0, true" TO WS-EXPECTED
                   MOVE "Bad result defaults" TO WS-ACTUAL
                   PERFORM RECORD-FAIL
           END-EVALUATE
           .

      *----------------------------------------------------------------*
      * TEST-RETURN-CODE-VALUES: Verify return code 88-levels.         *
      *----------------------------------------------------------------*
       TEST-RETURN-CODE-VALUES.
           MOVE "Return code 88-levels" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           MOVE 0 TO WS-RETURN-CODE
           EVALUATE TRUE
               WHEN RC-SUCCESS
                   MOVE -1 TO WS-RETURN-CODE
                   IF RC-ERROR
                       MOVE -2 TO WS-RETURN-CODE
                       IF RC-TIMEOUT
                           MOVE -3 TO WS-RETURN-CODE
                           IF RC-PARSE-ERROR
                               MOVE -4 TO WS-RETURN-CODE
                               IF RC-CONNECTION-ERROR
                                   PERFORM RECORD-PASS
                               ELSE
                                   GO TO RC-TEST-FAIL
                               END-IF
                           ELSE
                               GO TO RC-TEST-FAIL
                           END-IF
                       ELSE
                           GO TO RC-TEST-FAIL
                       END-IF
                   ELSE
                       GO TO RC-TEST-FAIL
                   END-IF
               WHEN OTHER
                   GO TO RC-TEST-FAIL
           END-EVALUATE
           MOVE 0 TO WS-RETURN-CODE
           GO TO RC-TEST-DONE
           .
       RC-TEST-FAIL.
           MOVE "0,-1,-2,-3,-4 map correctly" TO WS-EXPECTED
           MOVE "88-level mismatch" TO WS-ACTUAL
           PERFORM RECORD-FAIL
           MOVE 0 TO WS-RETURN-CODE
           .
       RC-TEST-DONE.
           EXIT.

      *----------------------------------------------------------------*
      * TEST-JSON-BUILD-REQUEST: Verify JSON request building.         *
      *----------------------------------------------------------------*
       TEST-JSON-BUILD-REQUEST.
           MOVE "JSON-RPC request building" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           MOVE "ping"   TO WS-REQ-METHOD
           MOVE 1        TO WS-REQ-ID
           MOVE SPACES   TO WS-REQ-PARAMS

           MOVE '{"jsonrpc":"2.0","method":"ping","id":1}'
               TO WS-EXPECTED

           MOVE SPACES TO WS-JSON-BUFFER
           MOVE 1 TO WS-JSON-LEN

           STRING
               '{"jsonrpc":"2.0","method":"'
               FUNCTION TRIM(WS-REQ-METHOD)
               '","id":1}'
               DELIMITED SIZE
               INTO WS-JSON-BUFFER
               WITH POINTER WS-JSON-LEN
           END-STRING
           SUBTRACT 1 FROM WS-JSON-LEN

           MOVE WS-JSON-BUFFER TO WS-ACTUAL

           IF FUNCTION TRIM(WS-ACTUAL TRAILING) =
              FUNCTION TRIM(WS-EXPECTED TRAILING)
               PERFORM RECORD-PASS
           ELSE
               PERFORM RECORD-FAIL
           END-IF
           .

      *----------------------------------------------------------------*
      * TEST-JSON-BUILD-NOTIFICATION: Verify notification building.    *
      *----------------------------------------------------------------*
       TEST-JSON-BUILD-NOTIFICATION.
           MOVE "JSON-RPC notification building" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           MOVE SPACES TO WS-JSON-BUFFER
           MOVE 1 TO WS-JSON-LEN

           STRING
               '{"jsonrpc":"2.0","method":"session.event"}'
               DELIMITED SIZE
               INTO WS-JSON-BUFFER
               WITH POINTER WS-JSON-LEN
           END-STRING

           MOVE '{"jsonrpc":"2.0","method":"session.event"}'
               TO WS-EXPECTED
           MOVE WS-JSON-BUFFER TO WS-ACTUAL

           IF FUNCTION TRIM(WS-ACTUAL TRAILING) =
              FUNCTION TRIM(WS-EXPECTED TRAILING)
               PERFORM RECORD-PASS
           ELSE
               PERFORM RECORD-FAIL
           END-IF
           .

      *----------------------------------------------------------------*
      * TEST-SESSION-ID-EMPTY: Verify session ID starts empty.         *
      *----------------------------------------------------------------*
       TEST-SESSION-ID-EMPTY.
           MOVE "Session ID starts empty" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           IF WS-SESSION-ID = SPACES
               PERFORM RECORD-PASS
           ELSE
               MOVE "SPACES" TO WS-EXPECTED
               MOVE WS-SESSION-ID TO WS-ACTUAL
               PERFORM RECORD-FAIL
           END-IF
           .

      *----------------------------------------------------------------*
      * TEST-TOOL-DEF-INIT: Verify tool definition defaults.           *
      *----------------------------------------------------------------*
       TEST-TOOL-DEF-INIT.
           MOVE "Tool definition defaults" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           IF WS-TOOL-NAME = SPACES
              AND WS-TOOL-DESCRIPTION = SPACES
              AND WS-TOOL-SCHEMA = SPACES
               PERFORM RECORD-PASS
           ELSE
               MOVE "All SPACES" TO WS-EXPECTED
               MOVE "Non-space tool fields" TO WS-ACTUAL
               PERFORM RECORD-FAIL
           END-IF
           .

      *----------------------------------------------------------------*
      * TEST-EVENT-TYPE-INIT: Verify event type defaults.              *
      *----------------------------------------------------------------*
       TEST-EVENT-TYPE-INIT.
           MOVE "Event type defaults" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           IF WS-EVT-TYPE = SPACES
              AND WS-EVT-SESSION-ID = SPACES
              AND WS-EVT-DATA-LEN = 0
               PERFORM RECORD-PASS
           ELSE
               MOVE "SPACES, SPACES, 0" TO WS-EXPECTED
               MOVE "Bad event defaults" TO WS-ACTUAL
               PERFORM RECORD-FAIL
           END-IF
           .

      *----------------------------------------------------------------*
      * TEST-FRAMING-DEFAULTS: Verify content framing defaults.        *
      *----------------------------------------------------------------*
       TEST-FRAMING-DEFAULTS.
           MOVE "Content framing defaults" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           IF WS-CONTENT-LENGTH = 0
              AND WS-FRAME-BUFFER = SPACES
              AND WS-FRAME-BUF-LEN = 0
               PERFORM RECORD-PASS
           ELSE
               MOVE "0, SPACES, 0" TO WS-EXPECTED
               MOVE "Bad framing defaults" TO WS-ACTUAL
               PERFORM RECORD-FAIL
           END-IF
           .

      *----------------------------------------------------------------*
      * TEST-GROUPED-CREATE-PARAMS: The protocol 4 translation layer   *
      * groups flat options, keeps unknown keys at the root and        *
      * escapes strings for session.create.                            *
      *----------------------------------------------------------------*
       TEST-GROUPED-CREATE-PARAMS.
           MOVE "Grouped session.create params" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           MOVE "claude-sonnet-4.5" TO WS-SESS-MODEL
           MOVE "C:\repo" TO WS-SESS-WORKING-DIR
           SET STREAMING-ON TO TRUE
           SET REWIND-ON TO TRUE
           MOVE "high" TO WS-REASONING-EFFORT
           MOVE '["view","grep"]' TO WS-AVAILABLE-TOOLS
           SET SANDBOX-BYPASS-ON TO TRUE
           SET TRUST-WD-SESSION TO TRUE

           SET PB-FOR-CREATE TO TRUE
           PERFORM BUILD-SESSION-PARAMS

           MOVE SPACES TO WS-EXPECTED-JSON
           STRING
               '{"model":"claude-sonnet-4.5",'
               '"workingDirectory":"C:\\repo",'
               '"rewindEnabled":true,'
               '"inference":{"reasoningEffort":"high"},'
               '"tools":{"availableTools":["view","grep"]},'
               '"permissions":{"sandbox":{"allowBypass":true}},'
               '"events":{"streaming":true},'
               '"filesystem":{"trustWorkingDirectory":"session"}}'
               DELIMITED SIZE INTO WS-EXPECTED-JSON
           END-STRING
           PERFORM CHECK-PARAMS-JSON
           .

      *----------------------------------------------------------------*
      * TEST-GROUPED-RESUME-PARAMS: Resume adds sessionId and the      *
      * resume-only root keys and drops create-only members.           *
      *----------------------------------------------------------------*
       TEST-GROUPED-RESUME-PARAMS.
           MOVE "Grouped session.resume params" TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           MOVE "sess-1" TO WS-SESSION-ID
           SET RESUME-EVENT-SUPPRESSED TO TRUE
           SET PB-FOR-RESUME TO TRUE
           PERFORM BUILD-SESSION-PARAMS

      *    trustWorkingDirectory is create only, so the filesystem
      *    group is not written at all.
           MOVE SPACES TO WS-EXPECTED-JSON
           STRING
               '{"sessionId":"sess-1",'
               '"model":"claude-sonnet-4.5",'
               '"workingDirectory":"C:\\repo",'
               '"suppressResumeEvent":true,'
               '"rewindEnabled":true,'
               '"inference":{"reasoningEffort":"high"},'
               '"tools":{"availableTools":["view","grep"]},'
               '"permissions":{"sandbox":{"allowBypass":true}},'
               '"events":{"streaming":true}}'
               DELIMITED SIZE INTO WS-EXPECTED-JSON
           END-STRING
           PERFORM CHECK-PARAMS-JSON
           .

      *----------------------------------------------------------------*
      * TEST-EMPTY-MODE-NEEDS-TOOLS: Client mode "empty" rejects a     *
      * session without availableTools.                                *
      *----------------------------------------------------------------*
       TEST-EMPTY-MODE-NEEDS-TOOLS.
           MOVE "Empty client mode requires availableTools"
               TO WS-TEST-NAME
           ADD 1 TO WS-TEST-COUNT

           SET CLIENT-MODE-EMPTY TO TRUE
           MOVE SPACES TO WS-AVAILABLE-TOOLS
           SET PB-FOR-CREATE TO TRUE
           PERFORM BUILD-SESSION-PARAMS

           IF PB-FAILED AND WS-RETURN-CODE = -1
               PERFORM RECORD-PASS
           ELSE
               MOVE "PB-FAILED, return code -1" TO WS-EXPECTED
               MOVE "params were built" TO WS-ACTUAL
               PERFORM RECORD-FAIL
           END-IF
           SET CLIENT-MODE-CODING-AGENT TO TRUE
           MOVE 0 TO WS-RETURN-CODE
           .

      *================================================================*
      * v3.2.0 TESTS: protocol 4 event dispatch over the scripted     *
      * transport (tests/fake_pipe.c) and the new session options.    *
      *================================================================*

      *----------------------------------------------------------------*
      * TEST-V32-SESSION-PAYLOAD: extensionSources (only the set       *
      * sources), extensionPaths (also '[]') and the MCP server with   *
      * deferTools, on create and resume; nothing when unset.          *
      *----------------------------------------------------------------*
       TEST-V32-SESSION-PAYLOAD.
           SET EXT-SOURCE-USER-ON TO TRUE
           SET EXT-SOURCE-PLUGINS-OFF TO TRUE
           MOVE "[]" TO WS-EXTENSION-PATHS
           MOVE "files" TO WS-MCP-SERVER-NAME
           MOVE "node" TO WS-MCP-SERVER-CMD
           MOVE '["server.js"]' TO WS-MCP-SERVER-ARGS
           SET MCP-DEFER-TOOLS-NEVER TO TRUE

           SET PB-FOR-CREATE TO TRUE
           PERFORM BUILD-SESSION-PARAMS
           MOVE "Create sends extensionSources (set keys only)"
               TO WS-TEST-NAME
           MOVE '"extensionSources":{"user":true,"plugins":false}'
               TO WS-T-NEEDLE
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-PARAMS-COUNT
           MOVE "Create sends an empty extensionPaths list"
               TO WS-TEST-NAME
           MOVE '"extensionPaths":[]' TO WS-T-NEEDLE
           PERFORM EXPECT-PARAMS-COUNT
           MOVE "Create sends the MCP server with deferTools"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"mcp":{"servers":{"files":{"type":"stdio",'
               '"command":"node","args":["server.js"],'
               '"deferTools":"never"}},"envValueMode":"direct"}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           PERFORM EXPECT-PARAMS-COUNT

           MOVE '["bash"]' TO WS-EXCLUDED-TOOLS
           PERFORM BUILD-SESSION-PARAMS
           MOVE SPACES TO WS-EXCLUDED-TOOLS
           MOVE "Create sends tools.excludedTools" TO WS-TEST-NAME
           MOVE '"tools":{"excludedTools":["bash"]}' TO WS-T-NEEDLE
           PERFORM EXPECT-PARAMS-COUNT

           MOVE "sess-1" TO WS-SESSION-ID
           SET PB-FOR-RESUME TO TRUE
           PERFORM BUILD-SESSION-PARAMS
           MOVE "Resume sends extensionSources and extensionPaths"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"extensionSources":{"user":true,"plugins":false},'
               '"extensionPaths":[]'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           PERFORM EXPECT-PARAMS-COUNT

           MOVE SPACES TO WS-EXT-SOURCE-USER WS-EXT-SOURCE-PLUGINS
           MOVE SPACES TO WS-EXTENSION-PATHS
           MOVE SPACES TO WS-MCP-SERVER-NAME WS-MCP-SERVER-CMD
           MOVE SPACES TO WS-MCP-SERVER-ARGS WS-MCP-DEFER-TOOLS
           MOVE SPACES TO WS-SESSION-ID
           SET PB-FOR-CREATE TO TRUE
           PERFORM BUILD-SESSION-PARAMS
           MOVE "Unset extension options are omitted" TO WS-TEST-NAME
           MOVE '"extension' TO WS-T-NEEDLE
           MOVE 0 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-PARAMS-COUNT
           MOVE "Unset MCP servers are omitted" TO WS-TEST-NAME
           MOVE '"servers"' TO WS-T-NEEDLE
           PERFORM EXPECT-PARAMS-COUNT
           .

      *----------------------------------------------------------------*
      * TEST-EVENT-TOOL-DISPATCH: external_tool.requested runs the     *
      * tool program and answers with                                  *
      * session.tools.handlePendingToolCall; other tools, hasHandler   *
      * false and a repeated requestId get no answer;                  *
      * external_tool.completed before the answer's response and a     *
      * {"success":false} result do not break the turn.                *
      *----------------------------------------------------------------*
       TEST-EVENT-TOOL-DISPATCH.
           PERFORM RESET-FAKE
           PERFORM START-FAKE-CLIENT
           MOVE "Client starts and connects over the pipe transport"
               TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF WS-RETURN-CODE = 0
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK

           MOVE "encrypt_string" TO WS-TOOL-NAME
           MOVE "Encrypts a string" TO WS-TOOL-DESCRIPTION
           MOVE '{"type":"object"}' TO WS-TOOL-SCHEMA
           MOVE "TEST-TOOL" TO WS-TOOL-HANDLER-PGM
           MOVE "TEST-PERMISSION" TO WS-PERMISSION-PGM
           MOVE "TEST-EVENTS" TO WS-EVENT-PGM
           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT
           MOVE "CREATE-SESSION over the transport" TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF WS-RETURN-CODE = 0 AND SESSION-IS-ACTIVE
              AND WS-SESSION-ID = "sess-1"
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           MOVE "Tool definition declares hasHandler true"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"definitions":[{"name":"encrypt_string",'
               '"description":"Encrypts a string",'
               '"parameters":{"type":"object"},"hasHandler":true}]'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE "Create payload sends permissions.request true"
               TO WS-TEST-NAME
           MOVE '"permissions":{"request":true' TO WS-T-NEEDLE
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE "external_tool.requested" TO WS-T-EVENT-TYPE
           MOVE SPACES TO WS-T-EVENT-DATA
           STRING '{"requestId":"r1","sessionId":"sess-1",'
               '"toolCallId":"call-1","toolName":"encrypt_string",'
               '"arguments":{"input":"Hello"}}'
               DELIMITED SIZE INTO WS-T-EVENT-DATA
           END-STRING
           PERFORM FEED-EVENT
           MOVE SPACES TO WS-T-EVENT-DATA
           STRING '{"requestId":"r2","sessionId":"sess-1",'
               '"toolCallId":"call-2","toolName":"other_tool",'
               '"arguments":{}}'
               DELIMITED SIZE INTO WS-T-EVENT-DATA
           END-STRING
           PERFORM FEED-EVENT
           MOVE SPACES TO WS-T-EVENT-DATA
           STRING '{"requestId":"r3","sessionId":"sess-1",'
               '"toolCallId":"call-3","toolName":"encrypt_string",'
               '"arguments":{"input":"x"},"hasHandler":false}'
               DELIMITED SIZE INTO WS-T-EVENT-DATA
           END-STRING
           PERFORM FEED-EVENT
           MOVE SPACES TO WS-T-EVENT-DATA
           STRING '{"requestId":"r1","sessionId":"sess-1",'
               '"toolCallId":"call-1","toolName":"encrypt_string",'
               '"arguments":{"input":"Hello"}}'
               DELIMITED SIZE INTO WS-T-EVENT-DATA
           END-STRING
           PERFORM FEED-EVENT
      *    The answer gets {"success":false}; external_tool.completed
      *    arrives before that response and session.idle after it.
           MOVE "session.tools.handlePendingToolCall" TO WS-T-METHOD
           MOVE '{"success":false}' TO WS-T-BODY
           PERFORM RESPOND
           MOVE "external_tool.completed" TO WS-T-EVENT-TYPE
           MOVE '{"requestId":"r1"}' TO WS-T-EVENT-DATA
           PERFORM BUILD-EVENT
           CALL "fake_pipe_before_response" USING
               BY REFERENCE WS-T-METHOD BY VALUE WS-T-METHOD-CAP
               BY REFERENCE WS-T-MESSAGE BY VALUE WS-T-MESSAGE-CAP
               RETURNING WS-T-RC
           END-CALL
           MOVE "session.idle" TO WS-T-EVENT-TYPE
           MOVE "{}" TO WS-T-EVENT-DATA
           PERFORM BUILD-EVENT
           CALL "fake_pipe_after_response" USING
               BY REFERENCE WS-T-METHOD BY VALUE WS-T-METHOD-CAP
               BY REFERENCE WS-T-MESSAGE BY VALUE WS-T-MESSAGE-CAP
               RETURNING WS-T-RC
           END-CALL

           MOVE "Use encrypt_string" TO WS-SEND-MESSAGE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT

           MOVE "Tool program ran once with the invocation"
               TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF TS-TOOL-CALLS = 1
              AND TS-TOOL-NAME = "encrypt_string"
              AND TS-TOOL-ARGS = '{"input":"Hello"}'
              AND TS-TOOL-CALL-ID = "call-1"
              AND TS-TOOL-SESSION-ID = "sess-1"
              AND TS-TOOL-REQUEST-ID = "r1"
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           MOVE "Answer is session.tools.handlePendingToolCall"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"method":"session.tools.handlePendingToolCall",'
               '"params":{"sessionId":"sess-1","requestId":"r1",'
               '"result":"HELLO"}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE "Exactly one tool answer (no duplicate, no other tool)"
               TO WS-TEST-NAME
           MOVE '"method":"session.tools.handlePendingToolCall"'
               TO WS-T-NEEDLE
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE "Turn ends without error ({success:false} ignored)"
               TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           CALL "fake_pipe_pending" RETURNING WS-T-COUNT END-CALL
           IF RESULT-IS-OK AND WS-RETURN-CODE = 0 AND WS-T-COUNT = 0
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           .

      *----------------------------------------------------------------*
      * TEST-TOOL-FAILURE-AND-PROGRESS: a failing tool answers with    *
      * error; progress sends session.tools.reportProgress with        *
      * sessionId, requestId and message, a failing progress RPC does  *
      * not fail the tool, and a report after the program returned     *
      * sends nothing.                                                 *
      *----------------------------------------------------------------*
       TEST-TOOL-FAILURE-AND-PROGRESS.
           MOVE "fail" TO TS-TOOL-MODE
           MOVE "external_tool.requested" TO WS-T-EVENT-TYPE
           MOVE SPACES TO WS-T-EVENT-DATA
           STRING '{"requestId":"r4","sessionId":"sess-1",'
               '"toolCallId":"call-4","toolName":"encrypt_string",'
               '"arguments":{"input":"Hi"}}'
               DELIMITED SIZE INTO WS-T-EVENT-DATA
           END-STRING
           PERFORM FEED-EVENT
           PERFORM FEED-IDLE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           MOVE "A failing tool answers with error" TO WS-TEST-NAME
           MOVE '"requestId":"r4","error":"boom"' TO WS-T-NEEDLE
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE "progress" TO TS-TOOL-MODE
           MOVE "session.tools.reportProgress" TO WS-T-METHOD
           MOVE "Method not found" TO WS-T-BODY
           MOVE -32601 TO WS-T-CODE
           PERFORM RESPOND-ERROR
           MOVE "external_tool.requested" TO WS-T-EVENT-TYPE
           MOVE SPACES TO WS-T-EVENT-DATA
           STRING '{"requestId":"r5","sessionId":"sess-1",'
               '"toolCallId":"call-5","toolName":"encrypt_string",'
               '"arguments":{"input":"Hello"}}'
               DELIMITED SIZE INTO WS-T-EVENT-DATA
           END-STRING
           PERFORM FEED-EVENT
           PERFORM FEED-IDLE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           MOVE "Progress sends session.tools.reportProgress"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"method":"session.tools.reportProgress",'
               '"params":{"sessionId":"sess-1","requestId":"r5",'
               '"message":"encrypting"}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE "A failing progress RPC does not fail the tool"
               TO WS-TEST-NAME
           MOVE '"requestId":"r5","result":"HELLO"' TO WS-T-NEEDLE
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE TS-SAVED-INVOCATION TO WS-TOOL-INVOCATION
           MOVE "late" TO WS-INVOKE-PROGRESS
           CALL "COPILOT-REPORT-PROGRESS" USING WS-TOOL-INVOCATION
           MOVE "Progress after the program returned sends nothing"
               TO WS-TEST-NAME
           MOVE '"method":"session.tools.reportProgress"'
               TO WS-T-NEEDLE
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE "ok" TO TS-TOOL-MODE
           .

      *----------------------------------------------------------------*
      * TEST-PERMISSION-DISPATCH: permission.requested CALLs the       *
      * permission program and answers with session.permissions.       *
      * handlePendingPermissionRequest; legacy decisions are mapped,   *
      * resolvedByHook and no-result send nothing, a missing program   *
      * or unknown decision sends user-not-available.                  *
      *----------------------------------------------------------------*
       TEST-PERMISSION-DISPATCH.
           MOVE "approved" TO TS-PERM-DECISION
           MOVE "p1" TO WS-T-BODY
           PERFORM FEED-PERMISSION-TURN
           MOVE "Permission program receives the request"
               TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF TS-PERM-CALLS = 1 AND TS-PERM-KIND = "custom-tool"
              AND TS-PERM-TOOL-NAME = "encrypt_string"
              AND TS-PERM-REQUEST-ID = "p1"
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           MOVE "Legacy approved is sent as approve-once"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"method":"session.permissions.'
               'handlePendingPermissionRequest","params":{'
               '"sessionId":"sess-1","requestId":"p1",'
               '"result":{"kind":"approve-once"}}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE "denied-interactively-by-user" TO TS-PERM-DECISION
           MOVE "p2" TO WS-T-BODY
           PERFORM FEED-PERMISSION-TURN
           MOVE "Legacy denied kinds are sent as reject"
               TO WS-TEST-NAME
           MOVE '"requestId":"p2","result":{"kind":"reject"}}'
               TO WS-T-NEEDLE
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE "reject" TO TS-PERM-DECISION
           MOVE "Not now" TO TS-PERM-FEEDBACK
           MOVE "p3" TO WS-T-BODY
           PERFORM FEED-PERMISSION-TURN
           MOVE SPACES TO TS-PERM-FEEDBACK
           MOVE "Reject carries its feedback" TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"requestId":"p3","result":{"kind":"reject",'
               '"feedback":"Not now"}}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE "approve-once" TO TS-PERM-DECISION
           MOVE "permission.requested" TO WS-T-EVENT-TYPE
           MOVE SPACES TO WS-T-EVENT-DATA
           STRING '{"requestId":"p4","permissionRequest":'
               '{"kind":"shell"},"resolvedByHook":true}'
               DELIMITED SIZE INTO WS-T-EVENT-DATA
           END-STRING
           PERFORM FEED-EVENT
           PERFORM FEED-IDLE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           MOVE "resolvedByHook gets no answer" TO WS-TEST-NAME
           MOVE '"requestId":"p4"' TO WS-T-NEEDLE
           MOVE 0 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE "no-result" TO TS-PERM-DECISION
           MOVE "p5" TO WS-T-BODY
           PERFORM FEED-PERMISSION-TURN
           MOVE "no-result gets no answer" TO WS-TEST-NAME
           MOVE '"requestId":"p5"' TO WS-T-NEEDLE
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE "maybe" TO TS-PERM-DECISION
           MOVE "p6" TO WS-T-BODY
           PERFORM FEED-PERMISSION-TURN
           MOVE "An unknown decision sends user-not-available"
               TO WS-TEST-NAME
           MOVE '"requestId":"p6","result":{"kind":"user-not-available"'
               TO WS-T-NEEDLE
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE "NO-SUCH-PROGRAM" TO WS-PERMISSION-PGM
           MOVE "p7" TO WS-T-BODY
           PERFORM FEED-PERMISSION-TURN
           MOVE "TEST-PERMISSION" TO WS-PERMISSION-PGM
           MOVE "A failing permission program sends user-not-available"
               TO WS-TEST-NAME
           MOVE '"requestId":"p7","result":{"kind":"user-not-available"'
               TO WS-T-NEEDLE
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE "approve-once" TO TS-PERM-DECISION
           .

      *----------------------------------------------------------------*
      * TEST-ELICITATION-AND-COMMANDS: the create payload declares     *
      * requestElicitation and the command; elicitation.requested and  *
      * command.execute are answered with session.ui.                  *
      * handlePendingElicitation and session.commands.                 *
      * handlePendingCommand.                                          *
      *----------------------------------------------------------------*
       TEST-ELICITATION-AND-COMMANDS.
           MOVE "TEST-ELICITATION" TO WS-ELICITATION-PGM
           MOVE "deploy" TO WS-CMD-NAME
           MOVE "Deploy the app" TO WS-CMD-DESCRIPTION
           MOVE "TEST-COMMAND" TO WS-COMMAND-PGM
           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT
           MOVE "Create payload declares requestElicitation"
               TO WS-TEST-NAME
           MOVE '"requestElicitation":true' TO WS-T-NEEDLE
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE "Create payload declares the command" TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"commands":[{"name":"deploy",'
               '"description":"Deploy the app"}]'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE "accept" TO TS-ELICIT-ACTION
           MOVE "elicitation.requested" TO WS-T-EVENT-TYPE
           MOVE SPACES TO WS-T-EVENT-DATA
           STRING '{"requestId":"el1","message":"Your name?",'
               '"requestedSchema":{"type":"object"},"mode":"form"}'
               DELIMITED SIZE INTO WS-T-EVENT-DATA
           END-STRING
           PERFORM FEED-EVENT
           PERFORM FEED-IDLE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           MOVE "Elicitation is answered with the program's result"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"method":"session.ui.handlePendingElicitation",'
               '"params":{"sessionId":"sess-1","requestId":"el1",'
               '"result":{"action":"accept","content":{"name":"Mona"}}}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE "Elicitation program receives message and mode"
               TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF TS-ELICIT-CALLS = 1 AND TS-ELICIT-MESSAGE = "Your name?"
              AND TS-ELICIT-MODE = "form"
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK

           MOVE "bogus" TO TS-ELICIT-ACTION
           MOVE "elicitation.requested" TO WS-T-EVENT-TYPE
           MOVE '{"requestId":"el2","message":"Again?"}'
               TO WS-T-EVENT-DATA
           PERFORM FEED-EVENT
           PERFORM FEED-IDLE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           MOVE "An invalid elicitation action sends cancel"
               TO WS-TEST-NAME
           MOVE '"requestId":"el2","result":{"action":"cancel"}}'
               TO WS-T-NEEDLE
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE SPACES TO WS-ELICITATION-PGM
           MOVE "elicitation.requested" TO WS-T-EVENT-TYPE
           MOVE '{"requestId":"el3","message":"Ignored?"}'
               TO WS-T-EVENT-DATA
           PERFORM FEED-EVENT
           PERFORM FEED-IDLE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           MOVE "Without an elicitation program nothing is answered"
               TO WS-TEST-NAME
           MOVE '"requestId":"el3"' TO WS-T-NEEDLE
           MOVE 0 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE "command.execute" TO WS-T-EVENT-TYPE
           MOVE SPACES TO WS-T-EVENT-DATA
           STRING '{"requestId":"c1","command":"/deploy prod",'
               '"commandName":"deploy","args":"prod"}'
               DELIMITED SIZE INTO WS-T-EVENT-DATA
           END-STRING
           PERFORM FEED-EVENT
           MOVE SPACES TO WS-T-EVENT-DATA
           STRING '{"requestId":"c2","command":"/unknown",'
               '"commandName":"unknown","args":""}'
               DELIMITED SIZE INTO WS-T-EVENT-DATA
           END-STRING
           PERFORM FEED-EVENT
           PERFORM FEED-IDLE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           MOVE "A handled command is answered without error"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"method":"session.commands.handlePendingCommand",'
               '"params":{"sessionId":"sess-1","requestId":"c1"}}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE "Command program receives the arguments"
               TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF TS-CMD-CALLS = 1 AND TS-CMD-ARGS = "prod"
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           MOVE "An unknown command is answered with an error"
               TO WS-TEST-NAME
           MOVE '"requestId":"c2","error":"Unknown command: unknown"'
               TO WS-T-NEEDLE
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE "Y" TO TS-CMD-FAIL
           MOVE "command.execute" TO WS-T-EVENT-TYPE
           MOVE SPACES TO WS-T-EVENT-DATA
           STRING '{"requestId":"c3","command":"/deploy",'
               '"commandName":"deploy","args":""}'
               DELIMITED SIZE INTO WS-T-EVENT-DATA
           END-STRING
           PERFORM FEED-EVENT
           PERFORM FEED-IDLE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           MOVE SPACE TO TS-CMD-FAIL
           MOVE "A failing command is answered with its error"
               TO WS-TEST-NAME
           MOVE '"requestId":"c3","error":"deploy failed"'
               TO WS-T-NEEDLE
           PERFORM EXPECT-WRITTEN-COUNT
           .

      *----------------------------------------------------------------*
      * TEST-EVENT-ENVELOPE: the event program gets every event with   *
      * occurredAt and agentId; the turn's result is the last          *
      * main-agent assistant.message; another session's events are    *
      * ignored.                                                       *
      *----------------------------------------------------------------*
       TEST-EVENT-ENVELOPE.
           MOVE SPACES TO TS-LAST-OCCURRED-AT TS-LAST-AGENT-ID
           MOVE "assistant.message" TO WS-T-EVENT-TYPE
           MOVE '{"content":"main answer"}' TO WS-T-EVENT-DATA
           MOVE ',"occurredAt":"2026-01-01T00:00:01.500Z"'
               TO WS-T-EVENT-EXTRA
           PERFORM FEED-EVENT
           MOVE '{"content":"from a sub-agent"}' TO WS-T-EVENT-DATA
           MOVE ',"agentId":"sub-1"' TO WS-T-EVENT-EXTRA
           PERFORM FEED-EVENT
           MOVE SPACES TO WS-T-EVENT-EXTRA
           MOVE "sess-other" TO WS-T-EVENT-SESSION
           MOVE '{"content":"another session"}' TO WS-T-EVENT-DATA
           PERFORM FEED-EVENT
           MOVE "sess-1" TO WS-T-EVENT-SESSION
           MOVE "tool.execution_progress" TO WS-T-EVENT-TYPE
           MOVE '{"toolCallId":"call-9","progressMessage":"half way"}'
               TO WS-T-EVENT-DATA
           PERFORM FEED-EVENT
           PERFORM FEED-IDLE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           MOVE "occurredAt and agentId reach the event program"
               TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF TS-LAST-OCCURRED-AT = "2026-01-01T00:00:01.500Z"
              AND TS-LAST-AGENT-ID = "sub-1"
              AND TS-LAST-TIMESTAMP = "2026-01-01T00:00:00Z"
              AND TS-PROGRESS-SEEN =
                  '{"toolCallId":"call-9","progressMessage":"half way"}'
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           MOVE "Result is the last main-agent assistant.message"
               TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF WS-RESULT-MESSAGE = "main answer" AND RESULT-IS-OK
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           .

      *----------------------------------------------------------------*
      * TEST-HOST-POLICY-PRE-CHECK: without an owner hostPolicy.       *
      * preCheck gets -32600 with the exact message; with one,         *
      * getCapabilities then configure (only when the capability is   *
      * true) and the program's decision is returned.                  *
      *----------------------------------------------------------------*
       TEST-HOST-POLICY-PRE-CHECK.
           MOVE SPACES TO WS-T-MESSAGE
           STRING '{"jsonrpc":"2.0","id":901,'
               '"method":"hostPolicy.preCheck","params":{'
               '"sessionId":"sess-1","requestId":"hp1",'
               '"permissionRequest":{"kind":"shell"},'
               '"promptRequest":{"kind":"shell"},"policyRevision":3}}'
               DELIMITED SIZE INTO WS-T-MESSAGE
           END-STRING
           PERFORM FEED
           PERFORM FEED-IDLE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           MOVE "Pre-check without an owner answers -32600"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '{"jsonrpc":"2.0","id":901,"error":{"code":-32600,'
               '"message":"Host policy pre-check owner is unavailable"'
               '}}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE "session.permissions.getCapabilities" TO WS-T-METHOD
           MOVE SPACES TO WS-T-BODY
           STRING '{"assistedApproval":true,"bypassPermissions":false,'
               '"hostPolicyPreCheck":true}'
               DELIMITED SIZE INTO WS-T-BODY
           END-STRING
           PERFORM RESPOND
           MOVE "session.permissions.configure" TO WS-T-METHOD
           MOVE '{"success":true}' TO WS-T-BODY
           PERFORM RESPOND
           MOVE "TEST-HOST-POLICY" TO WS-HOST-POLICY-PGM
           MOVE 7 TO WS-HOST-POLICY-REVISION
           MOVE "approve" TO TS-HP-DECISION
           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT
           MOVE "Capabilities are read after create" TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF WS-RETURN-CODE = 0 AND PCAP-ASSISTED-APPROVAL-YES
              AND WS-PCAP-BYPASS-PERMISSIONS = "N"
              AND PCAP-HOST-POLICY-CHECK-YES
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           MOVE "Supported pre-check is configured with the revision"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"method":"session.permissions.configure","params":'
               '{"sessionId":"sess-1","hostPolicyPreCheck":'
               '{"enabled":true,"policyRevision":7}}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE SPACES TO WS-T-MESSAGE
           STRING '{"jsonrpc":"2.0","id":902,'
               '"method":"hostPolicy.preCheck","params":{'
               '"sessionId":"sess-1","requestId":"hp2",'
               '"permissionRequest":{"kind":"shell"},'
               '"promptRequest":{"kind":"shell"},"policyRevision":7}}'
               DELIMITED SIZE INTO WS-T-MESSAGE
           END-STRING
           PERFORM FEED
           PERFORM FEED-IDLE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           MOVE "Pre-check program's decision is returned"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '{"jsonrpc":"2.0","id":902,"result":'
               '{"decision":"approve","policyRevision":7}}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE "Pre-check program receives the request" TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF TS-HP-CALLS = 1 AND TS-HP-REVISION = 7
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK

           MOVE "session.permissions.getCapabilities" TO WS-T-METHOD
           MOVE '{"assistedApproval":false,"bypassPermissions":false}'
               TO WS-T-BODY
           PERFORM RESPOND
           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT
           MOVE "Unsupported pre-check is not configured"
               TO WS-TEST-NAME
           MOVE '"method":"session.permissions.configure"'
               TO WS-T-NEEDLE
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE "getCapabilities is sent after every create"
               TO WS-TEST-NAME
           MOVE '"method":"session.permissions.getCapabilities"'
               TO WS-T-NEEDLE
           MOVE 2 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE SPACES TO WS-HOST-POLICY-PGM
           MOVE 0 TO WS-HOST-POLICY-REVISION
           .

      *----------------------------------------------------------------*
      * TEST-PERMISSION-CONFIGURE: CONFIGURE-PERMISSIONS sends         *
      * sessionId with the caller's members.                           *
      *----------------------------------------------------------------*
       TEST-PERMISSION-CONFIGURE.
           MOVE '{"approveAllReadPermissionRequests":true}'
               TO WS-PCFG-PARAMS-JSON
           PERFORM CONFIGURE-PERMISSIONS
           MOVE "configure sends sessionId and the caller's members"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"params":{"sessionId":"sess-1",'
               '"approveAllReadPermissionRequests":true}}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE "configure reports success" TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF WS-RETURN-CODE = 0 AND PCFG-SUCCEEDED
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           MOVE "{ }" TO WS-PCFG-PARAMS-JSON
           PERFORM CONFIGURE-PERMISSIONS
           MOVE "An empty object sends sessionId only" TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"method":"session.permissions.configure",'
               '"params":{"sessionId":"sess-1"}}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           PERFORM EXPECT-WRITTEN-COUNT
           .

      *----------------------------------------------------------------*
      * TEST-SERVER-SCOPED-RPCS: commands.list with                    *
      * includeUnavailable and contextBoard.getConsolidationPrompt.    *
      *----------------------------------------------------------------*
       TEST-SERVER-SCOPED-RPCS.
           MOVE "commands.list" TO WS-T-METHOD
           MOVE SPACES TO WS-T-BODY
           STRING '{"commands":[{"name":"help","description":"Help",'
               '"kind":"runtime","allowDuringAgentExecution":true}]}'
               DELIMITED SIZE INTO WS-T-BODY
           END-STRING
           PERFORM RESPOND
           SET CCR-INCLUDE-UNAVAILABLE-YES TO TRUE
           CALL "COPILOT-LIST-COMMANDS" USING WS-COMMAND-CATALOG-REQ
               WS-T-RESPONSE WS-RETURN-CODE
           MOVE "commands.list sends includeUnavailable"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"method":"commands.list",'
               '"params":{"includeUnavailable":true}}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           MOVE 1 TO WS-T-EXPECTED-COUNT
           PERFORM EXPECT-WRITTEN-COUNT
           MOVE "commands.list returns the catalog" TO WS-TEST-NAME
           MOVE 0 TO WS-T-SCAN
           INSPECT WS-T-RESPONSE TALLYING WS-T-SCAN
               FOR ALL '"name":"help"'
           MOVE 0 TO WS-T-OK
           IF WS-RETURN-CODE = 0 AND WS-T-SCAN = 1
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           MOVE SPACE TO WS-CCR-INCLUDE-UNAVAILABLE
           CALL "COPILOT-LIST-COMMANDS" USING WS-COMMAND-CATALOG-REQ
               WS-T-RESPONSE WS-RETURN-CODE
           MOVE "commands.list without options sends {}"
               TO WS-TEST-NAME
           MOVE '"method":"commands.list","params":{}}' TO WS-T-NEEDLE
           PERFORM EXPECT-WRITTEN-COUNT

           MOVE "contextBoard.getConsolidationPrompt" TO WS-T-METHOD
           MOVE '{"prompt":"Merge the notes.\nKeep decisions."}'
               TO WS-T-BODY
           PERFORM RESPOND
           CALL "COPILOT-CONSOLIDATION-PROMPT" USING
               WS-CONSOLIDATION-PROMPT WS-T-RESPONSE WS-RETURN-CODE
           MOVE "Consolidation prompt is decoded" TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF WS-RETURN-CODE = 0
              AND WS-CONSOLIDATION-PROMPT(1:16) = "Merge the notes."
              AND WS-CONSOLIDATION-PROMPT(17:1) = X"0A"
              AND WS-CONSOLIDATION-PROMPT(18:16) = "Keep decisions. "
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           MOVE "contextBoard.getConsolidationPrompt sends {}"
               TO WS-TEST-NAME
           MOVE SPACES TO WS-T-NEEDLE
           STRING '"method":"contextBoard.getConsolidationPrompt",'
               '"params":{}}'
               DELIMITED SIZE INTO WS-T-NEEDLE
           END-STRING
           PERFORM EXPECT-WRITTEN-COUNT
           .

      *----------------------------------------------------------------*
      * TEST-CLIENT-AWAIT-QUEUES-EVENTS: a client-level request that   *
      * waits for its response keeps the events read meanwhile for the*
      * session engine.                                                *
      *----------------------------------------------------------------*
       TEST-CLIENT-AWAIT-QUEUES-EVENTS.
           MOVE "assistant.message" TO WS-T-EVENT-TYPE
           MOVE '{"content":"kept for the engine"}' TO WS-T-EVENT-DATA
           PERFORM FEED-EVENT
           MOVE "models.list" TO WS-T-METHOD
           MOVE '{"models":[]}' TO WS-T-BODY
           PERFORM RESPOND
           CALL "COPILOT-LIST-MODELS" USING WS-T-RESPONSE
               WS-RETURN-CODE
           MOVE "Client request returns its own response"
               TO WS-TEST-NAME
           MOVE 0 TO WS-T-SCAN
           INSPECT WS-T-RESPONSE TALLYING WS-T-SCAN
               FOR ALL '"models":[]'
           MOVE 0 TO WS-T-OK
           IF WS-RETURN-CODE = 0 AND WS-T-SCAN = 1
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           PERFORM FEED-IDLE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           MOVE "Events read meanwhile reach the session engine"
               TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF WS-RESULT-MESSAGE = "kept for the engine"
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           .

      *----------------------------------------------------------------*
      * TEST-SEND-TIMEOUT: SEND-MESSAGE stops waiting after            *
      * WS-SEND-TIMEOUT-MS without session.idle.                       *
      *----------------------------------------------------------------*
       TEST-SEND-TIMEOUT.
           MOVE 50 TO WS-SEND-TIMEOUT-MS
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           MOVE 30000 TO WS-SEND-TIMEOUT-MS
           MOVE "SEND-MESSAGE times out without session.idle"
               TO WS-TEST-NAME
           MOVE 0 TO WS-T-OK
           IF WS-RETURN-CODE = -2 AND RESULT-HAS-ERROR
              AND WS-RESULT-ERROR-MSG =
                  "Timeout after 50ms waiting for session.idle"
               MOVE 1 TO WS-T-OK
           END-IF
           PERFORM EXPECT-OK
           .

      *================================================================*
      * SCRIPTED TRANSPORT HELPERS                                     *
      *================================================================*

      *    Empty the scripted transport and register the responses of
      *    the requests every test makes.
       RESET-FAKE.
           CALL "fake_pipe_reset" RETURNING WS-T-RC END-CALL
           INITIALIZE TEST-SHARED
           MOVE "ok" TO TS-TOOL-MODE
           MOVE "approve-once" TO TS-PERM-DECISION
           MOVE "accept" TO TS-ELICIT-ACTION
           MOVE "approve" TO TS-HP-DECISION
           MOVE "connect" TO WS-T-METHOD
           MOVE '{"protocolVersion":4,"version":"1.0.113"}'
               TO WS-T-BODY
           PERFORM RESPOND
           MOVE "session.create" TO WS-T-METHOD
           MOVE '{"sessionId":"sess-1"}' TO WS-T-BODY
           PERFORM RESPOND
           MOVE "session.send" TO WS-T-METHOD
           MOVE '{"messageId":"m1"}' TO WS-T-BODY
           PERFORM RESPOND
           MOVE "session.tools.handlePendingToolCall" TO WS-T-METHOD
           MOVE '{"success":true}' TO WS-T-BODY
           PERFORM RESPOND
           .

       START-FAKE-CLIENT.
           MOVE "fake-copilot" TO WS-CLI-PATH
           MOVE SPACES TO WS-CLI-URL
           MOVE 1 TO WS-AUTO-START
           CALL "COPILOT-CLIENT-INIT" USING WS-CLIENT-OPTIONS
               WS-RETURN-CODE
           .

       RESPOND.
           CALL "fake_pipe_respond" USING
               BY REFERENCE WS-T-METHOD BY VALUE WS-T-METHOD-CAP
               BY REFERENCE WS-T-BODY BY VALUE WS-T-BODY-CAP
               RETURNING WS-T-RC
           END-CALL
           .

       RESPOND-ERROR.
           CALL "fake_pipe_respond_error" USING
               BY REFERENCE WS-T-METHOD BY VALUE WS-T-METHOD-CAP
               BY VALUE WS-T-CODE
               BY REFERENCE WS-T-BODY BY VALUE WS-T-BODY-CAP
               RETURNING WS-T-RC
           END-CALL
           .

       FEED.
           CALL "fake_pipe_feed" USING
               BY REFERENCE WS-T-MESSAGE BY VALUE WS-T-MESSAGE-CAP
               RETURNING WS-T-RC
           END-CALL
           .

      *    WS-T-MESSAGE = a session.event notification of
      *    WS-T-EVENT-SESSION with WS-T-EVENT-TYPE, WS-T-EVENT-DATA and
      *    the extra envelope members in WS-T-EVENT-EXTRA.
       BUILD-EVENT.
           MOVE SPACES TO WS-T-MESSAGE
           STRING '{"jsonrpc":"2.0","method":"session.event",'
               '"params":{"sessionId":"'
               FUNCTION TRIM(WS-T-EVENT-SESSION)
               '","event":{"type":"'
               FUNCTION TRIM(WS-T-EVENT-TYPE)
               '","data":'
               FUNCTION TRIM(WS-T-EVENT-DATA)
               ',"id":"evt-1","timestamp":"2026-01-01T00:00:00Z"'
               FUNCTION TRIM(WS-T-EVENT-EXTRA)
               '}}}'
               DELIMITED SIZE INTO WS-T-MESSAGE
           END-STRING
           .

       FEED-EVENT.
           PERFORM BUILD-EVENT
           PERFORM FEED
           .

       FEED-IDLE.
           MOVE "session.idle" TO WS-T-EVENT-TYPE
           MOVE "{}" TO WS-T-EVENT-DATA
           MOVE SPACES TO WS-T-EVENT-EXTRA
           PERFORM FEED-EVENT
           .

      *    One turn with a custom-tool permission.requested whose
      *    requestId is WS-T-BODY.
       FEED-PERMISSION-TURN.
           MOVE "permission.requested" TO WS-T-EVENT-TYPE
           MOVE SPACES TO WS-T-EVENT-DATA
           STRING '{"requestId":"' FUNCTION TRIM(WS-T-BODY) '",'
               '"permissionRequest":{"kind":"custom-tool",'
               '"toolCallId":"call-1","toolName":"encrypt_string",'
               '"args":{"input":"Hello"}},'
               '"promptRequest":{"kind":"custom-tool"},'
               '"agentMode":"interactive","permissionMode":"manual"}'
               DELIMITED SIZE INTO WS-T-EVENT-DATA
           END-STRING
           PERFORM FEED-EVENT
           PERFORM FEED-IDLE
           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
           .

      *    Check: WS-T-EXPECTED-COUNT written messages contain
      *    WS-T-NEEDLE.
       EXPECT-WRITTEN-COUNT.
           ADD 1 TO WS-TEST-COUNT
           CALL "fake_pipe_count_written" USING
               BY REFERENCE WS-T-NEEDLE BY VALUE WS-T-NEEDLE-CAP
               RETURNING WS-T-COUNT
           END-CALL
           IF WS-T-COUNT = WS-T-EXPECTED-COUNT
               PERFORM RECORD-PASS
           ELSE
               PERFORM REPORT-COUNT-FAIL
               CALL "fake_pipe_last_written" USING
                   BY REFERENCE WS-T-NEEDLE BY VALUE WS-T-NEEDLE-CAP
                   BY REFERENCE WS-T-WRITTEN BY VALUE WS-T-WRITTEN-CAP
                   RETURNING WS-T-RC
               END-CALL
               DISPLAY "    Last match: " FUNCTION TRIM(WS-T-WRITTEN)
           END-IF
           .

      *    Check: WS-T-EXPECTED-COUNT occurrences of WS-T-NEEDLE in
      *    WS-PARAMS-BUFFER.
       EXPECT-PARAMS-COUNT.
           ADD 1 TO WS-TEST-COUNT
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-T-NEEDLE TRAILING))
               TO WS-T-NEEDLE-LEN
           MOVE 0 TO WS-T-SCAN
           INSPECT WS-PARAMS-BUFFER TALLYING WS-T-SCAN
               FOR ALL WS-T-NEEDLE(1:WS-T-NEEDLE-LEN)
           MOVE WS-T-SCAN TO WS-T-COUNT
           IF WS-T-COUNT = WS-T-EXPECTED-COUNT
               PERFORM RECORD-PASS
           ELSE
               PERFORM REPORT-COUNT-FAIL
               DISPLAY "    Params: " FUNCTION TRIM(WS-PARAMS-BUFFER)
           END-IF
           .

       REPORT-COUNT-FAIL.
           MOVE SPACES TO WS-EXPECTED WS-ACTUAL
           MOVE WS-T-EXPECTED-COUNT TO WS-T-COUNT-ED
           STRING FUNCTION TRIM(WS-T-COUNT-ED) " x "
               FUNCTION TRIM(WS-T-NEEDLE)
               DELIMITED SIZE INTO WS-EXPECTED
           END-STRING
           MOVE WS-T-COUNT TO WS-T-COUNT-ED
           STRING FUNCTION TRIM(WS-T-COUNT-ED) " found"
               DELIMITED SIZE INTO WS-ACTUAL
           END-STRING
           PERFORM RECORD-FAIL
           .

      *    Check: WS-T-OK = 1.
       EXPECT-OK.
           ADD 1 TO WS-TEST-COUNT
           IF WS-T-OK = 1
               PERFORM RECORD-PASS
           ELSE
               MOVE "condition true" TO WS-EXPECTED
               MOVE SPACES TO WS-ACTUAL
               STRING "rc=" WS-RETURN-CODE " result="
                   FUNCTION TRIM(WS-RESULT-MESSAGE)
                   " error=" FUNCTION TRIM(WS-RESULT-ERROR-MSG)
                   DELIMITED SIZE INTO WS-ACTUAL
               END-STRING
               PERFORM RECORD-FAIL
           END-IF
           .

      *================================================================*
      * TEST HELPER PARAGRAPHS                                         *
      *================================================================*

      *----------------------------------------------------------------*
      * CHECK-PARAMS-JSON: Compare WS-PARAMS-BUFFER with               *
      * WS-EXPECTED-JSON.                                              *
      *----------------------------------------------------------------*
       CHECK-PARAMS-JSON.
           IF PB-OK AND WS-PARAMS-BUFFER = WS-EXPECTED-JSON
               PERFORM RECORD-PASS
           ELSE
               MOVE WS-EXPECTED-JSON TO WS-EXPECTED
               MOVE WS-PARAMS-BUFFER TO WS-ACTUAL
               PERFORM RECORD-FAIL
               DISPLAY "    Expected JSON: "
                   FUNCTION TRIM(WS-EXPECTED-JSON)
               DISPLAY "    Actual JSON:   "
                   FUNCTION TRIM(WS-PARAMS-BUFFER)
           END-IF
           .

      *----------------------------------------------------------------*
      * RECORD-PASS: Record a passing test.                            *
      *----------------------------------------------------------------*
       RECORD-PASS.
           ADD 1 TO WS-PASS-COUNT
           DISPLAY "  PASS: " FUNCTION TRIM(WS-TEST-NAME)
           .

      *----------------------------------------------------------------*
      * RECORD-FAIL: Record a failing test with details.               *
      *----------------------------------------------------------------*
       RECORD-FAIL.
           ADD 1 TO WS-FAIL-COUNT
           DISPLAY "  FAIL: " FUNCTION TRIM(WS-TEST-NAME)
           DISPLAY "    Expected: " FUNCTION TRIM(WS-EXPECTED)
           DISPLAY "    Actual:   " FUNCTION TRIM(WS-ACTUAL)
           .

      *----------------------------------------------------------------*
      * Session engine under test (includes the protocol 4 payload     *
      * builder, COPILOT-PARAMS.cpy).                                  *
      *----------------------------------------------------------------*
       COPY "COPILOT-SESSION-PROC.cpy".
