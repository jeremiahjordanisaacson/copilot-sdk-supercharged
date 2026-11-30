      *================================================================*
      * TEST-HANDLERS.cob                                              *
      * Callback programs CALLed by the session engine in TEST-CLIENT  *
      * (tool, permission, elicitation, slash command, host policy and *
      * event observer). TEST-SHARED.cpy controls what they do and     *
      * records what they received.                                    *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-TOOL.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY "TEST-SHARED.cpy".
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-TOOL-INVOCATION WS-TOOL-RESULT.
           ADD 1 TO TS-TOOL-CALLS
           MOVE WS-INVOKE-NAME TO TS-TOOL-NAME
           MOVE WS-INVOKE-ARGS TO TS-TOOL-ARGS
           MOVE WS-INVOKE-ID TO TS-TOOL-CALL-ID
           MOVE WS-INVOKE-SESSION-ID TO TS-TOOL-SESSION-ID
           MOVE WS-INVOKE-REQUEST-ID TO TS-TOOL-REQUEST-ID
           EVALUATE TS-TOOL-MODE
               WHEN "fail"
                   SET TOOL-FAILED TO TRUE
                   MOVE "boom" TO WS-TRES-OUTPUT
               WHEN "progress"
                   MOVE "encrypting" TO WS-INVOKE-PROGRESS
                   CALL "COPILOT-REPORT-PROGRESS"
                       USING WS-TOOL-INVOCATION
                   SET TOOL-SUCCEEDED TO TRUE
                   MOVE "HELLO" TO WS-TRES-OUTPUT
               WHEN OTHER
                   SET TOOL-SUCCEEDED TO TRUE
                   MOVE "HELLO" TO WS-TRES-OUTPUT
           END-EVALUATE
      *    A copy of the invocation outlives the call (progress after
      *    return must do nothing).
           MOVE WS-TOOL-INVOCATION TO TS-SAVED-INVOCATION
           GOBACK.
       END PROGRAM TEST-TOOL.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-PERMISSION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY "TEST-SHARED.cpy".
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-PERMISSION-REQUEST
           WS-PERMISSION-RESULT.
           ADD 1 TO TS-PERM-CALLS
           MOVE WS-PRQ-KIND TO TS-PERM-KIND
           MOVE WS-PRQ-TOOL-NAME TO TS-PERM-TOOL-NAME
           MOVE WS-PRQ-REQUEST-ID TO TS-PERM-REQUEST-ID
           MOVE TS-PERM-DECISION TO WS-PRS-KIND
           MOVE TS-PERM-FEEDBACK TO WS-PRS-FEEDBACK
           GOBACK.
       END PROGRAM TEST-PERMISSION.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-ELICITATION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY "TEST-SHARED.cpy".
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-ELICITATION-REQUEST
           WS-ELICITATION-RESULT.
           ADD 1 TO TS-ELICIT-CALLS
           MOVE WS-ELQ-MESSAGE TO TS-ELICIT-MESSAGE
           MOVE WS-ELQ-MODE TO TS-ELICIT-MODE
           MOVE TS-ELICIT-ACTION TO WS-ELS-ACTION
           IF ELS-ACCEPT
               MOVE '{"name":"Mona"}' TO WS-ELS-CONTENT-JSON
           END-IF
           GOBACK.
       END PROGRAM TEST-ELICITATION.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-COMMAND.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY "TEST-SHARED.cpy".
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-COMMAND-CONTEXT WS-COMMAND-RESULT.
           ADD 1 TO TS-CMD-CALLS
           MOVE WS-CCX-ARGS TO TS-CMD-ARGS
           IF TS-CMD-FAIL = "Y"
               SET COMMAND-FAILED TO TRUE
               MOVE "deploy failed" TO WS-CRS-ERROR
           END-IF
           GOBACK.
       END PROGRAM TEST-COMMAND.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-HOST-POLICY.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY "TEST-SHARED.cpy".
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-HOST-POLICY-REQUEST
           WS-HOST-POLICY-RESULT.
           ADD 1 TO TS-HP-CALLS
           MOVE WS-HPQ-POLICY-REVISION TO TS-HP-REVISION
           MOVE TS-HP-DECISION TO WS-HPR-DECISION
           GOBACK.
       END PROGRAM TEST-HOST-POLICY.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. TEST-EVENTS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY "TEST-SHARED.cpy".
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-SESSION-EVENT.
           ADD 1 TO TS-EVENT-COUNT
           MOVE WS-EVT-TYPE TO TS-LAST-EVENT-TYPE
           MOVE WS-EVT-TIMESTAMP TO TS-LAST-TIMESTAMP
           IF WS-EVT-OCCURRED-AT NOT = SPACES
               MOVE WS-EVT-OCCURRED-AT TO TS-LAST-OCCURRED-AT
           END-IF
           IF WS-EVT-AGENT-ID NOT = SPACES
               MOVE WS-EVT-AGENT-ID TO TS-LAST-AGENT-ID
           END-IF
           IF WS-EVT-TYPE = "tool.execution_progress"
               MOVE WS-EVT-DATA TO TS-PROGRESS-SEEN
           END-IF
           GOBACK.
       END PROGRAM TEST-EVENTS.
