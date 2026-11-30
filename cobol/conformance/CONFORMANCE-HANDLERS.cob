      *================================================================*
      * CONFORMANCE-HANDLERS.cob                                       *
      * Callback programs of the conformance client: the custom tool,  *
      * the permission handler, the ask_user handler and the session  *
      * event observer. They record what they saw in CF-LOG.           *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CF-TOOL.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY "CONFORMANCE-LOG.cpy".
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-TOOL-INVOCATION WS-TOOL-RESULT.
           IF CF-TOOL-COUNT < 8
               ADD 1 TO CF-TOOL-COUNT
               MOVE WS-INVOKE-NAME TO CF-TOOL-NAME(CF-TOOL-COUNT)
               MOVE WS-INVOKE-ARGS TO CF-TOOL-ARGS(CF-TOOL-COUNT)
           END-IF
      *    Tool progress (experimental, best-effort): never fails the
      *    tool, also on runtimes without session.tools.reportProgress.
           IF CF-SCENARIO = "tool-progress"
               MOVE "encrypting" TO WS-INVOKE-PROGRESS
               CALL "COPILOT-REPORT-PROGRESS" USING WS-TOOL-INVOCATION
           END-IF
           SET TOOL-SUCCEEDED TO TRUE
           MOVE "HELLO" TO WS-TRES-OUTPUT
           GOBACK.
       END PROGRAM CF-TOOL.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. CF-PERMISSION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY "CONFORMANCE-LOG.cpy".
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-PERMISSION-REQUEST
           WS-PERMISSION-RESULT.
           IF CF-PERM-COUNT < 8
               ADD 1 TO CF-PERM-COUNT
               MOVE WS-PRQ-KIND TO CF-PERM-KIND(CF-PERM-COUNT)
           END-IF
           IF CF-SCENARIO = "permission-reject"
               SET PRS-REJECT TO TRUE
           ELSE
               SET PRS-APPROVE-ONCE TO TRUE
           END-IF
           GOBACK.
       END PROGRAM CF-PERMISSION.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. CF-USER-INPUT.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY "CONFORMANCE-LOG.cpy".
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-USER-INPUT-REQ WS-USER-INPUT-RESP.
           IF CF-INPUT-COUNT < 8
               ADD 1 TO CF-INPUT-COUNT
               MOVE WS-UIR-QUESTION TO CF-INPUT-QUESTION(CF-INPUT-COUNT)
           END-IF
           MOVE "Option A" TO WS-UIRESP-ANSWER
           SET UIRESP-WAS-FREEFORM-NO TO TRUE
           GOBACK.
       END PROGRAM CF-USER-INPUT.

       IDENTIFICATION DIVISION.
       PROGRAM-ID. CF-EVENTS.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY "CONFORMANCE-LOG.cpy".
       01  EV-KEY                   PIC X(32)   VALUE SPACES.
       01  EV-KEY-LEN               PIC 9(3)    VALUE 0.
       01  EV-VALUE                 PIC X(512)  VALUE SPACES.
       01  EV-VALUE-LEN             PIC 9(4)    VALUE 0.
       01  EV-POS                   PIC 9(5)    VALUE 0.
       01  EV-END                   PIC 9(5)    VALUE 0.
       01  EV-CHAR                  PIC X       VALUE SPACE.
       LINKAGE SECTION.
       COPY "COPILOT-TYPES.cpy".
       PROCEDURE DIVISION USING WS-SESSION-EVENT.
       EV-MAIN.
      *    Sub-agent events (agentId set) are not recorded.
           IF WS-EVT-AGENT-ID NOT = SPACES
               GOBACK
           END-IF
           EVALUATE WS-EVT-TYPE
               WHEN "tool.execution_progress"
                   MOVE "progressMessage" TO EV-KEY
                   PERFORM EV-STRING-MEMBER
                   IF CF-PROGRESS-COUNT < 8
                       ADD 1 TO CF-PROGRESS-COUNT
                       MOVE EV-VALUE
                           TO CF-PROGRESS-MSG(CF-PROGRESS-COUNT)
                   END-IF
               WHEN "session.error"
                   IF CF-SESSION-ERROR = SPACES
                       MOVE "message" TO EV-KEY
                       PERFORM EV-STRING-MEMBER
                       MOVE EV-VALUE TO CF-SESSION-ERROR
                       IF CF-SESSION-ERROR = SPACES
                           MOVE "(no message)" TO CF-SESSION-ERROR
                       END-IF
                   END-IF
               WHEN OTHER
                   CONTINUE
           END-EVALUATE
           GOBACK
           .

      *    EV-VALUE = the string member EV-KEY of the event data
      *    (top-level "key":"value"; \" and \\ unescaped, \n kept as a
      *    newline).
       EV-STRING-MEMBER.
           MOVE SPACES TO EV-VALUE
           MOVE 0 TO EV-VALUE-LEN
           MOVE FUNCTION LENGTH(FUNCTION TRIM(EV-KEY TRAILING))
               TO EV-KEY-LEN
           MOVE 0 TO EV-POS
           INSPECT WS-EVT-DATA TALLYING EV-POS FOR CHARACTERS
               BEFORE INITIAL '"progressMessage":"'
           IF EV-KEY = "message"
               MOVE 0 TO EV-POS
               INSPECT WS-EVT-DATA TALLYING EV-POS FOR CHARACTERS
                   BEFORE INITIAL '"message":"'
           END-IF
           COMPUTE EV-POS = EV-POS + EV-KEY-LEN + 5
           MOVE WS-EVT-DATA-LEN TO EV-END
           PERFORM UNTIL EV-POS > EV-END
                      OR WS-EVT-DATA(EV-POS:1) = '"'
                      OR EV-VALUE-LEN >= 512
               MOVE WS-EVT-DATA(EV-POS:1) TO EV-CHAR
               IF EV-CHAR = "\" AND EV-POS < EV-END
                   ADD 1 TO EV-POS
                   MOVE WS-EVT-DATA(EV-POS:1) TO EV-CHAR
                   IF EV-CHAR = "n"
                       MOVE X"0A" TO EV-CHAR
                   END-IF
               END-IF
               ADD 1 TO EV-VALUE-LEN
               MOVE EV-CHAR TO EV-VALUE(EV-VALUE-LEN:1)
               ADD 1 TO EV-POS
           END-PERFORM
           .
       END PROGRAM CF-EVENTS.
