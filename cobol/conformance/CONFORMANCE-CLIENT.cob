      *================================================================*
      * CONFORMANCE-CLIENT.cob                                         *
      * Protocol conformance client for the COBOL SDK, run by          *
      * test/conformance/run.mjs (see conformance/README.md). It uses  *
      * only the public SDK: COPILOT-CLIENT entries, the session       *
      * engine copybooks and callback programs (CONFORMANCE-HANDLERS). *
      * Prints one line: CONFORMANCE_RESULT {json}.                    *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CONFORMANCE-CLIENT.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       REPOSITORY.
           FUNCTION ALL INTRINSIC.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "COPILOT-TYPES.cpy".
       COPY "COPILOT-VERSION.cpy".
       COPY "COPILOT-SESSION-WS.cpy".
       COPY "CONFORMANCE-LOG.cpy".

       01  CC-WORK-DIR              PIC X(256)  VALUE SPACES.
       01  CC-TIMEOUT-TEXT          PIC X(16)   VALUE SPACES.
       01  CC-TIMEOUT-SECONDS       PIC 9(6)    VALUE 0.
       01  CC-ERROR                 PIC X(1024) VALUE SPACES.
       01  CC-FINAL                 PIC X(4096) VALUE SPACES.
       01  CC-I                     PIC 9(4)    VALUE 0.
       01  CC-J                     PIC 9(5)    VALUE 0.
       01  CC-LEN                   PIC 9(5)    VALUE 0.
       01  CC-CHAR                  PIC X       VALUE SPACE.
       01  CC-HEX                   PIC X(16)
           VALUE "0123456789abcdef".
       01  CC-CODE                  PIC 9(3)    VALUE 0.
       01  CC-HI                    PIC 9(2)    VALUE 0.
       01  CC-LO                    PIC 9(2)    VALUE 0.
       01  CC-OUT                   PIC X(16000) VALUE SPACES.
       01  CC-PTR                   PIC 9(5)    VALUE 1.
       01  CC-TEXT                  PIC X(4096) VALUE SPACES.

       PROCEDURE DIVISION.
       MAIN-PARA.
           INITIALIZE CF-LOG
           ACCEPT CF-SCENARIO FROM ENVIRONMENT "CONFORMANCE_SCENARIO"
           ACCEPT CC-WORK-DIR FROM ENVIRONMENT "CONFORMANCE_WORK_DIR"
           ACCEPT CC-TIMEOUT-TEXT
               FROM ENVIRONMENT "CONFORMANCE_TIMEOUT_SECONDS"
      *    Stop waiting about 20 seconds before the runner's limit.
           MOVE 180 TO CC-TIMEOUT-SECONDS
           IF CC-TIMEOUT-TEXT NOT = SPACES
               IF FUNCTION TEST-NUMVAL(CC-TIMEOUT-TEXT) = 0
                   MOVE FUNCTION NUMVAL(CC-TIMEOUT-TEXT)
                       TO CC-TIMEOUT-SECONDS
               END-IF
           END-IF
           IF CC-TIMEOUT-SECONDS > 40
               SUBTRACT 20 FROM CC-TIMEOUT-SECONDS
           ELSE
               MOVE 20 TO CC-TIMEOUT-SECONDS
           END-IF

           EVALUATE CF-SCENARIO
               WHEN "tools"
               WHEN "permission-reject"
               WHEN "tool-progress"
               WHEN "ask-user"
                   PERFORM RUN-SCENARIO
               WHEN OTHER
                   STRING "unknown scenario: "
                       FUNCTION TRIM(CF-SCENARIO)
                       DELIMITED SIZE INTO CC-ERROR
                   END-STRING
           END-EVALUATE

           PERFORM PRINT-RESULT
           MOVE 0 TO RETURN-CODE
           STOP RUN
           .

      *----------------------------------------------------------------*
      * RUN-SCENARIO: Start the client (COPILOT_CLI_PATH over stdio,   *
      * inherited environment), create one session with the           *
      * scenario's tool and callbacks, send the prompt and wait for    *
      * session.idle.                                                  *
      *----------------------------------------------------------------*
       RUN-SCENARIO.
           MOVE SPACES TO WS-CLI-PATH WS-CLI-URL
           MOVE 1 TO WS-AUTO-START
           CALL "COPILOT-CLIENT-INIT" USING WS-CLIENT-OPTIONS
               WS-RETURN-CODE
           IF WS-RETURN-CODE NOT = 0
               CALL "COPILOT-CLIENT-STATUS" USING WS-CLIENT-STATE
               STRING "client start failed: "
                   FUNCTION TRIM(WS-LAST-ERROR)
                   DELIMITED SIZE INTO CC-ERROR
               END-STRING
               EXIT PARAGRAPH
           END-IF

           MOVE "claude-sonnet-4.5" TO WS-SESS-MODEL
           MOVE CC-WORK-DIR TO WS-SESS-WORKING-DIR
           MOVE "CF-PERMISSION" TO WS-PERMISSION-PGM
           MOVE "CF-EVENTS" TO WS-EVENT-PGM
           IF CF-SCENARIO = "ask-user"
               MOVE "CF-USER-INPUT" TO WS-USER-INPUT-PGM
               MOVE SPACES TO WS-SEND-MESSAGE
               STRING "Ask me to choose between 'Option A' and "
                   "'Option B' using the ask_user tool. Wait for my "
                   "response before continuing."
                   DELIMITED SIZE INTO WS-SEND-MESSAGE
               END-STRING
           ELSE
               MOVE "encrypt_string" TO WS-TOOL-NAME
               MOVE "Encrypts a string" TO WS-TOOL-DESCRIPTION
               MOVE SPACES TO WS-TOOL-SCHEMA
               STRING '{"type":"object","properties":{"input":'
                   '{"type":"string","description":"String to '
                   'encrypt"}},"required":["input"]}'
                   DELIMITED SIZE INTO WS-TOOL-SCHEMA
               END-STRING
               MOVE "CF-TOOL" TO WS-TOOL-HANDLER-PGM
               MOVE "Use encrypt_string to encrypt this string: Hello"
                   TO WS-SEND-MESSAGE
           END-IF

           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT
           IF WS-RETURN-CODE NOT = 0
               STRING "session.create failed: "
                   FUNCTION TRIM(WS-LAST-ERROR)
                   DELIMITED SIZE INTO CC-ERROR
               END-STRING
           ELSE
               COMPUTE WS-SEND-TIMEOUT-MS = CC-TIMEOUT-SECONDS * 1000
               PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT
               IF WS-RESULT-MSG-LEN > 0
                   MOVE WS-RESULT-MESSAGE(1:WS-RESULT-MSG-LEN)
                       TO CC-FINAL
               END-IF
               EVALUATE TRUE
                   WHEN CF-SESSION-ERROR NOT = SPACES
                       STRING "session.error: "
                           FUNCTION TRIM(CF-SESSION-ERROR)
                           DELIMITED SIZE INTO CC-ERROR
                       END-STRING
                   WHEN WS-RETURN-CODE = -2
                       MOVE "timed out waiting for session.idle"
                           TO CC-ERROR
                   WHEN RESULT-HAS-ERROR
                       MOVE WS-RESULT-ERROR-MSG TO CC-ERROR
                   WHEN OTHER
                       CONTINUE
               END-EVALUATE
               PERFORM DESTROY-SESSION THRU DESTROY-SESSION-EXIT
           END-IF
           CALL "COPILOT-CLIENT-STOP" USING WS-RETURN-CODE
           .

      *----------------------------------------------------------------*
      * PRINT-RESULT: The CONFORMANCE_RESULT line.                     *
      *----------------------------------------------------------------*
       PRINT-RESULT.
           MOVE SPACES TO CC-OUT
           MOVE 1 TO CC-PTR
           MOVE '{"scenario":' TO CC-TEXT
           PERFORM OUT-RAW
           MOVE CF-SCENARIO TO CC-TEXT
           PERFORM OUT-STRING

           MOVE ',"toolCalls":[' TO CC-TEXT
           PERFORM OUT-RAW
           PERFORM VARYING CC-I FROM 1 BY 1
                   UNTIL CC-I > CF-TOOL-COUNT OR CC-I > 8
               IF CC-I > 1
                   MOVE "," TO CC-TEXT
                   PERFORM OUT-RAW
               END-IF
               MOVE '{"name":' TO CC-TEXT
               PERFORM OUT-RAW
               MOVE CF-TOOL-NAME(CC-I) TO CC-TEXT
               PERFORM OUT-STRING
               MOVE ',"arguments":' TO CC-TEXT
               PERFORM OUT-RAW
               IF CF-TOOL-ARGS(CC-I) = SPACES
                   MOVE "{}" TO CC-TEXT
               ELSE
                   MOVE CF-TOOL-ARGS(CC-I) TO CC-TEXT
               END-IF
               PERFORM OUT-RAW
               MOVE "}" TO CC-TEXT
               PERFORM OUT-RAW
           END-PERFORM

           MOVE '],"permissionRequests":[' TO CC-TEXT
           PERFORM OUT-RAW
           PERFORM VARYING CC-I FROM 1 BY 1
                   UNTIL CC-I > CF-PERM-COUNT OR CC-I > 8
               IF CC-I > 1
                   MOVE "," TO CC-TEXT
                   PERFORM OUT-RAW
               END-IF
               MOVE '{"kind":' TO CC-TEXT
               PERFORM OUT-RAW
               MOVE CF-PERM-KIND(CC-I) TO CC-TEXT
               PERFORM OUT-STRING
               MOVE "}" TO CC-TEXT
               PERFORM OUT-RAW
           END-PERFORM

           MOVE '],"progressMessages":[' TO CC-TEXT
           PERFORM OUT-RAW
           PERFORM VARYING CC-I FROM 1 BY 1
                   UNTIL CC-I > CF-PROGRESS-COUNT OR CC-I > 8
               IF CC-I > 1
                   MOVE "," TO CC-TEXT
                   PERFORM OUT-RAW
               END-IF
               MOVE CF-PROGRESS-MSG(CC-I) TO CC-TEXT
               PERFORM OUT-STRING
           END-PERFORM

           MOVE '],"userInputRequests":[' TO CC-TEXT
           PERFORM OUT-RAW
           PERFORM VARYING CC-I FROM 1 BY 1
                   UNTIL CC-I > CF-INPUT-COUNT OR CC-I > 8
               IF CC-I > 1
                   MOVE "," TO CC-TEXT
                   PERFORM OUT-RAW
               END-IF
               MOVE '{"question":' TO CC-TEXT
               PERFORM OUT-RAW
               MOVE CF-INPUT-QUESTION(CC-I) TO CC-TEXT
               PERFORM OUT-STRING
               MOVE "}" TO CC-TEXT
               PERFORM OUT-RAW
           END-PERFORM

           MOVE '],"finalMessage":' TO CC-TEXT
           PERFORM OUT-RAW
           MOVE CC-FINAL TO CC-TEXT
           PERFORM OUT-STRING
           MOVE ',"error":' TO CC-TEXT
           PERFORM OUT-RAW
           IF CC-ERROR = SPACES
               MOVE "null" TO CC-TEXT
               PERFORM OUT-RAW
           ELSE
               MOVE CC-ERROR TO CC-TEXT
               PERFORM OUT-STRING
           END-IF
           MOVE "}" TO CC-TEXT
           PERFORM OUT-RAW
           DISPLAY "CONFORMANCE_RESULT " CC-OUT(1:CC-PTR - 1)
           .

      *    Appends CC-TEXT (trailing spaces dropped) as is.
       OUT-RAW.
           MOVE 0 TO CC-LEN
           IF CC-TEXT NOT = SPACES
               MOVE FUNCTION LENGTH(FUNCTION TRIM(CC-TEXT TRAILING))
                   TO CC-LEN
           END-IF
           IF CC-LEN > 0
               STRING CC-TEXT(1:CC-LEN) DELIMITED SIZE INTO CC-OUT
                   WITH POINTER CC-PTR
               END-STRING
           END-IF
           .

      *    Appends CC-TEXT (trailing spaces dropped) as a JSON string.
       OUT-STRING.
           MOVE 0 TO CC-LEN
           IF CC-TEXT NOT = SPACES
               MOVE FUNCTION LENGTH(FUNCTION TRIM(CC-TEXT TRAILING))
                   TO CC-LEN
           END-IF
           STRING '"' DELIMITED SIZE INTO CC-OUT WITH POINTER CC-PTR
           END-STRING
           PERFORM VARYING CC-J FROM 1 BY 1 UNTIL CC-J > CC-LEN
               MOVE CC-TEXT(CC-J:1) TO CC-CHAR
               EVALUATE TRUE
                   WHEN CC-CHAR = '"' OR CC-CHAR = "\"
                       STRING "\" CC-CHAR DELIMITED SIZE INTO CC-OUT
                           WITH POINTER CC-PTR
                       END-STRING
                   WHEN CC-CHAR = X"0A"
                       STRING "\n" DELIMITED SIZE INTO CC-OUT
                           WITH POINTER CC-PTR
                       END-STRING
                   WHEN CC-CHAR = X"0D"
                       STRING "\r" DELIMITED SIZE INTO CC-OUT
                           WITH POINTER CC-PTR
                       END-STRING
                   WHEN CC-CHAR = X"09"
                       STRING "\t" DELIMITED SIZE INTO CC-OUT
                           WITH POINTER CC-PTR
                       END-STRING
                   WHEN CC-CHAR < SPACE
                       COMPUTE CC-CODE = FUNCTION ORD(CC-CHAR) - 1
                       DIVIDE CC-CODE BY 16 GIVING CC-HI
                           REMAINDER CC-LO
                       STRING "\u00" CC-HEX(CC-HI + 1:1)
                           CC-HEX(CC-LO + 1:1)
                           DELIMITED SIZE INTO CC-OUT
                           WITH POINTER CC-PTR
                       END-STRING
                   WHEN OTHER
                       STRING CC-CHAR DELIMITED SIZE INTO CC-OUT
                           WITH POINTER CC-PTR
                       END-STRING
               END-EVALUATE
           END-PERFORM
           STRING '"' DELIMITED SIZE INTO CC-OUT WITH POINTER CC-PTR
           END-STRING
           .

      *----------------------------------------------------------------*
      * The session engine paragraphs.                                 *
      *----------------------------------------------------------------*
       COPY "COPILOT-SESSION-PROC.cpy".
