      *================================================================*
      * BASIC-EXAMPLE.cob                                              *
      * Demonstrates basic usage of the Copilot SDK for COBOL.         *
      * Creates a client, opens a session, sends messages, and        *
      * prints the responses. Build it with the SDK:                   *
      *   cobc -x -I src -o basic-example examples/BASIC-EXAMPLE.cob   *
      *        src/COPILOT-CLIENT.cob src/copilot_pipe.c               *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BASIC-EXAMPLE.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       REPOSITORY.
           FUNCTION ALL INTRINSIC.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "COPILOT-TYPES.cpy".
       COPY "COPILOT-VERSION.cpy".
      *    Session engine (options, state and work fields)
       COPY "COPILOT-SESSION-WS.cpy".

       01  WS-USER-INPUT            PIC X(256)  VALUE SPACES.
       01  WS-CONTINUE              PIC 9       VALUE 1.
           88 KEEP-GOING                        VALUE 1.
           88 USER-QUIT                         VALUE 0.

       PROCEDURE DIVISION.
       MAIN-PROGRAM.
           DISPLAY "=== GitHub Copilot SDK for COBOL ==="
           DISPLAY "SDK Version: " WS-SDK-VERSION
           DISPLAY " "

           PERFORM INITIALIZE-COPILOT

           IF WS-RETURN-CODE NOT = 0
               DISPLAY "ERROR: Failed to initialize client"
               DISPLAY "       " FUNCTION TRIM(WS-LAST-ERROR)
               STOP RUN
           END-IF

           PERFORM CREATE-COPILOT-SESSION

           IF WS-RETURN-CODE NOT = 0
               DISPLAY "ERROR: Failed to create session"
               DISPLAY "       " FUNCTION TRIM(WS-LAST-ERROR)
               PERFORM SHUTDOWN-CLIENT
               STOP RUN
           END-IF

           DISPLAY "Session created: " TRIM(WS-SESSION-ID)
           DISPLAY " "

           PERFORM CONVERSATION-LOOP
               UNTIL USER-QUIT

           PERFORM CLEANUP
           DISPLAY " "
           DISPLAY "=== Goodbye! ==="
           STOP RUN
           .

      *----------------------------------------------------------------*
      * INITIALIZE-COPILOT: Start the CLI (COPILOT_CLI_PATH or         *
      * "copilot" on the PATH) and run the protocol 4 handshake.       *
      *----------------------------------------------------------------*
       INITIALIZE-COPILOT.
           MOVE SPACES TO WS-CLI-PATH
           MOVE SPACES TO WS-CLI-URL
           MOVE 1      TO WS-AUTO-START

           CALL "COPILOT-CLIENT-INIT"
               USING WS-CLIENT-OPTIONS WS-RETURN-CODE
      *    The client state carries the error text (WS-LAST-ERROR).
           CALL "COPILOT-CLIENT-STATUS" USING WS-CLIENT-STATE
           .

      *----------------------------------------------------------------*
      * CREATE-COPILOT-SESSION: Open a session with agent info.        *
      *----------------------------------------------------------------*
       CREATE-COPILOT-SESSION.
           MOVE "cobol-example"  TO WS-SESS-AGENT-NAME
           MOVE "1.0.0"          TO WS-SESS-AGENT-VER
           MOVE "You are a helpful assistant for COBOL developers."
               TO WS-SESS-SYS-PROMPT
           MOVE 0 TO WS-SESS-STREAMING

           PERFORM CREATE-SESSION THRU CREATE-SESSION-EXIT
           .

      *----------------------------------------------------------------*
      * CONVERSATION-LOOP: Interactive prompt loop.                    *
      *----------------------------------------------------------------*
       CONVERSATION-LOOP.
           DISPLAY " "
           DISPLAY "You> " WITH NO ADVANCING
           MOVE SPACES TO WS-USER-INPUT
           ACCEPT WS-USER-INPUT

           IF WS-USER-INPUT = "quit" OR "exit" OR "q" OR SPACES
               SET USER-QUIT TO TRUE
               EXIT PARAGRAPH
           END-IF

           MOVE WS-USER-INPUT TO WS-SEND-MESSAGE
           MOVE FUNCTION LENGTH(
               FUNCTION TRIM(WS-USER-INPUT TRAILING))
               TO WS-SEND-MSG-LEN
      *    Wait at most two minutes for the turn to end (session.idle)
           MOVE 120000 TO WS-SEND-TIMEOUT-MS

           PERFORM SEND-MESSAGE THRU SEND-MESSAGE-EXIT

           EVALUATE TRUE
               WHEN RESULT-HAS-ERROR
                   DISPLAY "ERROR: "
                       FUNCTION TRIM(WS-RESULT-ERROR-MSG)
               WHEN RESULT-IS-OK
                   DISPLAY " "
                   DISPLAY "Copilot> "
                       FUNCTION TRIM(WS-RESULT-MESSAGE)
               WHEN OTHER
                   DISPLAY "WARNING: Unexpected result state"
           END-EVALUATE
           .

      *----------------------------------------------------------------*
      * CLEANUP: Detach from the session and stop the client.          *
      *----------------------------------------------------------------*
       CLEANUP.
           PERFORM DESTROY-SESSION THRU DESTROY-SESSION-EXIT
           PERFORM SHUTDOWN-CLIENT
           .

      *----------------------------------------------------------------*
      * SHUTDOWN-CLIENT: Stop the Copilot CLI process.                 *
      *----------------------------------------------------------------*
       SHUTDOWN-CLIENT.
           CALL "COPILOT-CLIENT-STOP" USING WS-RETURN-CODE
           .

      *----------------------------------------------------------------*
      * The session engine paragraphs (CREATE-SESSION, SEND-MESSAGE,  *
      * DESTROY-SESSION, ...).                                         *
      *----------------------------------------------------------------*
       COPY "COPILOT-SESSION-PROC.cpy".
