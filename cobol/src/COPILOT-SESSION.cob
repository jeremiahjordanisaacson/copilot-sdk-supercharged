      *================================================================*
      * COPILOT-SESSION.cob                                            *
      * Session management for the Copilot SDK. The session engine     *
      * (session creation, message sending, event handling and session *
      * destruction) lives in two copybooks that your program COPYs:   *
      * COPILOT-SESSION-WS.cpy (WORKING-STORAGE) and                   *
      * COPILOT-SESSION-PROC.cpy (end of the PROCEDURE DIVISION); then *
      * it PERFORMs CREATE-SESSION, SEND-MESSAGE, DESTROY-SESSION and  *
      * the other paragraphs. This program compiles the engine on its *
      * own (a syntax check of the copybooks); CALLing it only         *
      * reports how to use the engine.                                 *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. COPILOT-SESSION.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       REPOSITORY.
           FUNCTION ALL INTRINSIC.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "COPILOT-TYPES.cpy".
       COPY "COPILOT-VERSION.cpy".
       COPY "COPILOT-SESSION-WS.cpy".

       PROCEDURE DIVISION.

      *----------------------------------------------------------------*
      * COPILOT-SESSION-MAIN: The engine runs inside your program; see *
      * the header above.                                              *
      *----------------------------------------------------------------*
       COPILOT-SESSION-MAIN.
           DISPLAY "COPILOT-SESSION: COPY COPILOT-SESSION-WS.cpy and "
               "COPILOT-SESSION-PROC.cpy into your program and "
               "PERFORM the session paragraphs" UPON SYSERR
           GOBACK
           .

       COPY "COPILOT-SESSION-PROC.cpy".
