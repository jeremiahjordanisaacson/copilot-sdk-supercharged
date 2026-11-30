      *================================================================*
      * TEST-SHARED.cpy                                                *
      * Record shared (EXTERNAL) by TEST-CLIENT and the callback       *
      * programs in TEST-HANDLERS.cob: controls what a callback does   *
      * and records what it received.                                  *
      *================================================================*
       01  TEST-SHARED IS EXTERNAL.
      *    Tool program: TS-TOOL-MODE "ok", "fail" or "progress"
           05 TS-TOOL-MODE           PIC X(8).
           05 TS-TOOL-CALLS          PIC 9(4).
           05 TS-TOOL-NAME           PIC X(64).
           05 TS-TOOL-ARGS           PIC X(256).
           05 TS-TOOL-CALL-ID        PIC X(64).
           05 TS-TOOL-SESSION-ID     PIC X(64).
           05 TS-TOOL-REQUEST-ID     PIC X(64).
           05 TS-SAVED-INVOCATION    PIC X(3337).
      *    Permission program: the decision to return
           05 TS-PERM-DECISION       PIC X(64).
           05 TS-PERM-FEEDBACK       PIC X(64).
           05 TS-PERM-CALLS          PIC 9(4).
           05 TS-PERM-KIND           PIC X(32).
           05 TS-PERM-TOOL-NAME      PIC X(128).
           05 TS-PERM-REQUEST-ID     PIC X(64).
      *    Elicitation program
           05 TS-ELICIT-ACTION       PIC X(8).
           05 TS-ELICIT-CALLS        PIC 9(4).
           05 TS-ELICIT-MESSAGE      PIC X(256).
           05 TS-ELICIT-MODE         PIC X(16).
      *    Command program: TS-CMD-FAIL "Y" fails the command
           05 TS-CMD-FAIL            PIC X.
           05 TS-CMD-CALLS           PIC 9(4).
           05 TS-CMD-ARGS            PIC X(256).
      *    Host policy program
           05 TS-HP-DECISION         PIC X(8).
           05 TS-HP-CALLS            PIC 9(4).
           05 TS-HP-REVISION         PIC 9(16).
      *    Event observer
           05 TS-EVENT-COUNT         PIC 9(4).
           05 TS-LAST-EVENT-TYPE     PIC X(64).
           05 TS-LAST-OCCURRED-AT    PIC X(32).
           05 TS-LAST-TIMESTAMP      PIC X(32).
           05 TS-LAST-AGENT-ID       PIC X(64).
           05 TS-PROGRESS-SEEN       PIC X(256).
