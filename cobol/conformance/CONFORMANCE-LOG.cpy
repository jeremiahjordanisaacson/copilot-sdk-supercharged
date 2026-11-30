      *================================================================*
      * CONFORMANCE-LOG.cpy                                            *
      * What the conformance client's callback programs saw, shared    *
      * (EXTERNAL) by CONFORMANCE-CLIENT and CONFORMANCE-HANDLERS.     *
      *================================================================*
       01  CF-LOG IS EXTERNAL.
           05 CF-SCENARIO            PIC X(32).
           05 CF-TOOL-COUNT          PIC 9(2).
           05 CF-TOOL-ENTRY          OCCURS 8 TIMES.
               10 CF-TOOL-NAME       PIC X(64).
               10 CF-TOOL-ARGS       PIC X(1024).
           05 CF-PERM-COUNT          PIC 9(2).
           05 CF-PERM-KIND           PIC X(32) OCCURS 8 TIMES.
           05 CF-PROGRESS-COUNT      PIC 9(2).
           05 CF-PROGRESS-MSG        PIC X(256) OCCURS 8 TIMES.
           05 CF-INPUT-COUNT         PIC 9(2).
           05 CF-INPUT-QUESTION      PIC X(512) OCCURS 8 TIMES.
           05 CF-SESSION-ERROR       PIC X(512).
