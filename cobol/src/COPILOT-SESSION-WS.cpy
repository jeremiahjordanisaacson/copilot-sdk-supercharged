      *================================================================*
      * COPILOT-SESSION-WS.cpy                                         *
      * Working storage of the session engine. COPY it into the        *
      * WORKING-STORAGE SECTION of your program after                  *
      * COPILOT-TYPES.cpy and COPILOT-VERSION.cpy, and COPY            *
      * COPILOT-SESSION-PROC.cpy at the end of its PROCEDURE DIVISION; *
      * then PERFORM CREATE-SESSION, SEND-MESSAGE, DESTROY-SESSION and *
      * the other session paragraphs. Includes                         *
      * COPILOT-SESSION-OPTS.cpy (the session options).                *
      *================================================================*

       01  WS-PARAMS-BUFFER         PIC X(4096) VALUE SPACES.
       01  WS-PARAMS-PTR            PIC 9(5)    VALUE 1.
       01  WS-RESULT-JSON           PIC X(4096) VALUE SPACES.
       01  WS-MSG-KEY               PIC X(64)   VALUE SPACES.
       01  WS-MSG-VALUE             PIC X(4096) VALUE SPACES.
       01  WS-EVENT-METHOD          PIC X(64)   VALUE SPACES.
       01  WS-WAIT-COMPLETE         PIC 9       VALUE 0.
           88 WAIT-IS-DONE                      VALUE 1.
           88 WAIT-IN-PROGRESS                  VALUE 0.

      *----------------------------------------------------------------*
      * Session options (WS-UPSTREAM-CONFIG, WS-V4-SESSION-OPTIONS)    *
      * and the protocol 4 payload builder work fields.                *
      *----------------------------------------------------------------*
       COPY "COPILOT-SESSION-OPTS.cpy".

      *----------------------------------------------------------------*
      * Upstream-sync host callbacks.  The host enables a callback by
      * setting the flag; the runtime is then notified.  Conventions
      * mirror @github/copilot-sdk:
      *   bearer_token_provider / get_bearer_token,
      *   request_handler / CopilotRequestHandler,
      *   on_post_tool_use / post_tool_use,
      *   on_pre_mcp_tool_call / pre_mcp_tool_call.
      *----------------------------------------------------------------*
       01  WS-UPSTREAM-HANDLERS.
           05 WS-BEARER-PROVIDER    PIC 9       VALUE 0.
               88 BEARER-PROVIDER-ON            VALUE 1.
               88 BEARER-PROVIDER-OFF           VALUE 0.
           05 WS-REQUEST-HANDLER    PIC 9       VALUE 0.
               88 REQUEST-HANDLER-ON            VALUE 1.
               88 REQUEST-HANDLER-OFF           VALUE 0.
           05 WS-POST-TOOL-USE      PIC 9       VALUE 0.
               88 POST-TOOL-USE-ON              VALUE 1.
               88 POST-TOOL-USE-OFF             VALUE 0.
           05 WS-PRE-MCP-TOOL-CALL  PIC 9       VALUE 0.
               88 PRE-MCP-TOOL-CALL-ON          VALUE 1.
               88 PRE-MCP-TOOL-CALL-OFF         VALUE 0.

      *----------------------------------------------------------------*
      * Per-message send options (upstream-sync): agentMode,
      * displayPrompt, requestHeaders. SDK protocol 4 adds the message
      * source (MessageSource: "user", "system" or "agent-<id>"), an
      * opaque clientTurnId and a JSON schema (responseSchema) that is
      * sent as a json_schema responseFormat for structured output.
      *----------------------------------------------------------------*
       01  WS-SEND-OPTIONS-EXT.
           05 WS-SEND-AGENT-MODE    PIC X(32)   VALUE SPACES.
           05 WS-SEND-DISPLAY-PROMPT PIC X(4096) VALUE SPACES.
           05 WS-SEND-REQ-HEADERS   PIC X(1024) VALUE SPACES.
           05 WS-SEND-SOURCE        PIC X(64)   VALUE SPACES.
               88 SEND-SOURCE-USER              VALUE "user".
               88 SEND-SOURCE-SYSTEM            VALUE "system".
           05 WS-SEND-CLIENT-TURN-ID PIC X(64)  VALUE SPACES.
           05 WS-SEND-RESPONSE-SCHEMA PIC X(2048) VALUE SPACES.

      *----------------------------------------------------------------*
      * SDK protocol 4 message handling: session.event notifications,  *
      * server-to-client requests and their replies.                   *
      *----------------------------------------------------------------*
       01  WS-EVENT-TYPE            PIC X(64)   VALUE SPACES.
       01  WS-RPC-IS-REQUEST        PIC 9       VALUE 0.
       01  WS-RPC-ID-TEXT           PIC X(64)   VALUE SPACES.
       01  WS-RPC-ID-ED             PIC Z(9)9.
       01  WS-REPLY-IS-ERROR        PIC 9       VALUE 0.
       01  WS-REPLY-ERROR-CODE      PIC S9(6)   VALUE -32601.
       01  WS-REPLY-CODE-ED         PIC -(6)9.
       01  WS-REPLY-ERROR-MSG       PIC X(128)  VALUE SPACES.
       01  WS-OUTBOUND-MSG          PIC X(8192) VALUE SPACES.
       01  WS-INBOUND-MSG           PIC X(8192) VALUE SPACES.
       01  WS-AWAIT-ID-ED           PIC Z(9)9.
       01  WS-OUTBOUND-PTR          PIC 9(5)    VALUE 1.
       01  WS-WRITE-RC              PIC S9(4)   VALUE 0.
       01  WS-NET-PGM-NAME          PIC X(30)   VALUE SPACES.
       01  WS-TOOL-REQUEST-ID       PIC X(64)   VALUE SPACES.

      *----------------------------------------------------------------*
      * JSON reader work fields (JSON-FIND-KEY and friends)            *
      *----------------------------------------------------------------*
       01  WS-JS-DOC                PIC X(8192) VALUE SPACES.
       01  WS-JS-KEY                PIC X(48)   VALUE SPACES.
       01  WS-JS-KEY-LEN            PIC 9(3)    VALUE 0.
       01  WS-JS-DEPTH              PIC 9(3)    VALUE 1.
       01  WS-JS-LEVEL              PIC S9(4)   VALUE 0.
       01  WS-JS-POS                PIC 9(5)    VALUE 0.
       01  WS-JS-END                PIC 9(5)    VALUE 0.
       01  WS-JS-I                  PIC 9(5)    VALUE 0.
       01  WS-JS-J                  PIC 9(5)    VALUE 0.
       01  WS-JS-CH                 PIC X       VALUE SPACE.
       01  WS-JS-IN-STR             PIC 9       VALUE 0.
       01  WS-JS-VALUE              PIC X(4096) VALUE SPACES.
       01  WS-JS-VALUE-LEN          PIC 9(5)    VALUE 0.

      *----------------------------------------------------------------*
      * Tool defer-loading policy: ToolDefer / toolDefer
      *----------------------------------------------------------------*
       01  WS-TOOL-DEFER            PIC X(8)    VALUE SPACES.
           88 TOOL-DEFER-AUTO                   VALUE "auto".
           88 TOOL-DEFER-NEVER                  VALUE "never".

      *----------------------------------------------------------------*
      * System-message section identifiers
      *----------------------------------------------------------------*
       01  WS-SECTION-IDS.
           05 WS-SECTION-PREAMBLE   PIC X(16)   VALUE "preamble".
           05 WS-SECTION-IDENTITY   PIC X(16)   VALUE "identity".
           05 WS-SECTION-PRESERVE   PIC X(16)   VALUE "preserve".

      *----------------------------------------------------------------*
      * GitHub-anchored attachment variants
      *----------------------------------------------------------------*
       01  WS-GITHUB-ATTACH.
           05 WS-GH-COMMIT       PIC X(16) VALUE "GitHubCommit".
           05 WS-GH-RELEASE      PIC X(16) VALUE "GitHubRelease".
           05 WS-GH-REPOSITORY   PIC X(16) VALUE "GitHubRepository".
           05 WS-GH-URL          PIC X(16) VALUE "GitHubUrl".

      *----------------------------------------------------------------*
      * v3.2.0 event dispatch work fields                              *
      *----------------------------------------------------------------*
       01  WS-EVENT-WORK.
      *    Recently answered external tool requests: a repeated
      *    external_tool.requested event is not run twice.
           05 WS-TOOL-SEEN-NEXT      PIC 9(2)   VALUE 1.
           05 WS-TOOL-SEEN-IDX       PIC 9(2)   VALUE 0.
           05 WS-TOOL-SEEN-ID        PIC X(64)  OCCURS 16 TIMES.
           05 WS-TOOL-IS-DUPLICATE   PIC 9      VALUE 0.
           05 WS-EVT-REQUEST-ID      PIC X(64)  VALUE SPACES.
           05 WS-EVT-COMMAND-NAME    PIC X(64)  VALUE SPACES.
           05 WS-PERMISSION-KIND     PIC X(64)  VALUE SPACES.
      *    The host policy pre-check program answers hostPolicy.preCheck
      *    from the start of CREATE-SESSION / RESUME-SESSION until the
      *    session is destroyed or fails to start.
           05 WS-HOST-POLICY-ROUTE   PIC 9      VALUE 0.
               88 HOST-POLICY-ROUTED            VALUE 1.
               88 HOST-POLICY-UNROUTED          VALUE 0.
           05 WS-SETUP-RC            PIC S9(4)  VALUE 0.
           05 WS-SETUP-ERROR         PIC X(256) VALUE SPACES.

      *----------------------------------------------------------------*
      * SEND-MESSAGE deadline (WS-SEND-TIMEOUT-MS): UTC centiseconds   *
      * from FUNCTION CURRENT-DATE.                                    *
      *----------------------------------------------------------------*
       01  WS-CLOCK.
           05 WS-CLOCK-NOW           PIC X(21)  VALUE SPACES.
           05 WS-CLOCK-CS            PIC 9(15)  VALUE 0.
           05 WS-CLOCK-OFFSET-CS     PIC 9(9)   VALUE 0.
           05 WS-WAIT-DEADLINE-CS    PIC 9(15)  VALUE 0.
           05 WS-WAIT-LEFT-MS        PIC 9(10)  VALUE 0.
           05 WS-WAIT-TIMEOUT-ED     PIC Z(9)9.
