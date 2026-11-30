      *================================================================*
      * COPILOT-CLIENT.cob                                             *
      * Main client for the GitHub Copilot SDK.                        *
      * Starts the Copilot CLI over stdio pipes (through the C helper  *
      * copilot_pipe.c), frames JSON-RPC messages, runs the protocol 4 *
      * handshake and sends the client-scoped requests. The session    *
      * engine (COPILOT-SESSION-PROC.cpy) talks to the CLI through the *
      * COPILOT-CLIENT-WRITE and COPILOT-CLIENT-READ entries.          *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. COPILOT-CLIENT.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       REPOSITORY.
           FUNCTION ALL INTRINSIC.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       COPY "COPILOT-TYPES.cpy".
       COPY "COPILOT-VERSION.cpy".

       01  WS-READ-BUFFER           PIC X(8192) VALUE SPACES.
       01  WS-WRITE-BUFFER          PIC X(8192) VALUE SPACES.
       01  WS-WRITE-LEN             PIC 9(5)    VALUE 0.
       01  WS-IO-RETURN-CODE        PIC S9(4)   VALUE 0.
       01  WS-JSON-WORK-LEN         PIC 9(5)    VALUE 0.
       01  WS-FG-SESSION-ID         PIC X(256)  VALUE SPACES.

      *    SDK protocol 4 handshake and RPC helpers
       01  WS-SERVER-PROTOCOL       PIC 9(4)    VALUE 0.
       01  WS-SERVER-PROTO-ED       PIC Z(3)9.
       01  WS-SUPPORTED-PROTO-ED    PIC Z9.
       01  WS-PROTO-FOUND           PIC 9       VALUE 0.
       01  WS-DIGIT                 PIC 9       VALUE 0.
       01  WS-SCAN-COUNT            PIC 9(5)    VALUE 0.
       01  WS-SCAN-POS              PIC 9(5)    VALUE 0.
       01  WS-FIELD-COUNT           PIC 9(2)    VALUE 0.
       01  WS-ERROR-TEXT            PIC X(200)  VALUE SPACES.

      *    Server-scoped request builder (mcp.secrets.*,
      *    permissions.extensionApprovals.*, commands.list)
       01  WS-JSON-KEY              PIC X(32)   VALUE SPACES.
       01  WS-JSON-TEXT             PIC X(2048) VALUE SPACES.
       01  WS-JSON-TEXT-LEN         PIC 9(5)    VALUE 0.
       01  WS-JSON-IDX              PIC 9(5)    VALUE 0.
       01  WS-JSON-CHAR             PIC X       VALUE SPACE.
       01  WS-JSON-FLAG             PIC X       VALUE SPACE.

      *    Request framing: WS-REQ-METHOD with WS-CALL-PARAMS under the
      *    next request id (WS-REQUEST-ID, shared with the session
      *    engine through COPILOT-CLIENT-NEXT-ID).
       01  WS-CALL-PARAMS           PIC X(8192) VALUE SPACES.
       01  WS-CALL-PARAMS-LEN       PIC 9(5)    VALUE 0.
       01  WS-REQUEST-ID-ED         PIC Z(9)9.
       01  WS-AWAIT-ID              PIC X(32)   VALUE SPACES.
       01  WS-AWAIT-DONE            PIC 9       VALUE 0.
       01  WS-MSG-ID                PIC X(32)   VALUE SPACES.
       01  WS-MSG-HAS-METHOD        PIC 9       VALUE 0.

      *    Pipe transport (copilot_pipe.c): one CLI child process,
      *    Content-Length framed messages over its stdin and stdout.
      *    Lengths and timeouts are C ints.
       01  WS-PIPE-RC               BINARY-LONG        VALUE 0.
       01  WS-PIPE-LEN              BINARY-LONG        VALUE 0.
       01  WS-PIPE-CAP              BINARY-LONG        VALUE 8192.
       01  WS-PIPE-TIMEOUT          BINARY-LONG        VALUE -1.
       01  WS-PIPE-PATH-LEN         BINARY-LONG        VALUE 256.
       01  WS-PIPE-CWD              PIC X       VALUE SPACE.
       01  WS-PIPE-LOG-LEVEL        PIC X       VALUE SPACE.
       01  WS-PIPE-ONE              BINARY-LONG        VALUE 1.
       01  WS-PIPE-ERROR            PIC X(200)  VALUE SPACES.
       01  WS-PIPE-ERROR-CAP        BINARY-LONG        VALUE 200.

      *    Messages read while this program waited for one of its own
      *    responses (notifications, server requests and other
      *    responses). COPILOT-CLIENT-READ returns them first, in order.
       01  WS-PENDING-QUEUE.
           05 WS-PQ-COUNT           PIC 9(3)    VALUE 0.
           05 WS-PQ-HEAD            PIC 9(3)    VALUE 1.
           05 WS-PQ-ENTRY           PIC X(8192) OCCURS 128 TIMES.
       01  WS-PQ-SLOT               PIC 9(3)    VALUE 0.

      *    Tool progress route of the tool program that runs now
      *    (COPILOT-CLIENT-BEGIN-PROGRESS / COPILOT-CLIENT-END-PROGRESS)
       01  WS-PROGRESS-SERIAL       PIC 9(9)    VALUE 0.
       01  WS-PROGRESS-ACTIVE       PIC 9(9)    VALUE 0.
       01  WS-PROGRESS-SESSION-ID   PIC X(64)   VALUE SPACES.
       01  WS-PROGRESS-REQUEST-ID   PIC X(64)   VALUE SPACES.

      *    Depth-aware JSON key lookup (CJ-FIND-KEY, CJ-STRING-VALUE)
       01  WS-CJ-DOC                PIC X(8192) VALUE SPACES.
       01  WS-CJ-KEY                PIC X(32)   VALUE SPACES.
       01  WS-CJ-KEY-LEN            PIC 9(3)    VALUE 0.
       01  WS-CJ-DEPTH              PIC 9(3)    VALUE 1.
       01  WS-CJ-LEVEL              PIC S9(4)   VALUE 0.
       01  WS-CJ-POS                PIC 9(5)    VALUE 0.
       01  WS-CJ-END                PIC 9(5)    VALUE 0.
       01  WS-CJ-I                  PIC 9(5)    VALUE 0.
       01  WS-CJ-J                  PIC 9(5)    VALUE 0.
       01  WS-CJ-IN-STR             PIC 9       VALUE 0.
       01  WS-CJ-CH                 PIC X       VALUE SPACE.
       01  WS-CJ-VALUE              PIC X(8192) VALUE SPACES.
       01  WS-CJ-VALUE-LEN          PIC 9(5)    VALUE 0.

       LINKAGE SECTION.
       01  LS-REQUEST               PIC X(8192).
       01  LS-RESPONSE              PIC X(8192).
       01  LS-RETURN-CODE           PIC S9(4).
      *    Caller records and items of the entries, each as long as its
      *    COPILOT-TYPES.cpy record (WS-MCP-SECRETS-REQ,
      *    WS-EXT-APPROVALS-REQ, WS-CLIENT-OPTIONS, WS-CLIENT-STATE,
      *    WS-TOOL-INVOCATION, WS-COMMAND-CATALOG-REQ,
      *    WS-CONSOLIDATION-PROMPT) or item (WS-SESSION-ID,
      *    WS-REQUEST-ID).
       01  LS-MCP-SECRETS-REQ       PIC X(3073).
       01  LS-EXT-APPROVALS-REQ     PIC X(898).
       01  LS-CLIENT-OPTIONS        PIC X(1281).
       01  LS-CLIENT-STATE          PIC X(297).
       01  LS-SESSION-ID            PIC X(64).
       01  LS-REQUEST-ID            PIC 9(10).
       01  LS-TIMEOUT-MS            PIC 9(10).
       01  LS-TOOL-INVOCATION       PIC X(3337).
       01  LS-COMMAND-CATALOG-REQ   PIC X(2).
       01  LS-CONSOLIDATION-PROMPT  PIC X(8192).

       PROCEDURE DIVISION USING LS-REQUEST LS-RESPONSE LS-RETURN-CODE.

      *================================================================*
      * PUBLIC ENTRY POINTS                                            *
      *================================================================*

      *----------------------------------------------------------------*
      * COPILOT-CLIENT: Send a raw JSON-RPC message and return its     *
      * response; a message without an id (a notification) returns    *
      * the next message instead.                                      *
      * Input:  LS-REQUEST                                             *
      * Output: LS-RESPONSE, LS-RETURN-CODE                            *
      *----------------------------------------------------------------*
       MAIN-ENTRY.
           IF NUMBER-OF-CALL-PARAMETERS < 3
               DISPLAY "COPILOT-CLIENT: Use CALL interface" UPON SYSERR
               GOBACK
           END-IF
           MOVE LS-REQUEST TO WS-WRITE-BUFFER
           PERFORM SEND-AND-RECEIVE
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-IO-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * INITIALIZE-CLIENT: Set up the client with given options; with  *
      * WS-AUTO-START 1 the CLI is started (COPILOT-CLIENT-START).     *
      * Input:  WS-CLIENT-OPTIONS (WS-CLI-PATH is resolved in place)   *
      * Output: WS-RETURN-CODE (details: COPILOT-CLIENT-STATUS)        *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-CLIENT-INIT" USING LS-CLIENT-OPTIONS
           LS-RETURN-CODE.
           MOVE LS-CLIENT-OPTIONS TO WS-CLIENT-OPTIONS
           PERFORM INIT-CLIENT
           MOVE WS-CLIENT-OPTIONS TO LS-CLIENT-OPTIONS
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * START-CLIENT: Launch the CLI process and run the handshake.    *
      * Output: WS-RETURN-CODE                                        *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-CLIENT-START" USING LS-RETURN-CODE.
           PERFORM START-CLI-PROCESS
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * STOP-CLIENT: Close the CLI's input, wait for it to exit (then  *
      * terminate it) and close the pipes.                             *
      * Output: WS-RETURN-CODE                                        *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-CLIENT-STOP" USING LS-RETURN-CODE.
           PERFORM STOP-CLI-PROCESS
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * PING: Send a health-check ping to the CLI.                     *
      * Output: WS-RETURN-CODE (0 = healthy)                          *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-CLIENT-PING" USING LS-RETURN-CODE.
           PERFORM PING-CLI
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * STATUS: Copy the client state (CLIENT-IS-ACTIVE, the last      *
      * request id and WS-LAST-ERROR) into the caller's                *
      * WS-CLIENT-STATE. The session engine calls it before creating   *
      * or resuming a session.                                         *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-CLIENT-STATUS" USING LS-CLIENT-STATE.
           MOVE WS-CLIENT-STATE TO LS-CLIENT-STATE
           GOBACK
           .

      *----------------------------------------------------------------*
      * GET-FG-SESSION: Get the foreground session ID                  *
      * (session.getForeground; spaces when there is none).            *
      * Output: WS-SESSION-ID, WS-RETURN-CODE                          *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-GET-FG-SESSION" USING LS-SESSION-ID
           LS-RETURN-CODE.
           PERFORM GET-FOREGROUND-SESSION
           MOVE WS-FG-SESSION-ID TO LS-SESSION-ID
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * SET-FG-SESSION: Set the foreground session ID.                 *
      * Input:  WS-SESSION-ID                                          *
      * Output: WS-RETURN-CODE                                        *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-SET-FG-SESSION" USING LS-SESSION-ID
           LS-RETURN-CODE.
           MOVE LS-SESSION-ID TO WS-FG-SESSION-ID
           PERFORM SET-FOREGROUND-SESSION
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * WRITE: Write one JSON-RPC message (request, notification or    *
      * reply to a server request) without reading.                    *
      * Input:  LS-REQUEST                                             *
      * Output: LS-RETURN-CODE (0, or -1 when the CLI is gone)         *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-CLIENT-WRITE" USING LS-REQUEST LS-RETURN-CODE.
           MOVE LS-REQUEST TO WS-WRITE-BUFFER
           PERFORM WRITE-ONLY-MESSAGE
           MOVE WS-IO-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * READ: Read the next JSON-RPC message (response, notification   *
      * or server-to-client request), waiting without a limit.         *
      * Output: LS-RESPONSE, LS-RETURN-CODE (0, or -1 when the CLI     *
      *         closed its output)                                     *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-CLIENT-READ" USING LS-RESPONSE LS-RETURN-CODE.
           MOVE -1 TO WS-PIPE-TIMEOUT
           PERFORM READ-ONLY-MESSAGE
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-IO-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * READ-WAIT: Read the next JSON-RPC message, waiting at most     *
      * LS-TIMEOUT-MS milliseconds.                                    *
      * Output: LS-RESPONSE, LS-RETURN-CODE (0, -2 on timeout, or -1   *
      *         when the CLI closed its output)                        *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-CLIENT-READ-WAIT" USING LS-RESPONSE LS-TIMEOUT-MS
           LS-RETURN-CODE.
           IF LS-TIMEOUT-MS > 999999999
               MOVE 999999999 TO WS-PIPE-TIMEOUT
           ELSE
               MOVE LS-TIMEOUT-MS TO WS-PIPE-TIMEOUT
           END-IF
           PERFORM READ-ONLY-MESSAGE
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-IO-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * NEXT-ID: The next JSON-RPC request id. Every request on the    *
      * connection takes its id from here so ids never repeat.         *
      * Output: WS-REQUEST-ID                                          *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-CLIENT-NEXT-ID" USING LS-REQUEST-ID.
           ADD 1 TO WS-REQUEST-ID
           MOVE WS-REQUEST-ID TO LS-REQUEST-ID
           GOBACK
           .

      *----------------------------------------------------------------*
      * BEGIN-PROGRESS / END-PROGRESS: The session engine opens the    *
      * progress route of a tool call (sessionId and requestId of      *
      * WS-TOOL-INVOCATION; a new WS-INVOKE-PROGRESS-TOKEN) before it  *
      * CALLs the tool program and closes it when the program returns. *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-CLIENT-BEGIN-PROGRESS" USING LS-TOOL-INVOCATION.
           MOVE LS-TOOL-INVOCATION TO WS-TOOL-INVOCATION
           ADD 1 TO WS-PROGRESS-SERIAL
           IF WS-PROGRESS-SERIAL = 0
               MOVE 1 TO WS-PROGRESS-SERIAL
           END-IF
           MOVE WS-PROGRESS-SERIAL TO WS-PROGRESS-ACTIVE
           MOVE WS-PROGRESS-SERIAL TO WS-INVOKE-PROGRESS-TOKEN
           MOVE WS-INVOKE-SESSION-ID TO WS-PROGRESS-SESSION-ID
           MOVE WS-INVOKE-REQUEST-ID TO WS-PROGRESS-REQUEST-ID
           MOVE WS-TOOL-INVOCATION TO LS-TOOL-INVOCATION
           GOBACK
           .

       ENTRY "COPILOT-CLIENT-END-PROGRESS".
           MOVE 0 TO WS-PROGRESS-ACTIVE
           MOVE SPACES TO WS-PROGRESS-SESSION-ID
           MOVE SPACES TO WS-PROGRESS-REQUEST-ID
           GOBACK
           .

      *----------------------------------------------------------------*
      * REPORT-PROGRESS (experimental): A tool program reports         *
      * progress with WS-INVOKE-PROGRESS of the WS-TOOL-INVOCATION it  *
      * received: session.tools.reportProgress {sessionId, requestId,  *
      * message}; the runtime emits a tool.execution_progress event.   *
      * Best-effort: nothing is returned, failures (including runtimes *
      * without the method) are ignored, and calls after the program   *
      * returned or after the client stopped do nothing.               *
      * Input:  WS-TOOL-INVOCATION                                     *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-REPORT-PROGRESS" USING LS-TOOL-INVOCATION.
           MOVE LS-TOOL-INVOCATION TO WS-TOOL-INVOCATION
           PERFORM REPORT-TOOL-PROGRESS
           GOBACK
           .

      *----------------------------------------------------------------*
      * LIST-COMMANDS (experimental): The runtime command catalog      *
      * (commands.list {includeUnavailable?, forgeAgentEnabled?}).     *
      * Input:  WS-COMMAND-CATALOG-REQ                                 *
      * Output: LS-RESPONSE (commands), LS-RETURN-CODE                 *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-LIST-COMMANDS" USING LS-COMMAND-CATALOG-REQ
           LS-RESPONSE LS-RETURN-CODE.
           MOVE LS-COMMAND-CATALOG-REQ TO WS-COMMAND-CATALOG-REQ
           PERFORM LIST-RUNTIME-COMMANDS
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * CONSOLIDATION-PROMPT (experimental): The context board         *
      * consolidation prompt (contextBoard.getConsolidationPrompt).    *
      * Output: WS-CONSOLIDATION-PROMPT (decoded prompt), LS-RESPONSE, *
      *         LS-RETURN-CODE                                         *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-CONSOLIDATION-PROMPT" USING
           LS-CONSOLIDATION-PROMPT LS-RESPONSE LS-RETURN-CODE.
           PERFORM GET-CONSOLIDATION-PROMPT
           MOVE WS-CONSOLIDATION-PROMPT TO LS-CONSOLIDATION-PROMPT
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * GET-LAST-SESSION-ID: Get the last session ID                   *
      * (session.getLastId; spaces when there is none).                *
      * Output: WS-SESSION-ID, WS-RETURN-CODE                          *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-GET-LAST-SESSION-ID" USING LS-SESSION-ID
           LS-RETURN-CODE.
           PERFORM GET-LAST-SESSION-ID-PARA
           MOVE WS-FG-SESSION-ID TO LS-SESSION-ID
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * GET-SESSION-METADATA: Get metadata for a session.              *
      * Input:  WS-SESSION-ID                                          *
      * Output: LS-RESPONSE, WS-RETURN-CODE                           *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-GET-SESSION-METADATA" USING LS-SESSION-ID
           LS-RESPONSE LS-RETURN-CODE.
           MOVE LS-SESSION-ID TO WS-FG-SESSION-ID
           PERFORM GET-SESSION-METADATA-PARA
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * LIST-MODELS: List available models.                            *
      * Output: LS-RESPONSE, WS-RETURN-CODE                           *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-LIST-MODELS" USING LS-RESPONSE
           LS-RETURN-CODE.
           PERFORM LIST-MODELS-PARA
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * GET-STATUS: Get the server status.                             *
      * Output: LS-RESPONSE, WS-RETURN-CODE                           *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-GET-STATUS" USING LS-RESPONSE
           LS-RETURN-CODE.
           PERFORM GET-STATUS-PARA
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * GET-AUTH-STATUS: Get the authentication status.                *
      * Output: LS-RESPONSE, WS-RETURN-CODE                           *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-GET-AUTH-STATUS" USING LS-RESPONSE
           LS-RETURN-CODE.
           PERFORM GET-AUTH-STATUS-PARA
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * CREATE-SESSION: Send session.create with raw JSON params.      *
      * Input:  LS-REQUEST (JSON params). SDK protocol 4 expects the   *
      *   grouped payload; the session engine's CREATE-SESSION builds  *
      *   it from the flat session options and also handles the        *
      *   session's events, so prefer it.                              *
      * Output: LS-RESPONSE, WS-RETURN-CODE                           *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-CREATE-SESSION" USING LS-REQUEST
           LS-RESPONSE LS-RETURN-CODE.
           MOVE LS-REQUEST TO WS-CALL-PARAMS
           PERFORM CREATE-SESSION-PARA
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * RESUME-SESSION: Resume an existing session by ID.              *
      * Input:  WS-SESSION-ID, LS-REQUEST (JSON params)                *
      * Output: LS-RESPONSE, WS-RETURN-CODE                           *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-RESUME-SESSION" USING LS-SESSION-ID
           LS-REQUEST LS-RESPONSE LS-RETURN-CODE.
           MOVE LS-SESSION-ID TO WS-FG-SESSION-ID
           MOVE LS-REQUEST TO WS-CALL-PARAMS
           PERFORM RESUME-SESSION-PARA
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * DELETE-SESSION: Delete a session permanently.                  *
      * Input:  WS-SESSION-ID                                          *
      * Output: WS-RETURN-CODE                                        *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-DELETE-SESSION" USING LS-SESSION-ID
           LS-RETURN-CODE.
           MOVE LS-SESSION-ID TO WS-FG-SESSION-ID
           PERFORM DELETE-SESSION-PARA
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * LIST-SESSIONS: List all sessions known to the server.          *
      * Output: LS-RESPONSE, WS-RETURN-CODE                           *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-LIST-SESSIONS" USING LS-RESPONSE
           LS-RETURN-CODE.
           PERFORM LIST-SESSIONS-PARA
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * CLEAR-SETTINGS-CACHE: Clear the cached enterprise managed      *
      * settings (managedSettings.clearCache).                         *
      * Output: LS-RESPONSE, LS-RETURN-CODE                            *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-CLEAR-SETTINGS-CACHE" USING LS-RESPONSE
           LS-RETURN-CODE.
           PERFORM CLEAR-MANAGED-SETTINGS-CACHE
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * MCP-SECRETS-SAVE: Save a legacy MCP credential in the runtime  *
      * secret store (mcp.secrets.save, Copilot CLI 1.0.116 or newer). *
      * Input:  WS-MCP-SECRETS-REQ (secret id, value, config dir)      *
      * Output: MSQ-USED-KEYCHAIN, LS-RESPONSE, LS-RETURN-CODE         *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-MCP-SECRETS-SAVE" USING LS-MCP-SECRETS-REQ
           LS-RESPONSE LS-RETURN-CODE.
           MOVE LS-MCP-SECRETS-REQ TO WS-MCP-SECRETS-REQ
           PERFORM MCP-SECRETS-SAVE
           MOVE WS-MCP-SECRETS-REQ TO LS-MCP-SECRETS-REQ
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * MCP-SECRETS-DELETE: Delete a legacy MCP credential             *
      * (mcp.secrets.delete, Copilot CLI 1.0.116 or newer).            *
      * Input:  WS-MCP-SECRETS-REQ (secret id, config dir)             *
      * Output: LS-RESPONSE, LS-RETURN-CODE                            *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-MCP-SECRETS-DELETE" USING LS-MCP-SECRETS-REQ
           LS-RESPONSE LS-RETURN-CODE.
           MOVE LS-MCP-SECRETS-REQ TO WS-MCP-SECRETS-REQ
           PERFORM MCP-SECRETS-DELETE
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * MCP-SECRETS-DEL-SERVER: Delete the legacy credentials indexed  *
      * for an MCP server (mcp.secrets.deleteServer, Copilot CLI       *
      * 1.0.116 or newer).                                             *
      * Input:  WS-MCP-SECRETS-REQ (server name, config dir)           *
      * Output: LS-RESPONSE, LS-RETURN-CODE                            *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-MCP-SECRETS-DEL-SERVER" USING LS-MCP-SECRETS-REQ
           LS-RESPONSE LS-RETURN-CODE.
           MOVE LS-MCP-SECRETS-REQ TO WS-MCP-SECRETS-REQ
           PERFORM MCP-SECRETS-DELETE-SERVER
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * EXT-APPROVALS-GRANT: Persist a pending plugin extension        *
      * permission request as a user-scoped approval before answering  *
      * it (permissions.extensionApprovals.grant, Copilot CLI 1.0.116  *
      * or newer).                                                     *
      * Input:  WS-EXT-APPROVALS-REQ (session id, request id)          *
      * Output: EAQ-GRANTED, LS-RESPONSE (approval), LS-RETURN-CODE    *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-EXT-APPROVALS-GRANT" USING LS-EXT-APPROVALS-REQ
           LS-RESPONSE LS-RETURN-CODE.
           MOVE LS-EXT-APPROVALS-REQ TO WS-EXT-APPROVALS-REQ
           PERFORM EXT-APPROVALS-GRANT
           MOVE WS-EXT-APPROVALS-REQ TO LS-EXT-APPROVALS-REQ
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * EXT-APPROVALS-LIST: List the user-scoped plugin extension      *
      * approvals (permissions.extensionApprovals.list, Copilot CLI    *
      * 1.0.116 or newer).                                             *
      * Input:  WS-EXT-APPROVALS-REQ (optional session id)             *
      * Output: LS-RESPONSE (approvals), LS-RETURN-CODE                *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-EXT-APPROVALS-LIST" USING LS-EXT-APPROVALS-REQ
           LS-RESPONSE LS-RETURN-CODE.
           MOVE LS-EXT-APPROVALS-REQ TO WS-EXT-APPROVALS-REQ
           PERFORM EXT-APPROVALS-LIST
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *----------------------------------------------------------------*
      * EXT-APPROVALS-REVOKE: Revoke one plugin extension approval     *
      * (permissions.extensionApprovals.revoke, Copilot CLI 1.0.116 or *
      * newer).                                                        *
      * Input:  WS-EXT-APPROVALS-REQ (extension name, installation     *
      *         key, optional session id)                              *
      * Output: EAQ-REVOKED, LS-RESPONSE, LS-RETURN-CODE               *
      *----------------------------------------------------------------*
       ENTRY "COPILOT-EXT-APPROVALS-REVOKE" USING LS-EXT-APPROVALS-REQ
           LS-RESPONSE LS-RETURN-CODE.
           MOVE LS-EXT-APPROVALS-REQ TO WS-EXT-APPROVALS-REQ
           PERFORM EXT-APPROVALS-REVOKE
           MOVE WS-EXT-APPROVALS-REQ TO LS-EXT-APPROVALS-REQ
           MOVE WS-READ-BUFFER TO LS-RESPONSE
           MOVE WS-RETURN-CODE TO LS-RETURN-CODE
           GOBACK
           .

      *================================================================*
      * INTERNAL PARAGRAPHS                                            *
      *================================================================*

      *----------------------------------------------------------------*
      * INIT-CLIENT: Validate options and prepare state. The CLI path  *
      * is WS-CLI-PATH, else the COPILOT_CLI_PATH environment          *
      * variable, else "copilot" on the PATH.                          *
      *----------------------------------------------------------------*
       INIT-CLIENT.
           IF CLIENT-IS-ACTIVE
               PERFORM STOP-CLI-PROCESS
           END-IF
           MOVE 0 TO WS-REQUEST-ID
           SET CLIENT-IS-STOPPED TO TRUE
           MOVE SPACES TO WS-LAST-ERROR

      *    Client mode: "coding-agent" (default) or "empty";
      *    "copilot-cli" is accepted as an alias of "coding-agent".
           IF NOT CLIENT-MODE-CODING-AGENT AND NOT CLIENT-MODE-EMPTY
               MOVE -1 TO WS-RETURN-CODE
               MOVE "Unknown client mode (use coding-agent or empty)"
                   TO WS-LAST-ERROR
               EXIT PARAGRAPH
           END-IF

           IF WS-CLI-PATH = SPACES AND WS-CLI-URL = SPACES
               ACCEPT WS-CLI-PATH FROM ENVIRONMENT "COPILOT_CLI_PATH"
                   ON EXCEPTION
                       MOVE SPACES TO WS-CLI-PATH
               END-ACCEPT
               IF WS-CLI-PATH = SPACES
                   MOVE "copilot" TO WS-CLI-PATH
               END-IF
           END-IF

           MOVE 0 TO WS-RETURN-CODE
           IF WS-AUTO-START = 1
               PERFORM START-CLI-PROCESS
           END-IF
           .

      *----------------------------------------------------------------*
      * START-CLI-PROCESS: Launch the Copilot CLI in headless stdio    *
      * mode (--headless --no-auto-update --stdio; a .js entry point   *
      * runs through node) with stdin and stdout on pipes, stderr and  *
      * the environment inherited, then run the SDK protocol 4         *
      * handshake (CONNECT-HANDSHAKE).                                 *
      *----------------------------------------------------------------*
       START-CLI-PROCESS.
           IF CLIENT-IS-ACTIVE
               MOVE 0 TO WS-RETURN-CODE
               EXIT PARAGRAPH
           END-IF

           IF WS-CLI-URL NOT = SPACES
               MOVE -4 TO WS-RETURN-CODE
               MOVE SPACES TO WS-LAST-ERROR
               STRING "WS-CLI-URL is not supported: the COBOL SDK "
                   "starts the CLI over stdio (clear WS-CLI-URL)"
                   DELIMITED SIZE INTO WS-LAST-ERROR
               END-STRING
               EXIT PARAGRAPH
           END-IF
           IF WS-CLI-PATH = SPACES
               ACCEPT WS-CLI-PATH FROM ENVIRONMENT "COPILOT_CLI_PATH"
                   ON EXCEPTION
                       MOVE SPACES TO WS-CLI-PATH
               END-ACCEPT
               IF WS-CLI-PATH = SPACES
                   MOVE "copilot" TO WS-CLI-PATH
               END-IF
           END-IF

           MOVE 0 TO WS-PQ-COUNT
           MOVE 1 TO WS-PQ-HEAD
           MOVE 0 TO WS-PROGRESS-ACTIVE
           CALL "copilot_pipe_start" USING
               BY REFERENCE WS-CLI-PATH
               BY VALUE WS-PIPE-PATH-LEN
               BY REFERENCE WS-PIPE-CWD
               BY VALUE WS-PIPE-ONE
               BY REFERENCE WS-PIPE-LOG-LEVEL
               BY VALUE WS-PIPE-ONE
               RETURNING WS-PIPE-RC
           END-CALL
           IF WS-PIPE-RC NOT = 0
               MOVE -4 TO WS-RETURN-CODE
               MOVE SPACES TO WS-PIPE-ERROR
               CALL "copilot_pipe_error" USING
                   BY REFERENCE WS-PIPE-ERROR
                   BY VALUE WS-PIPE-ERROR-CAP
                   RETURNING WS-PIPE-RC
               END-CALL
               MOVE SPACES TO WS-LAST-ERROR
               STRING "Failed to start CLI "
                   FUNCTION TRIM(WS-CLI-PATH) ": "
                   FUNCTION TRIM(WS-PIPE-ERROR)
                   DELIMITED SIZE INTO WS-LAST-ERROR
               END-STRING
               EXIT PARAGRAPH
           END-IF

           SET CLIENT-IS-ACTIVE TO TRUE
           MOVE 0 TO WS-RETURN-CODE
           PERFORM CONNECT-HANDSHAKE
           IF WS-RETURN-CODE = 0
               PERFORM REGISTER-NETWORK-PROVIDER
           END-IF
           IF WS-RETURN-CODE NOT = 0
               MOVE WS-LAST-ERROR TO WS-ERROR-TEXT
               PERFORM STOP-CLI-PROCESS
               MOVE WS-ERROR-TEXT TO WS-LAST-ERROR
               MOVE -4 TO WS-RETURN-CODE
           END-IF
           .

      *----------------------------------------------------------------*
      * STOP-CLI-PROCESS: Close the CLI's input so it exits, wait up   *
      * to five seconds (then terminate it) and close the pipes.       *
      *----------------------------------------------------------------*
       STOP-CLI-PROCESS.
           IF NOT CLIENT-IS-ACTIVE
               MOVE 0 TO WS-RETURN-CODE
               EXIT PARAGRAPH
           END-IF

           CALL "copilot_pipe_stop" RETURNING WS-PIPE-RC END-CALL
           MOVE 0 TO WS-PQ-COUNT
           MOVE 1 TO WS-PQ-HEAD
           MOVE 0 TO WS-PROGRESS-ACTIVE
           SET CLIENT-IS-STOPPED TO TRUE
           MOVE 0 TO WS-RETURN-CODE
           .

      *----------------------------------------------------------------*
      * PING-CLI: Send a ping request to verify the CLI is alive.      *
      *----------------------------------------------------------------*
       PING-CLI.
           MOVE "ping" TO WS-REQ-METHOD
           MOVE "{}" TO WS-CALL-PARAMS
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           IF WS-RETURN-CODE NOT = 0
               MOVE -4 TO WS-RETURN-CODE
           END-IF
           .

      *----------------------------------------------------------------*
      * CONNECT-HANDSHAKE: SDK protocol 4 handshake. Sends connect     *
      * with clientInfo (and the connection token when set), falls     *
      * back to ping when the server does not know connect, and        *
      * accepts exactly protocol version 4 (WS-PROTO-MIN to            *
      * WS-PROTO-MAX).                                                 *
      *----------------------------------------------------------------*
       CONNECT-HANDSHAKE.
           PERFORM BUILD-CONNECT-REQUEST
           MOVE "connect" TO WS-REQ-METHOD
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE NOT = 0
               MOVE -4 TO WS-RETURN-CODE
               MOVE "Connection handshake failed" TO WS-LAST-ERROR
               EXIT PARAGRAPH
           END-IF

      *    Servers without connect answer "Method not found".
           MOVE 0 TO WS-SCAN-COUNT
           INSPECT WS-READ-BUFFER TALLYING WS-SCAN-COUNT
               FOR ALL "-32601" ALL "Unhandled method connect"
           IF WS-SCAN-COUNT > 0
               MOVE "ping" TO WS-REQ-METHOD
               MOVE "{}" TO WS-CALL-PARAMS
               PERFORM CLIENT-REQUEST
               IF WS-RETURN-CODE NOT = 0
                   MOVE -4 TO WS-RETURN-CODE
                   MOVE "Ping handshake failed" TO WS-LAST-ERROR
                   EXIT PARAGRAPH
               END-IF
           END-IF

           PERFORM CHECK-PROTOCOL-VERSION
           .

      *----------------------------------------------------------------*
      * BUILD-CONNECT-REQUEST: connect params (WS-CALL-PARAMS) with    *
      * the connection token and clientInfo (ClientInfo). Blank        *
      * clientInfo fields are dropped; clientInfo is omitted when      *
      * every field is blank.                                          *
      *----------------------------------------------------------------*
       BUILD-CONNECT-REQUEST.
           MOVE SPACES TO WS-CALL-PARAMS
           MOVE 1 TO WS-JSON-WORK-LEN
           MOVE 0 TO WS-FIELD-COUNT
           STRING '{' DELIMITED SIZE INTO WS-CALL-PARAMS
               WITH POINTER WS-JSON-WORK-LEN
           END-STRING
           IF WS-TCP-CONN-TOKEN NOT = SPACES
               STRING '"token":"' FUNCTION TRIM(WS-TCP-CONN-TOKEN) '"'
                   DELIMITED SIZE INTO WS-CALL-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
               MOVE 1 TO WS-FIELD-COUNT
           END-IF
           IF WS-CLIENT-INFO NOT = SPACES
               IF WS-FIELD-COUNT > 0
                   STRING ',' DELIMITED SIZE INTO WS-CALL-PARAMS
                       WITH POINTER WS-JSON-WORK-LEN
                   END-STRING
               END-IF
               STRING '"clientInfo":{' DELIMITED SIZE
                   INTO WS-CALL-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
               MOVE 0 TO WS-FIELD-COUNT
               IF WS-CI-EDITOR-NAME NOT = SPACES
                   PERFORM CLIENT-INFO-SEPARATOR
                   STRING '"editorName":"'
                       FUNCTION TRIM(WS-CI-EDITOR-NAME) '"'
                       DELIMITED SIZE INTO WS-CALL-PARAMS
                       WITH POINTER WS-JSON-WORK-LEN
                   END-STRING
               END-IF
               IF WS-CI-EDITOR-VERSION NOT = SPACES
                   PERFORM CLIENT-INFO-SEPARATOR
                   STRING '"editorVersion":"'
                       FUNCTION TRIM(WS-CI-EDITOR-VERSION) '"'
                       DELIMITED SIZE INTO WS-CALL-PARAMS
                       WITH POINTER WS-JSON-WORK-LEN
                   END-STRING
               END-IF
               IF WS-CI-EXTENSION-NAME NOT = SPACES
                   PERFORM CLIENT-INFO-SEPARATOR
                   STRING '"extensionName":"'
                       FUNCTION TRIM(WS-CI-EXTENSION-NAME) '"'
                       DELIMITED SIZE INTO WS-CALL-PARAMS
                       WITH POINTER WS-JSON-WORK-LEN
                   END-STRING
               END-IF
               IF WS-CI-EXTENSION-VER NOT = SPACES
                   PERFORM CLIENT-INFO-SEPARATOR
                   STRING '"extensionVersion":"'
                       FUNCTION TRIM(WS-CI-EXTENSION-VER) '"'
                       DELIMITED SIZE INTO WS-CALL-PARAMS
                       WITH POINTER WS-JSON-WORK-LEN
                   END-STRING
               END-IF
               STRING '}' DELIMITED SIZE INTO WS-CALL-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
           END-IF
           STRING '}' DELIMITED SIZE INTO WS-CALL-PARAMS
               WITH POINTER WS-JSON-WORK-LEN
           END-STRING
           .

       CLIENT-INFO-SEPARATOR.
           IF WS-FIELD-COUNT > 0
               STRING ',' DELIMITED SIZE INTO WS-CALL-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
           END-IF
           ADD 1 TO WS-FIELD-COUNT
           .

      *----------------------------------------------------------------*
      * CHECK-PROTOCOL-VERSION: Read protocolVersion from the connect  *
      * or ping result in WS-READ-BUFFER and accept exactly the        *
      * supported range; otherwise WS-RETURN-CODE -4 and the mismatch  *
      * message in WS-LAST-ERROR.                                      *
      *----------------------------------------------------------------*
       CHECK-PROTOCOL-VERSION.
           MOVE 0 TO WS-SERVER-PROTOCOL
           MOVE 0 TO WS-PROTO-FOUND
           MOVE 0 TO WS-SCAN-POS
           INSPECT WS-READ-BUFFER TALLYING WS-SCAN-POS
               FOR CHARACTERS BEFORE INITIAL '"protocolVersion":'
           IF WS-SCAN-POS < FUNCTION LENGTH(WS-READ-BUFFER) - 20
      *        Skip the 18-character key to the first value character.
               ADD 19 TO WS-SCAN-POS
               PERFORM UNTIL WS-SCAN-POS >= FUNCTION LENGTH(
                                               WS-READ-BUFFER)
                       OR WS-READ-BUFFER(WS-SCAN-POS:1) NOT = SPACE
                   ADD 1 TO WS-SCAN-POS
               END-PERFORM
               PERFORM UNTIL WS-SCAN-POS >= FUNCTION LENGTH(
                                               WS-READ-BUFFER)
                       OR WS-READ-BUFFER(WS-SCAN-POS:1) IS NOT NUMERIC
                       OR WS-SERVER-PROTOCOL > 999
                   MOVE WS-READ-BUFFER(WS-SCAN-POS:1) TO WS-DIGIT
                   COMPUTE WS-SERVER-PROTOCOL =
                       WS-SERVER-PROTOCOL * 10 + WS-DIGIT
                   MOVE 1 TO WS-PROTO-FOUND
                   ADD 1 TO WS-SCAN-POS
               END-PERFORM
           END-IF

           MOVE WS-PROTO-MAX TO WS-SUPPORTED-PROTO-ED
           MOVE SPACES TO WS-LAST-ERROR
           IF WS-PROTO-FOUND = 0
               MOVE -4 TO WS-RETURN-CODE
               STRING "SDK protocol version mismatch: SDK supports "
                   "version " FUNCTION TRIM(WS-SUPPORTED-PROTO-ED)
                   ", but server does not report a protocol "
                   "version. Please update your SDK or server to "
                   "ensure compatibility."
                   DELIMITED SIZE INTO WS-LAST-ERROR
               END-STRING
               EXIT PARAGRAPH
           END-IF
           IF WS-SERVER-PROTOCOL < WS-PROTO-MIN
              OR WS-SERVER-PROTOCOL > WS-PROTO-MAX
               MOVE -4 TO WS-RETURN-CODE
               MOVE WS-SERVER-PROTOCOL TO WS-SERVER-PROTO-ED
               STRING "SDK protocol version mismatch: SDK supports "
                   "version " FUNCTION TRIM(WS-SUPPORTED-PROTO-ED)
                   ", but server reports version "
                   FUNCTION TRIM(WS-SERVER-PROTO-ED)
                   ". Please update your SDK or server to ensure "
                   "compatibility."
                   DELIMITED SIZE INTO WS-LAST-ERROR
               END-STRING
               EXIT PARAGRAPH
           END-IF
           MOVE 0 TO WS-RETURN-CODE
           .

      *----------------------------------------------------------------*
      * REGISTER-NETWORK-PROVIDER: network.setProvider for the         *
      * network callback programs named in WS-NETWORK-OPTIONS (an      *
      * empty object marks each registered callback). Requests are     *
      * answered by COPILOT-SESSION (ANSWER-NETWORK).                  *
      *----------------------------------------------------------------*
       REGISTER-NETWORK-PROVIDER.
           IF WS-NET-PROXY-PGM = SPACES
              AND WS-NET-NEGOTIATE-PGM = SPACES
              AND WS-NET-BASIC-PGM = SPACES
               EXIT PARAGRAPH
           END-IF
           MOVE SPACES TO WS-REQ-PARAMS
           MOVE 1 TO WS-JSON-WORK-LEN
           MOVE 0 TO WS-FIELD-COUNT
           STRING '{' DELIMITED SIZE INTO WS-REQ-PARAMS
               WITH POINTER WS-JSON-WORK-LEN
           END-STRING
           IF WS-NET-SCOPE NOT = SPACES
               STRING '"scope":"' FUNCTION TRIM(WS-NET-SCOPE) '"'
                   DELIMITED SIZE INTO WS-REQ-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
               MOVE 1 TO WS-FIELD-COUNT
           END-IF
           IF WS-NET-PROXY-PGM NOT = SPACES
               PERFORM NETWORK-SEPARATOR
               STRING '"resolveProxy":{}' DELIMITED SIZE
                   INTO WS-REQ-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
           END-IF
           IF WS-NET-NEGOTIATE-PGM NOT = SPACES
               PERFORM NETWORK-SEPARATOR
               STRING '"authenticateNegotiate":{}' DELIMITED SIZE
                   INTO WS-REQ-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
           END-IF
           IF WS-NET-BASIC-PGM NOT = SPACES
               PERFORM NETWORK-SEPARATOR
               STRING '"authenticateBasic":{}' DELIMITED SIZE
                   INTO WS-REQ-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
           END-IF
           STRING '}' DELIMITED SIZE INTO WS-REQ-PARAMS
               WITH POINTER WS-JSON-WORK-LEN
           END-STRING
           SUBTRACT 1 FROM WS-JSON-WORK-LEN
               GIVING WS-REQ-PARAMS-LEN
           MOVE "network.setProvider" TO WS-REQ-METHOD
           PERFORM SEND-RPC-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

       NETWORK-SEPARATOR.
           IF WS-FIELD-COUNT > 0
               STRING ',' DELIMITED SIZE INTO WS-REQ-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
           END-IF
           ADD 1 TO WS-FIELD-COUNT
           .

      *----------------------------------------------------------------*
      * CLEAR-MANAGED-SETTINGS-CACHE: managedSettings.clearCache {}.   *
      *----------------------------------------------------------------*
       CLEAR-MANAGED-SETTINGS-CACHE.
           MOVE "managedSettings.clearCache" TO WS-REQ-METHOD
           MOVE "{}" TO WS-REQ-PARAMS
           MOVE 2 TO WS-REQ-PARAMS-LEN
           PERFORM SEND-RPC-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * MCP-SECRETS-SAVE: mcp.secrets.save {secretId, value,           *
      * configDir?}. The value is a credential and is never logged.    *
      * Sets MSQ-USED-KEYCHAIN when the OS keychain stored it          *
      * (usedKeychain true).                                           *
      *----------------------------------------------------------------*
       MCP-SECRETS-SAVE.
           SET MSQ-USED-FILE-BACKEND TO TRUE
           PERFORM BEGIN-JSON-PARAMS
           MOVE "secretId" TO WS-JSON-KEY
           MOVE WS-MSQ-SECRET-ID TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           MOVE "value" TO WS-JSON-KEY
           MOVE WS-MSQ-VALUE TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           MOVE "configDir" TO WS-JSON-KEY
           MOVE WS-MSQ-CONFIG-DIR TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           PERFORM END-JSON-PARAMS
           MOVE "mcp.secrets.save" TO WS-REQ-METHOD
           PERFORM SEND-RPC-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           IF WS-RETURN-CODE = 0
               MOVE 0 TO WS-SCAN-COUNT
               INSPECT WS-READ-BUFFER TALLYING WS-SCAN-COUNT
                   FOR ALL '"usedKeychain":true'
               IF WS-SCAN-COUNT > 0
                   SET MSQ-USED-KEYCHAIN TO TRUE
               END-IF
           END-IF
           .

      *----------------------------------------------------------------*
      * MCP-SECRETS-DELETE: mcp.secrets.delete {secretId, configDir?}. *
      *----------------------------------------------------------------*
       MCP-SECRETS-DELETE.
           PERFORM BEGIN-JSON-PARAMS
           MOVE "secretId" TO WS-JSON-KEY
           MOVE WS-MSQ-SECRET-ID TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           MOVE "configDir" TO WS-JSON-KEY
           MOVE WS-MSQ-CONFIG-DIR TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           PERFORM END-JSON-PARAMS
           MOVE "mcp.secrets.delete" TO WS-REQ-METHOD
           PERFORM SEND-RPC-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * MCP-SECRETS-DELETE-SERVER: mcp.secrets.deleteServer            *
      * {serverName, configDir?}: every legacy credential indexed for  *
      * the MCP server.                                                *
      *----------------------------------------------------------------*
       MCP-SECRETS-DELETE-SERVER.
           PERFORM BEGIN-JSON-PARAMS
           MOVE "serverName" TO WS-JSON-KEY
           MOVE WS-MSQ-SERVER-NAME TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           MOVE "configDir" TO WS-JSON-KEY
           MOVE WS-MSQ-CONFIG-DIR TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           PERFORM END-JSON-PARAMS
           MOVE "mcp.secrets.deleteServer" TO WS-REQ-METHOD
           PERFORM SEND-RPC-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * EXT-APPROVALS-GRANT: permissions.extensionApprovals.grant      *
      * {sessionId, requestId}. Sets EAQ-GRANTED when the pending      *
      * request was eligible and persisted (granted true).             *
      *----------------------------------------------------------------*
       EXT-APPROVALS-GRANT.
           MOVE 0 TO WS-EAQ-GRANTED
           PERFORM BEGIN-JSON-PARAMS
           MOVE "sessionId" TO WS-JSON-KEY
           MOVE WS-EAQ-SESSION-ID TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           MOVE "requestId" TO WS-JSON-KEY
           MOVE WS-EAQ-REQUEST-ID TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           PERFORM END-JSON-PARAMS
           MOVE "permissions.extensionApprovals.grant" TO WS-REQ-METHOD
           PERFORM SEND-RPC-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           IF WS-RETURN-CODE = 0
               MOVE 0 TO WS-SCAN-COUNT
               INSPECT WS-READ-BUFFER TALLYING WS-SCAN-COUNT
                   FOR ALL '"granted":true'
               IF WS-SCAN-COUNT > 0
                   SET EAQ-GRANTED TO TRUE
               END-IF
           END-IF
           .

      *----------------------------------------------------------------*
      * EXT-APPROVALS-LIST: permissions.extensionApprovals.list        *
      * {sessionId?}. The approvals are left in WS-READ-BUFFER.        *
      *----------------------------------------------------------------*
       EXT-APPROVALS-LIST.
           PERFORM BEGIN-JSON-PARAMS
           MOVE "sessionId" TO WS-JSON-KEY
           MOVE WS-EAQ-SESSION-ID TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           PERFORM END-JSON-PARAMS
           MOVE "permissions.extensionApprovals.list" TO WS-REQ-METHOD
           PERFORM SEND-RPC-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * EXT-APPROVALS-REVOKE: permissions.extensionApprovals.revoke    *
      * {extensionName, installationKey, sessionId?}. Sets EAQ-REVOKED *
      * when a matching approval was removed (revoked true).           *
      *----------------------------------------------------------------*
       EXT-APPROVALS-REVOKE.
           MOVE 0 TO WS-EAQ-REVOKED
           PERFORM BEGIN-JSON-PARAMS
           MOVE "extensionName" TO WS-JSON-KEY
           MOVE WS-EAQ-EXTENSION-NAME TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           MOVE "installationKey" TO WS-JSON-KEY
           MOVE WS-EAQ-INSTALL-KEY TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           MOVE "sessionId" TO WS-JSON-KEY
           MOVE WS-EAQ-SESSION-ID TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           PERFORM END-JSON-PARAMS
           MOVE "permissions.extensionApprovals.revoke" TO WS-REQ-METHOD
           PERFORM SEND-RPC-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           IF WS-RETURN-CODE = 0
               MOVE 0 TO WS-SCAN-COUNT
               INSPECT WS-READ-BUFFER TALLYING WS-SCAN-COUNT
                   FOR ALL '"revoked":true'
               IF WS-SCAN-COUNT > 0
                   SET EAQ-REVOKED TO TRUE
               END-IF
           END-IF
           .

      *----------------------------------------------------------------*
      * BEGIN-JSON-PARAMS / END-JSON-PARAMS / PUT-JSON-STRING-FIELD:   *
      * Build the WS-REQ-PARAMS object of a server-scoped request.     *
      * PUT-JSON-STRING-FIELD appends "WS-JSON-KEY":"WS-JSON-TEXT"     *
      * (trailing blanks dropped; quotes, backslashes and control      *
      * characters escaped) and skips a blank WS-JSON-TEXT.            *
      *----------------------------------------------------------------*
       BEGIN-JSON-PARAMS.
           MOVE SPACES TO WS-REQ-PARAMS
           MOVE 1 TO WS-JSON-WORK-LEN
           MOVE 0 TO WS-FIELD-COUNT
           STRING '{' DELIMITED SIZE INTO WS-REQ-PARAMS
               WITH POINTER WS-JSON-WORK-LEN
           END-STRING
           .

       END-JSON-PARAMS.
           STRING '}' DELIMITED SIZE INTO WS-REQ-PARAMS
               WITH POINTER WS-JSON-WORK-LEN
           END-STRING
           SUBTRACT 1 FROM WS-JSON-WORK-LEN
               GIVING WS-REQ-PARAMS-LEN
           .

       PUT-JSON-STRING-FIELD.
           IF WS-JSON-TEXT = SPACES
               EXIT PARAGRAPH
           END-IF
           IF WS-FIELD-COUNT > 0
               STRING ',' DELIMITED SIZE INTO WS-REQ-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
           END-IF
           ADD 1 TO WS-FIELD-COUNT
           STRING '"' FUNCTION TRIM(WS-JSON-KEY) '":"'
               DELIMITED SIZE INTO WS-REQ-PARAMS
               WITH POINTER WS-JSON-WORK-LEN
           END-STRING
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-JSON-TEXT TRAILING))
               TO WS-JSON-TEXT-LEN
           PERFORM VARYING WS-JSON-IDX FROM 1 BY 1
                   UNTIL WS-JSON-IDX > WS-JSON-TEXT-LEN
               MOVE WS-JSON-TEXT(WS-JSON-IDX:1) TO WS-JSON-CHAR
               EVALUATE TRUE
                   WHEN WS-JSON-CHAR = '"' OR WS-JSON-CHAR = "\"
                       STRING "\" WS-JSON-CHAR DELIMITED SIZE
                           INTO WS-REQ-PARAMS
                           WITH POINTER WS-JSON-WORK-LEN
                       END-STRING
                   WHEN WS-JSON-CHAR = X"0A"
                       STRING "\n" DELIMITED SIZE INTO WS-REQ-PARAMS
                           WITH POINTER WS-JSON-WORK-LEN
                       END-STRING
                   WHEN WS-JSON-CHAR = X"0D"
                       STRING "\r" DELIMITED SIZE INTO WS-REQ-PARAMS
                           WITH POINTER WS-JSON-WORK-LEN
                       END-STRING
                   WHEN WS-JSON-CHAR = X"09"
                       STRING "\t" DELIMITED SIZE INTO WS-REQ-PARAMS
                           WITH POINTER WS-JSON-WORK-LEN
                       END-STRING
                   WHEN WS-JSON-CHAR < SPACE
                       CONTINUE
                   WHEN OTHER
                       STRING WS-JSON-CHAR DELIMITED SIZE
                           INTO WS-REQ-PARAMS
                           WITH POINTER WS-JSON-WORK-LEN
                       END-STRING
               END-EVALUATE
           END-PERFORM
           STRING '"' DELIMITED SIZE INTO WS-REQ-PARAMS
               WITH POINTER WS-JSON-WORK-LEN
           END-STRING
           .

      *----------------------------------------------------------------*
      * CHECK-RESPONSE-ERROR: Protocol 4 reports failures (including   *
      * session.delete and session.setForeground) as JSON-RPC errors.  *
      * An error in WS-READ-BUFFER sets WS-RETURN-CODE -1 and          *
      * WS-LAST-ERROR to "<WS-REQ-METHOD> failed: <message>".          *
      *----------------------------------------------------------------*
       CHECK-RESPONSE-ERROR.
           MOVE 0 TO WS-SCAN-COUNT
           INSPECT WS-READ-BUFFER TALLYING WS-SCAN-COUNT
               FOR ALL '"error":{'
           IF WS-SCAN-COUNT = 0
               EXIT PARAGRAPH
           END-IF
           MOVE -1 TO WS-RETURN-CODE
           MOVE SPACES TO WS-ERROR-TEXT
           MOVE 0 TO WS-SCAN-POS
           INSPECT WS-READ-BUFFER TALLYING WS-SCAN-POS
               FOR CHARACTERS BEFORE INITIAL '"message":"'
      *    Skip the 11-character key to the first message character.
           ADD 12 TO WS-SCAN-POS
           IF WS-SCAN-POS < FUNCTION LENGTH(WS-READ-BUFFER)
               UNSTRING WS-READ-BUFFER DELIMITED '"'
                   INTO WS-ERROR-TEXT
                   WITH POINTER WS-SCAN-POS
               END-UNSTRING
           END-IF
           MOVE SPACES TO WS-LAST-ERROR
           STRING FUNCTION TRIM(WS-REQ-METHOD) " failed: "
               FUNCTION TRIM(WS-ERROR-TEXT)
               DELIMITED SIZE INTO WS-LAST-ERROR
           END-STRING
           .

      *----------------------------------------------------------------*
      * WRITE-ONLY-MESSAGE: Write WS-WRITE-BUFFER (trailing spaces     *
      * dropped) as one Content-Length framed message.                 *
      * WS-IO-RETURN-CODE 0, or -1 when the CLI is gone.               *
      *----------------------------------------------------------------*
       WRITE-ONLY-MESSAGE.
           MOVE 0 TO WS-WRITE-LEN
           IF WS-WRITE-BUFFER NOT = SPACES
               MOVE FUNCTION LENGTH(
                   FUNCTION TRIM(WS-WRITE-BUFFER TRAILING))
                   TO WS-WRITE-LEN
           END-IF
           PERFORM PIPE-WRITE
           .

      *----------------------------------------------------------------*
      * READ-ONLY-MESSAGE: The next message into WS-READ-BUFFER: a     *
      * queued one first, else one read from the CLI waiting at most  *
      * WS-PIPE-TIMEOUT ms (-1: no limit). WS-IO-RETURN-CODE 0, -2 on  *
      * timeout, or -1 when the CLI closed its output.                 *
      *----------------------------------------------------------------*
       READ-ONLY-MESSAGE.
           IF WS-PQ-COUNT > 0
               MOVE WS-PQ-ENTRY(WS-PQ-HEAD) TO WS-READ-BUFFER
               MOVE SPACES TO WS-PQ-ENTRY(WS-PQ-HEAD)
               ADD 1 TO WS-PQ-HEAD
               IF WS-PQ-HEAD > 128
                   MOVE 1 TO WS-PQ-HEAD
               END-IF
               SUBTRACT 1 FROM WS-PQ-COUNT
               MOVE 0 TO WS-IO-RETURN-CODE
           ELSE
               PERFORM PIPE-READ
           END-IF
           .

      *----------------------------------------------------------------*
      * SEND-AND-RECEIVE: Write WS-WRITE-BUFFER and read its response  *
      * (the response with the message's id; the next message when it  *
      * has none).                                                     *
      *----------------------------------------------------------------*
       SEND-AND-RECEIVE.
           MOVE WS-WRITE-BUFFER TO WS-CJ-DOC
           MOVE 1 TO WS-CJ-DEPTH
           MOVE "id" TO WS-CJ-KEY
           PERFORM CJ-RAW-VALUE
           MOVE SPACES TO WS-AWAIT-ID
           MOVE WS-CJ-VALUE TO WS-AWAIT-ID
           PERFORM WRITE-ONLY-MESSAGE
           MOVE SPACES TO WS-READ-BUFFER
           IF WS-IO-RETURN-CODE NOT = 0
               EXIT PARAGRAPH
           END-IF
           MOVE -1 TO WS-PIPE-TIMEOUT
           IF WS-AWAIT-ID = SPACES OR WS-AWAIT-ID = "null"
               PERFORM READ-ONLY-MESSAGE
           ELSE
               PERFORM AWAIT-RESPONSE
           END-IF
           .

      *----------------------------------------------------------------*
      * PIPE-WRITE: Write WS-WRITE-BUFFER(1:WS-WRITE-LEN) through      *
      * copilot_pipe_write. WS-IO-RETURN-CODE 0 or -1.                 *
      *----------------------------------------------------------------*
       PIPE-WRITE.
           IF NOT CLIENT-IS-ACTIVE OR WS-WRITE-LEN = 0
               MOVE -1 TO WS-IO-RETURN-CODE
               EXIT PARAGRAPH
           END-IF
           MOVE WS-WRITE-LEN TO WS-PIPE-LEN
           CALL "copilot_pipe_write" USING
               BY REFERENCE WS-WRITE-BUFFER
               BY VALUE WS-PIPE-LEN
               RETURNING WS-PIPE-RC
           END-CALL
           IF WS-PIPE-RC = 0
               MOVE 0 TO WS-IO-RETURN-CODE
           ELSE
               MOVE -1 TO WS-IO-RETURN-CODE
           END-IF
           .

      *----------------------------------------------------------------*
      * PIPE-READ: Read the next message from the CLI into             *
      * WS-READ-BUFFER (padded with spaces; longer messages are cut to *
      * 8192 bytes), waiting at most WS-PIPE-TIMEOUT ms (-1: no        *
      * limit). WS-IO-RETURN-CODE 0, -2 on timeout or -1 at the end of *
      * the CLI's output.                                              *
      *----------------------------------------------------------------*
       PIPE-READ.
           MOVE SPACES TO WS-READ-BUFFER
           IF NOT CLIENT-IS-ACTIVE
               MOVE -1 TO WS-IO-RETURN-CODE
               EXIT PARAGRAPH
           END-IF
           CALL "copilot_pipe_read" USING
               BY REFERENCE WS-READ-BUFFER
               BY VALUE WS-PIPE-CAP
               BY REFERENCE WS-PIPE-LEN
               BY VALUE WS-PIPE-TIMEOUT
               RETURNING WS-PIPE-RC
           END-CALL
           EVALUATE WS-PIPE-RC
               WHEN 0
                   MOVE 0 TO WS-IO-RETURN-CODE
               WHEN 1
                   MOVE -2 TO WS-IO-RETURN-CODE
               WHEN OTHER
                   MOVE -1 TO WS-IO-RETURN-CODE
           END-EVALUATE
           .

      *----------------------------------------------------------------*
      * AWAIT-RESPONSE: Read until the response whose id is            *
      * WS-AWAIT-ID arrives (left in WS-READ-BUFFER). Notifications,   *
      * server requests and other responses read meanwhile are queued *
      * for COPILOT-CLIENT-READ. WS-IO-RETURN-CODE 0 or -1.            *
      *----------------------------------------------------------------*
       AWAIT-RESPONSE.
           MOVE 0 TO WS-AWAIT-DONE
           MOVE -1 TO WS-PIPE-TIMEOUT
           PERFORM UNTIL WS-AWAIT-DONE = 1
               PERFORM PIPE-READ
               IF WS-IO-RETURN-CODE NOT = 0
                   MOVE 1 TO WS-AWAIT-DONE
               ELSE
                   PERFORM CLASSIFY-MESSAGE
                   IF WS-MSG-HAS-METHOD = 0
                      AND WS-MSG-ID = WS-AWAIT-ID
                       MOVE 1 TO WS-AWAIT-DONE
                   ELSE
                       PERFORM ENQUEUE-MESSAGE
                   END-IF
               END-IF
           END-PERFORM
           .

      *    WS-MSG-HAS-METHOD and WS-MSG-ID (raw) of WS-READ-BUFFER.
       CLASSIFY-MESSAGE.
           MOVE WS-READ-BUFFER TO WS-CJ-DOC
           MOVE 1 TO WS-CJ-DEPTH
           MOVE "method" TO WS-CJ-KEY
           PERFORM CJ-FIND-KEY
           MOVE 0 TO WS-MSG-HAS-METHOD
           IF WS-CJ-POS > 0
               MOVE 1 TO WS-MSG-HAS-METHOD
           END-IF
           MOVE "id" TO WS-CJ-KEY
           PERFORM CJ-RAW-VALUE
           MOVE SPACES TO WS-MSG-ID
           MOVE WS-CJ-VALUE TO WS-MSG-ID
           .

      *    Queue WS-READ-BUFFER; when the queue is full the oldest
      *    message makes room.
       ENQUEUE-MESSAGE.
           IF WS-PQ-COUNT >= 128
               ADD 1 TO WS-PQ-HEAD
               IF WS-PQ-HEAD > 128
                   MOVE 1 TO WS-PQ-HEAD
               END-IF
               SUBTRACT 1 FROM WS-PQ-COUNT
           END-IF
           COMPUTE WS-PQ-SLOT =
               FUNCTION MOD(WS-PQ-HEAD - 1 + WS-PQ-COUNT, 128) + 1
           MOVE WS-READ-BUFFER TO WS-PQ-ENTRY(WS-PQ-SLOT)
           ADD 1 TO WS-PQ-COUNT
           .

      *----------------------------------------------------------------*
      * CLIENT-REQUEST: Send WS-REQ-METHOD with WS-CALL-PARAMS (a JSON *
      * object; SPACES sends {}) under the next request id and wait    *
      * for its response (WS-READ-BUFFER). WS-RETURN-CODE 0, -1 for a  *
      * request that does not fit, or -4 when the client is not active*
      * or the connection to the CLI is lost (message in              *
      * WS-LAST-ERROR). JSON-RPC errors are left to                   *
      * CHECK-RESPONSE-ERROR.                                          *
      *----------------------------------------------------------------*
       CLIENT-REQUEST.
           MOVE SPACES TO WS-READ-BUFFER
           IF NOT CLIENT-IS-ACTIVE
               MOVE -4 TO WS-RETURN-CODE
               MOVE "Client is not active" TO WS-LAST-ERROR
               EXIT PARAGRAPH
           END-IF
           IF WS-CALL-PARAMS = SPACES
               MOVE "{}" TO WS-CALL-PARAMS
           END-IF
           MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-CALL-PARAMS TRAILING))
               TO WS-CALL-PARAMS-LEN
           IF WS-CALL-PARAMS-LEN > 8000
               MOVE -1 TO WS-RETURN-CODE
               MOVE SPACES TO WS-LAST-ERROR
               STRING FUNCTION TRIM(WS-REQ-METHOD)
                   " failed: the request is larger than 8000 bytes"
                   DELIMITED SIZE INTO WS-LAST-ERROR
               END-STRING
               EXIT PARAGRAPH
           END-IF
           ADD 1 TO WS-REQUEST-ID
           MOVE WS-REQUEST-ID TO WS-REQUEST-ID-ED
           MOVE SPACES TO WS-AWAIT-ID
           MOVE FUNCTION TRIM(WS-REQUEST-ID-ED) TO WS-AWAIT-ID
           MOVE SPACES TO WS-WRITE-BUFFER
           MOVE 1 TO WS-JSON-WORK-LEN
           STRING '{"jsonrpc":"2.0","id":'
               FUNCTION TRIM(WS-REQUEST-ID-ED)
               ',"method":"'
               FUNCTION TRIM(WS-REQ-METHOD)
               '","params":'
               WS-CALL-PARAMS(1:WS-CALL-PARAMS-LEN)
               '}'
               DELIMITED SIZE INTO WS-WRITE-BUFFER
               WITH POINTER WS-JSON-WORK-LEN
           END-STRING
           PERFORM WRITE-ONLY-MESSAGE
           IF WS-IO-RETURN-CODE = 0
               PERFORM AWAIT-RESPONSE
           END-IF
           IF WS-IO-RETURN-CODE = 0
               MOVE 0 TO WS-RETURN-CODE
           ELSE
               MOVE -4 TO WS-RETURN-CODE
               MOVE SPACES TO WS-READ-BUFFER
               MOVE SPACES TO WS-LAST-ERROR
               STRING "Connection to the Copilot CLI lost during "
                   FUNCTION TRIM(WS-REQ-METHOD)
                   DELIMITED SIZE INTO WS-LAST-ERROR
               END-STRING
           END-IF
           .

      *----------------------------------------------------------------*
      * SEND-RPC-REQUEST: Send WS-REQ-METHOD with                      *
      * WS-REQ-PARAMS(1:WS-REQ-PARAMS-LEN) and wait for its response.  *
      *----------------------------------------------------------------*
       SEND-RPC-REQUEST.
           MOVE SPACES TO WS-CALL-PARAMS
           IF WS-REQ-PARAMS-LEN > 0
               MOVE WS-REQ-PARAMS(1:WS-REQ-PARAMS-LEN)
                   TO WS-CALL-PARAMS
           END-IF
           PERFORM CLIENT-REQUEST
           .

      *    {"sessionId": WS-FG-SESSION-ID} as WS-CALL-PARAMS.
       BUILD-SESSION-ID-PARAMS.
           PERFORM BEGIN-JSON-PARAMS
           MOVE "sessionId" TO WS-JSON-KEY
           MOVE WS-FG-SESSION-ID TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           PERFORM END-JSON-PARAMS
           MOVE SPACES TO WS-CALL-PARAMS
           MOVE WS-REQ-PARAMS(1:WS-REQ-PARAMS-LEN) TO WS-CALL-PARAMS
           .

      *    WS-FG-SESSION-ID = result.sessionId of WS-READ-BUFFER
      *    (spaces when absent or null).
       READ-RESULT-SESSION-ID.
           MOVE SPACES TO WS-FG-SESSION-ID
           MOVE WS-READ-BUFFER TO WS-CJ-DOC
           MOVE 2 TO WS-CJ-DEPTH
           MOVE "sessionId" TO WS-CJ-KEY
           PERFORM CJ-STRING-VALUE
           IF WS-CJ-VALUE NOT = "null"
               MOVE WS-CJ-VALUE TO WS-FG-SESSION-ID
           END-IF
           .

      *----------------------------------------------------------------*
      * GET-FOREGROUND-SESSION: session.getForeground; the session id  *
      * goes to WS-FG-SESSION-ID.                                      *
      *----------------------------------------------------------------*
       GET-FOREGROUND-SESSION.
           MOVE SPACES TO WS-FG-SESSION-ID
           MOVE "session.getForeground" TO WS-REQ-METHOD
           MOVE "{}" TO WS-CALL-PARAMS
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           IF WS-RETURN-CODE = 0
               PERFORM READ-RESULT-SESSION-ID
           END-IF
           .

      *----------------------------------------------------------------*
      * SET-FOREGROUND-SESSION: session.setForeground {sessionId}.     *
      *----------------------------------------------------------------*
       SET-FOREGROUND-SESSION.
           MOVE "session.setForeground" TO WS-REQ-METHOD
           PERFORM BUILD-SESSION-ID-PARAMS
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * GET-LAST-SESSION-ID-PARA: session.getLastId; the session id    *
      * goes to WS-FG-SESSION-ID.                                      *
      *----------------------------------------------------------------*
       GET-LAST-SESSION-ID-PARA.
           MOVE SPACES TO WS-FG-SESSION-ID
           MOVE "session.getLastId" TO WS-REQ-METHOD
           MOVE "{}" TO WS-CALL-PARAMS
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           IF WS-RETURN-CODE = 0
               PERFORM READ-RESULT-SESSION-ID
           END-IF
           .

      *----------------------------------------------------------------*
      * GET-SESSION-METADATA-PARA: session.getMetadata {sessionId}.    *
      *----------------------------------------------------------------*
       GET-SESSION-METADATA-PARA.
           MOVE "session.getMetadata" TO WS-REQ-METHOD
           PERFORM BUILD-SESSION-ID-PARAMS
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * LIST-MODELS-PARA: List available models (models.list).         *
      *----------------------------------------------------------------*
       LIST-MODELS-PARA.
           MOVE "models.list" TO WS-REQ-METHOD
           MOVE "{}" TO WS-CALL-PARAMS
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * GET-STATUS-PARA: Get the server status (status.get).           *
      *----------------------------------------------------------------*
       GET-STATUS-PARA.
           MOVE "status.get" TO WS-REQ-METHOD
           MOVE "{}" TO WS-CALL-PARAMS
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * GET-AUTH-STATUS-PARA: Get the authentication status            *
      * (auth.getStatus).                                              *
      *----------------------------------------------------------------*
       GET-AUTH-STATUS-PARA.
           MOVE "auth.getStatus" TO WS-REQ-METHOD
           MOVE "{}" TO WS-CALL-PARAMS
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * CREATE-SESSION-PARA: session.create with the raw params in     *
      * WS-CALL-PARAMS.                                                *
      *----------------------------------------------------------------*
       CREATE-SESSION-PARA.
           MOVE "session.create" TO WS-REQ-METHOD
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * RESUME-SESSION-PARA: Resume an existing session by ID.         *
      * Complete protocol 4 resume params (with sessionId, for example *
      * from BUILD-RESUME-PARAMS of the session engine) are sent as    *
      * they are; otherwise only the session id is sent.               *
      *----------------------------------------------------------------*
       RESUME-SESSION-PARA.
           MOVE 0 TO WS-SCAN-COUNT
           INSPECT WS-CALL-PARAMS TALLYING WS-SCAN-COUNT
               FOR ALL '"sessionId"'
           MOVE "session.resume" TO WS-REQ-METHOD
           IF WS-SCAN-COUNT = 0
               PERFORM BUILD-SESSION-ID-PARAMS
           END-IF
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * DELETE-SESSION-PARA: Delete a session permanently              *
      * (session.delete {sessionId}).                                  *
      *----------------------------------------------------------------*
       DELETE-SESSION-PARA.
           MOVE "session.delete" TO WS-REQ-METHOD
           PERFORM BUILD-SESSION-ID-PARAMS
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * LIST-SESSIONS-PARA: List all sessions (session.list).          *
      *----------------------------------------------------------------*
       LIST-SESSIONS-PARA.
           MOVE "session.list" TO WS-REQ-METHOD
           MOVE "{}" TO WS-CALL-PARAMS
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * REPORT-TOOL-PROGRESS: session.tools.reportProgress {sessionId, *
      * requestId, message} for the running tool program, written     *
      * without waiting: the response (or a -32601 error from a        *
      * runtime without the method) is skipped by the event loop.      *
      *----------------------------------------------------------------*
       REPORT-TOOL-PROGRESS.
           IF WS-PROGRESS-ACTIVE = 0
              OR WS-INVOKE-PROGRESS-TOKEN NOT = WS-PROGRESS-ACTIVE
              OR NOT CLIENT-IS-ACTIVE
               EXIT PARAGRAPH
           END-IF
           PERFORM BEGIN-JSON-PARAMS
           MOVE "sessionId" TO WS-JSON-KEY
           MOVE WS-PROGRESS-SESSION-ID TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           MOVE "requestId" TO WS-JSON-KEY
           MOVE WS-PROGRESS-REQUEST-ID TO WS-JSON-TEXT
           PERFORM PUT-JSON-STRING-FIELD
           MOVE "message" TO WS-JSON-KEY
           MOVE WS-INVOKE-PROGRESS TO WS-JSON-TEXT
           IF WS-JSON-TEXT = SPACES
               PERFORM PUT-JSON-EMPTY-FIELD
           ELSE
               PERFORM PUT-JSON-STRING-FIELD
           END-IF
           PERFORM END-JSON-PARAMS
           ADD 1 TO WS-REQUEST-ID
           MOVE WS-REQUEST-ID TO WS-REQUEST-ID-ED
           MOVE SPACES TO WS-WRITE-BUFFER
           MOVE 1 TO WS-JSON-WORK-LEN
           STRING '{"jsonrpc":"2.0","id":'
               FUNCTION TRIM(WS-REQUEST-ID-ED)
               ',"method":"session.tools.reportProgress","params":'
               WS-REQ-PARAMS(1:WS-REQ-PARAMS-LEN)
               '}'
               DELIMITED SIZE INTO WS-WRITE-BUFFER
               WITH POINTER WS-JSON-WORK-LEN
           END-STRING
           PERFORM WRITE-ONLY-MESSAGE
           .

      *----------------------------------------------------------------*
      * LIST-RUNTIME-COMMANDS: commands.list {includeUnavailable?,     *
      * forgeAgentEnabled?} (the runtime command catalog).             *
      *----------------------------------------------------------------*
       LIST-RUNTIME-COMMANDS.
           PERFORM BEGIN-JSON-PARAMS
           MOVE "includeUnavailable" TO WS-JSON-KEY
           MOVE WS-CCR-INCLUDE-UNAVAILABLE TO WS-JSON-FLAG
           PERFORM PUT-JSON-BOOLEAN-FIELD
           MOVE "forgeAgentEnabled" TO WS-JSON-KEY
           MOVE WS-CCR-FORGE-AGENT TO WS-JSON-FLAG
           PERFORM PUT-JSON-BOOLEAN-FIELD
           PERFORM END-JSON-PARAMS
           MOVE "commands.list" TO WS-REQ-METHOD
           PERFORM SEND-RPC-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           .

      *----------------------------------------------------------------*
      * GET-CONSOLIDATION-PROMPT: contextBoard.getConsolidationPrompt  *
      * {}; result.prompt is decoded into WS-CONSOLIDATION-PROMPT.     *
      *----------------------------------------------------------------*
       GET-CONSOLIDATION-PROMPT.
           MOVE SPACES TO WS-CONSOLIDATION-PROMPT
           MOVE "contextBoard.getConsolidationPrompt" TO WS-REQ-METHOD
           MOVE "{}" TO WS-CALL-PARAMS
           PERFORM CLIENT-REQUEST
           IF WS-RETURN-CODE = 0
               PERFORM CHECK-RESPONSE-ERROR
           END-IF
           IF WS-RETURN-CODE = 0
               MOVE WS-READ-BUFFER TO WS-CJ-DOC
               MOVE 2 TO WS-CJ-DEPTH
               MOVE "prompt" TO WS-CJ-KEY
               PERFORM CJ-STRING-VALUE
               MOVE WS-CJ-VALUE TO WS-CONSOLIDATION-PROMPT
           END-IF
           .

      *    Appends "WS-JSON-KEY":true or false for WS-JSON-FLAG "Y" or
      *    "N" to the WS-REQ-PARAMS object; any other flag adds nothing.
       PUT-JSON-BOOLEAN-FIELD.
           IF WS-JSON-FLAG NOT = "Y" AND WS-JSON-FLAG NOT = "N"
               EXIT PARAGRAPH
           END-IF
           IF WS-FIELD-COUNT > 0
               STRING ',' DELIMITED SIZE INTO WS-REQ-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
           END-IF
           ADD 1 TO WS-FIELD-COUNT
           IF WS-JSON-FLAG = "Y"
               STRING '"' FUNCTION TRIM(WS-JSON-KEY) '":true'
                   DELIMITED SIZE INTO WS-REQ-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
           ELSE
               STRING '"' FUNCTION TRIM(WS-JSON-KEY) '":false'
                   DELIMITED SIZE INTO WS-REQ-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
           END-IF
           .

      *    Appends "WS-JSON-KEY":"" to the WS-REQ-PARAMS object.
       PUT-JSON-EMPTY-FIELD.
           IF WS-FIELD-COUNT > 0
               STRING ',' DELIMITED SIZE INTO WS-REQ-PARAMS
                   WITH POINTER WS-JSON-WORK-LEN
               END-STRING
           END-IF
           ADD 1 TO WS-FIELD-COUNT
           STRING '"' FUNCTION TRIM(WS-JSON-KEY) '":""'
               DELIMITED SIZE INTO WS-REQ-PARAMS
               WITH POINTER WS-JSON-WORK-LEN
           END-STRING
           .

      *================================================================*
      * JSON key lookup in WS-CJ-DOC. Keys are matched at an exact     *
      * nesting depth WS-CJ-DEPTH (1 = top-level object).              *
      *================================================================*

      *    WS-CJ-POS = first character of the value of WS-CJ-KEY, or 0.
       CJ-FIND-KEY.
           MOVE 0 TO WS-CJ-POS
           MOVE 0 TO WS-CJ-LEVEL
           MOVE 0 TO WS-CJ-IN-STR
           MOVE 0 TO WS-CJ-KEY-LEN
           IF WS-CJ-KEY NOT = SPACES
               MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-CJ-KEY TRAILING))
                   TO WS-CJ-KEY-LEN
           END-IF
           MOVE 0 TO WS-CJ-END
           IF WS-CJ-DOC NOT = SPACES
               MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-CJ-DOC TRAILING))
                   TO WS-CJ-END
           END-IF
           MOVE 1 TO WS-CJ-I
           PERFORM UNTIL WS-CJ-I > WS-CJ-END OR WS-CJ-POS > 0
               MOVE WS-CJ-DOC(WS-CJ-I:1) TO WS-CJ-CH
               IF WS-CJ-IN-STR = 1
                   EVALUATE WS-CJ-CH
                       WHEN "\"
                           ADD 1 TO WS-CJ-I
                       WHEN '"'
                           MOVE 0 TO WS-CJ-IN-STR
                       WHEN OTHER
                           CONTINUE
                   END-EVALUATE
               ELSE
                   EVALUATE WS-CJ-CH
                       WHEN "{"
                       WHEN "["
                           ADD 1 TO WS-CJ-LEVEL
                       WHEN "}"
                       WHEN "]"
                           SUBTRACT 1 FROM WS-CJ-LEVEL
                       WHEN '"'
                           PERFORM CJ-CHECK-KEY
                       WHEN OTHER
                           CONTINUE
                   END-EVALUATE
               END-IF
               ADD 1 TO WS-CJ-I
           END-PERFORM
           .

       CJ-CHECK-KEY.
           MOVE 1 TO WS-CJ-IN-STR
           IF WS-CJ-LEVEL NOT = WS-CJ-DEPTH OR WS-CJ-KEY-LEN = 0
               EXIT PARAGRAPH
           END-IF
           IF WS-CJ-I + WS-CJ-KEY-LEN + 1 > WS-CJ-END
               EXIT PARAGRAPH
           END-IF
           IF WS-CJ-DOC(WS-CJ-I + 1:WS-CJ-KEY-LEN)
                  NOT = WS-CJ-KEY(1:WS-CJ-KEY-LEN)
              OR WS-CJ-DOC(WS-CJ-I + WS-CJ-KEY-LEN + 1:1) NOT = '"'
               EXIT PARAGRAPH
           END-IF
           COMPUTE WS-CJ-J = WS-CJ-I + WS-CJ-KEY-LEN + 2
           PERFORM UNTIL WS-CJ-J > WS-CJ-END
                      OR WS-CJ-DOC(WS-CJ-J:1) NOT = SPACE
               ADD 1 TO WS-CJ-J
           END-PERFORM
           IF WS-CJ-J > WS-CJ-END
               EXIT PARAGRAPH
           END-IF
           IF WS-CJ-DOC(WS-CJ-J:1) NOT = ":"
               EXIT PARAGRAPH
           END-IF
           ADD 1 TO WS-CJ-J
           PERFORM UNTIL WS-CJ-J > WS-CJ-END
                      OR WS-CJ-DOC(WS-CJ-J:1) NOT = SPACE
               ADD 1 TO WS-CJ-J
           END-PERFORM
           IF WS-CJ-J <= WS-CJ-END
               MOVE WS-CJ-J TO WS-CJ-POS
               MOVE 0 TO WS-CJ-IN-STR
           END-IF
           .

      *    WS-CJ-VALUE = the unescaped string value of WS-CJ-KEY (a
      *    non-string value raw; spaces when absent). \uXXXX escapes
      *    are kept as written.
       CJ-STRING-VALUE.
           PERFORM CJ-FIND-KEY
           MOVE SPACES TO WS-CJ-VALUE
           MOVE 0 TO WS-CJ-VALUE-LEN
           IF WS-CJ-POS = 0
               EXIT PARAGRAPH
           END-IF
           IF WS-CJ-DOC(WS-CJ-POS:1) NOT = '"'
               PERFORM CJ-READ-RAW
               EXIT PARAGRAPH
           END-IF
           COMPUTE WS-CJ-J = WS-CJ-POS + 1
           PERFORM UNTIL WS-CJ-J > WS-CJ-END
                      OR WS-CJ-DOC(WS-CJ-J:1) = '"'
               MOVE WS-CJ-DOC(WS-CJ-J:1) TO WS-CJ-CH
               IF WS-CJ-CH = "\" AND WS-CJ-J < WS-CJ-END
                   ADD 1 TO WS-CJ-J
                   MOVE WS-CJ-DOC(WS-CJ-J:1) TO WS-CJ-CH
                   EVALUATE WS-CJ-CH
                       WHEN "n"
                           MOVE X"0A" TO WS-CJ-CH
                       WHEN "r"
                           MOVE X"0D" TO WS-CJ-CH
                       WHEN "t"
                           MOVE X"09" TO WS-CJ-CH
                       WHEN OTHER
                           CONTINUE
                   END-EVALUATE
               END-IF
               IF WS-CJ-VALUE-LEN < FUNCTION LENGTH(WS-CJ-VALUE)
                   ADD 1 TO WS-CJ-VALUE-LEN
                   MOVE WS-CJ-CH TO WS-CJ-VALUE(WS-CJ-VALUE-LEN:1)
               END-IF
               ADD 1 TO WS-CJ-J
           END-PERFORM
           .

      *    WS-CJ-VALUE = the raw JSON text of WS-CJ-KEY's value.
       CJ-RAW-VALUE.
           PERFORM CJ-FIND-KEY
           MOVE SPACES TO WS-CJ-VALUE
           MOVE 0 TO WS-CJ-VALUE-LEN
           IF WS-CJ-POS > 0
               PERFORM CJ-READ-RAW
           END-IF
           .

       CJ-READ-RAW.
           MOVE 0 TO WS-CJ-LEVEL
           MOVE 0 TO WS-CJ-IN-STR
           MOVE WS-CJ-POS TO WS-CJ-J
           PERFORM UNTIL WS-CJ-J > WS-CJ-END
               MOVE WS-CJ-DOC(WS-CJ-J:1) TO WS-CJ-CH
               IF WS-CJ-IN-STR = 1
                   EVALUATE WS-CJ-CH
                       WHEN "\"
                           ADD 1 TO WS-CJ-J
                       WHEN '"'
                           MOVE 0 TO WS-CJ-IN-STR
                           IF WS-CJ-LEVEL = 0
                               EXIT PERFORM
                           END-IF
                       WHEN OTHER
                           CONTINUE
                   END-EVALUATE
               ELSE
                   EVALUATE WS-CJ-CH
                       WHEN '"'
                           MOVE 1 TO WS-CJ-IN-STR
                       WHEN "{"
                       WHEN "["
                           ADD 1 TO WS-CJ-LEVEL
                       WHEN "}"
                       WHEN "]"
                           IF WS-CJ-LEVEL = 0
                               SUBTRACT 1 FROM WS-CJ-J
                               EXIT PERFORM
                           END-IF
                           SUBTRACT 1 FROM WS-CJ-LEVEL
                           IF WS-CJ-LEVEL = 0
                               EXIT PERFORM
                           END-IF
                       WHEN ","
                           IF WS-CJ-LEVEL = 0
                               SUBTRACT 1 FROM WS-CJ-J
                               EXIT PERFORM
                           END-IF
                       WHEN OTHER
                           CONTINUE
                   END-EVALUATE
               END-IF
               ADD 1 TO WS-CJ-J
           END-PERFORM
           IF WS-CJ-J > WS-CJ-END
               MOVE WS-CJ-END TO WS-CJ-J
           END-IF
           IF WS-CJ-J >= WS-CJ-POS
               COMPUTE WS-CJ-VALUE-LEN = WS-CJ-J - WS-CJ-POS + 1
               MOVE WS-CJ-DOC(WS-CJ-POS:WS-CJ-VALUE-LEN) TO WS-CJ-VALUE
           END-IF
           MOVE 0 TO WS-CJ-VALUE-LEN
           IF WS-CJ-VALUE NOT = SPACES
               MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-CJ-VALUE TRAILING))
                   TO WS-CJ-VALUE-LEN
           END-IF
           .

      *----------------------------------------------------------------*
      * SET-SESSION-FS-PROVIDER                                        *
      * Register a session filesystem provider via                     *
      * sessionFs.setProvider                                          *
      *----------------------------------------------------------------*
       SET-SESSION-FS-PROVIDER.
           IF NOT SESSION-FS-ON
               SET RC-SUCCESS TO TRUE
               GOBACK
           END-IF

           MOVE SPACES TO WS-REQ-PARAMS
           STRING
               '{"initialCwd":"'
               FUNCTION TRIM(WS-SFS-INITIAL-CWD TRAILING)
               '","sessionStatePath":"'
               FUNCTION TRIM(WS-SFS-STATE-PATH TRAILING)
               '","conventions":"'
               FUNCTION TRIM(WS-SFS-CONVENTIONS TRAILING)
               '"}'
               DELIMITED BY SIZE
               INTO WS-REQ-PARAMS
           END-STRING

           MOVE FUNCTION LENGTH(
               FUNCTION TRIM(WS-REQ-PARAMS TRAILING))
               TO WS-REQ-PARAMS-LEN

           MOVE "sessionFs.setProvider" TO WS-REQ-METHOD
           PERFORM SEND-RPC-REQUEST

           .
