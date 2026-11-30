/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/
package com.github.copilot;

import com.github.copilot.Types.SessionFsFileInfo;
import com.github.copilot.Types.SessionFsProvider;
import com.github.copilot.internal.JsonRpcClient;

import java.io.FileNotFoundException;
import java.nio.file.NoSuchFileException;
import java.time.Instant;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Answers the runtime's {@code sessionFs.*} requests with a {@link SessionFsProvider}, mirroring
 * the core SDK's session filesystem adapter: provider failures become {@code SessionFsError}
 * results ({@code ENOENT} for missing files, {@code UNKNOWN} otherwise) instead of JSON-RPC errors.
 * Binary, byte-range and SQLite operations are not part of the provider interface, so they answer
 * with "not supported" (the client never declares those capabilities).
 */
final class SessionFsAdapter {
    /** The request methods this adapter serves. */
    static final String[] METHODS = {
        "sessionFs.readFile", "sessionFs.readFileBytes", "sessionFs.readFileRange", "sessionFs.writeFile",
        "sessionFs.writeFileBytes", "sessionFs.appendFile", "sessionFs.exists", "sessionFs.stat",
        "sessionFs.mkdir", "sessionFs.readdir", "sessionFs.readdirWithTypes", "sessionFs.rm",
        "sessionFs.rename", "sessionFs.sqliteQuery", "sessionFs.sqliteTransaction", "sessionFs.sqliteExists",
    };

    private SessionFsAdapter() {}

    /**
     * Serves one {@code sessionFs.*} request.
     *
     * @param provider the provider
     * @param method the request method
     * @param params the request parameters
     * @return the wire result ({@link JsonRpcClient#NULL_RESULT} for a JSON {@code null})
     * @throws Exception for SQLite requests, which the provider interface does not support
     */
    static Map<String, Object> handle(SessionFsProvider provider, String method, Map<String, Object> params)
            throws Exception {
        String sessionId = string(params.get("sessionId"));
        String path = string(params.get("path"));
        switch (method) {
            case "sessionFs.readFile":
                try {
                    String content = provider.readFile(sessionId, path);
                    return map("content", content != null ? content : "");
                } catch (Exception e) {
                    return withError(map("content", ""), e);
                }
            case "sessionFs.writeFile":
                try {
                    provider.writeFile(sessionId, path, string(params.get("content")));
                    return JsonRpcClient.NULL_RESULT;
                } catch (Exception e) {
                    return toError(e);
                }
            case "sessionFs.appendFile":
                try {
                    provider.appendFile(sessionId, path, string(params.get("content")));
                    return JsonRpcClient.NULL_RESULT;
                } catch (Exception e) {
                    return toError(e);
                }
            case "sessionFs.exists":
                try {
                    return map("exists", provider.exists(sessionId, path));
                } catch (Exception e) {
                    return map("exists", false);
                }
            case "sessionFs.stat":
                try {
                    SessionFsFileInfo info = provider.stat(sessionId, path);
                    if (info == null) throw new IllegalStateException("stat returned no file information");
                    Map<String, Object> result = new HashMap<>();
                    result.put("isFile", info.isFile);
                    result.put("isDirectory", info.isDirectory);
                    result.put("size", info.size);
                    result.put("mtime", info.modifiedAt != null ? info.modifiedAt : Instant.now().toString());
                    result.put("birthtime", info.createdAt != null ? info.createdAt : Instant.now().toString());
                    return result;
                } catch (Exception e) {
                    Map<String, Object> result = new HashMap<>();
                    result.put("isFile", false);
                    result.put("isDirectory", false);
                    result.put("size", 0);
                    result.put("mtime", Instant.now().toString());
                    result.put("birthtime", Instant.now().toString());
                    return withError(result, e);
                }
            case "sessionFs.mkdir":
                try {
                    provider.mkdir(sessionId, path, Boolean.TRUE.equals(params.get("recursive")));
                    return JsonRpcClient.NULL_RESULT;
                } catch (Exception e) {
                    return toError(e);
                }
            case "sessionFs.readdir":
                try {
                    List<String> entries = provider.readdir(sessionId, path);
                    return map("entries", entries != null ? entries : new ArrayList<String>());
                } catch (Exception e) {
                    return withError(map("entries", new ArrayList<String>()), e);
                }
            case "sessionFs.readdirWithTypes":
                try {
                    List<Map<String, Object>> entries = new ArrayList<>();
                    List<SessionFsFileInfo> infos = provider.readdirWithTypes(sessionId, path);
                    if (infos != null) {
                        for (SessionFsFileInfo info : infos) {
                            if (info == null) continue;
                            Map<String, Object> entry = new HashMap<>();
                            entry.put("name", info.name);
                            entry.put("type", info.isDirectory ? "directory" : "file");
                            entries.add(entry);
                        }
                    }
                    return map("entries", entries);
                } catch (Exception e) {
                    return withError(map("entries", new ArrayList<Object>()), e);
                }
            case "sessionFs.rm":
                try {
                    provider.rm(sessionId, path, Boolean.TRUE.equals(params.get("recursive")));
                    return JsonRpcClient.NULL_RESULT;
                } catch (Exception e) {
                    // force: a missing path is not an error.
                    if (Boolean.TRUE.equals(params.get("force")) && isNotFound(e)) return JsonRpcClient.NULL_RESULT;
                    return toError(e);
                }
            case "sessionFs.rename":
                try {
                    provider.rename(sessionId, string(params.get("src")), string(params.get("dest")));
                    return JsonRpcClient.NULL_RESULT;
                } catch (Exception e) {
                    return toError(e);
                }
            case "sessionFs.readFileBytes":
                return withError(map("content", ""), "Binary reads are not supported");
            case "sessionFs.writeFileBytes":
                return error("UNKNOWN", "Binary writes are not supported");
            case "sessionFs.readFileRange": {
                Map<String, Object> result = map("content", "");
                result.put("byteLength", 0);
                return withError(result, "Byte-range reads are not supported by this SessionFs provider");
            }
            case "sessionFs.sqliteTransaction": {
                Map<String, Object> failure = new HashMap<>();
                failure.put("errorClass", "fatal");
                failure.put("message", "SQLite transactions are not supported by this provider");
                Map<String, Object> result = map("results", new ArrayList<Object>());
                result.put("error", failure);
                return result;
            }
            case "sessionFs.sqliteQuery":
            case "sessionFs.sqliteExists":
                throw new UnsupportedOperationException("SQLite is not supported by this provider");
            default:
                throw new UnsupportedOperationException("Unsupported session filesystem method " + method);
        }
    }

    private static boolean isNotFound(Throwable error) {
        return error instanceof NoSuchFileException || error instanceof FileNotFoundException;
    }

    private static Map<String, Object> toError(Throwable error) {
        String message = error.getMessage() != null ? error.getMessage() : error.toString();
        return error(isNotFound(error) ? "ENOENT" : "UNKNOWN", message);
    }

    private static Map<String, Object> error(String code, String message) {
        Map<String, Object> error = new HashMap<>();
        error.put("code", code);
        if (message != null) error.put("message", message);
        return error;
    }

    private static Map<String, Object> withError(Map<String, Object> result, Throwable error) {
        result.put("error", toError(error));
        return result;
    }

    private static Map<String, Object> withError(Map<String, Object> result, String message) {
        result.put("error", error("UNKNOWN", message));
        return result;
    }

    private static Map<String, Object> map(String key, Object value) {
        Map<String, Object> result = new HashMap<>();
        result.put(key, value);
        return result;
    }

    private static String string(Object value) {
        return value instanceof String ? (String) value : null;
    }
}
