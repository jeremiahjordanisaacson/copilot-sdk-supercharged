## Tool definition helpers for the GitHub Copilot SDK for Nim.
##
## Provides the `defineTool` template and JSON schema generation
## for registering tools that the Copilot model can invoke.

import std/[json, tables]
import ./types

# ---------------------------------------------------------------------------
# JSON Schema generation from ToolParameter sequences
# ---------------------------------------------------------------------------

proc toJsonSchema*(params: seq[ToolParameter]): JsonNode =
  ## Convert a sequence of ToolParameter into a JSON Schema object.
  let properties = newJObject()
  var requiredFields = newJArray()

  for p in params:
    properties[p.name] = %*{
      "type": p.`type`,
      "description": p.description,
    }
    if p.required:
      requiredFields.add(%p.name)

  result = %*{
    "type": "object",
    "properties": properties,
  }
  if requiredFields.len > 0:
    result["required"] = requiredFields

# ---------------------------------------------------------------------------
# Tool builder
# ---------------------------------------------------------------------------

proc newTool*(name, description: string; params: seq[ToolParameter];
              handler: ToolHandler; idempotent = false): Tool =
  ## Create a Tool with the given name, description, parameters, and handler.
  ## Set `idempotent` when repeating a call with the same arguments is safe.
  Tool(
    name: name,
    description: description,
    parameters: params,
    handler: handler,
    idempotent: idempotent,
  )

proc newTool*(name, description: string; params: seq[ToolParameter];
              handler: ToolInvocationHandler; idempotent = false): Tool =
  ## Create a Tool whose handler also receives the `ToolInvocation`, for example to
  ## call `invocation.reportProgress("...")` while it runs.
  Tool(
    name: name,
    description: description,
    parameters: params,
    invocationHandler: handler,
    idempotent: idempotent,
  )

proc newToolParameter*(name, `type`, description: string;
                       required = true): ToolParameter =
  ## Create a single ToolParameter descriptor.
  ToolParameter(
    name: name,
    `type`: `type`,
    description: description,
    required: required,
  )

# ---------------------------------------------------------------------------
# Convenience template for inline tool definition
# ---------------------------------------------------------------------------

template defineTool*(toolName, toolDesc: string;
                     toolParams: seq[ToolParameter];
                     body: untyped): Tool =
  ## Define a tool inline. Inside `body`, `params` is a `JsonNode`
  ## containing the invocation parameters from the model.
  newTool(toolName, toolDesc, toolParams,
    proc(params {.inject.}: JsonNode): string =
      body
  )

# ---------------------------------------------------------------------------
# Serialization helpers
# ---------------------------------------------------------------------------

proc toRegistrationJson*(tool: Tool): JsonNode =
  ## Serialize a Tool to its tool definition (`tools.definitions` entry), with
  ## `hasHandler` telling the runtime whether this client runs the tool.
  result = %*{
    "name": tool.name,
    "description": tool.description,
    "parameters": toJsonSchema(tool.parameters),
    "hasHandler": tool.hasHandler,
  }
  if tool.idempotent:
    result["idempotent"] = %true

proc toolsToJson*(tools: seq[Tool]): JsonNode =
  ## Serialize a list of tools to a JSON array for registration.
  result = newJArray()
  for t in tools:
    result.add(t.toRegistrationJson())
