// Copyright (c) Microsoft Corporation. All rights reserved.
// V SDK - JSON helpers for SDK protocol 4 wire payloads

module copilot

import rand
import x.json2

fn bool_json(value bool) string {
	return if value { 'true' } else { 'false' }
}

// decode_object parses raw JSON and returns it as a map (empty when not an object).
fn decode_object(raw string) map[string]json2.Any {
	value := json2.decode[json2.Any](raw) or { return map[string]json2.Any{} }
	if value is map[string]json2.Any {
		return value
	}
	return map[string]json2.Any{}
}

fn any_str(obj map[string]json2.Any, key string) string {
	value := obj[key] or { return '' }
	if value is string {
		return value
	}
	return ''
}

fn any_bool(obj map[string]json2.Any, key string) bool {
	value := obj[key] or { return false }
	if value is bool {
		return value
	}
	return false
}

fn any_int(obj map[string]json2.Any, key string) int {
	value := obj[key] or { return 0 }
	if value is json2.Null || value is string || value is bool {
		return 0
	}
	return value.int()
}

// any_raw returns the raw JSON of a member, or '' when absent or null.
fn any_raw(obj map[string]json2.Any, key string) string {
	value := obj[key] or { return '' }
	if value is json2.Null {
		return ''
	}
	return value.json_str()
}

// any_str_list returns the string items of an array member ([] when absent).
fn any_str_list(obj map[string]json2.Any, key string) []string {
	mut items := []string{}
	value := obj[key] or { return items }
	if value is []json2.Any {
		for item in value {
			if item is string {
				items << item
			}
		}
	}
	return items
}

fn new_registration_id() string {
	return rand.uuid_v4()
}

// client_info_json renders `clientInfo` for `connect`, or '' when every field is empty.
pub fn client_info_json(info ClientInfo) string {
	mut parts := map[string]string{}
	if info.editor_name.len > 0 {
		parts['editorName'] = json_str(info.editor_name)
	}
	if info.editor_version.len > 0 {
		parts['editorVersion'] = json_str(info.editor_version)
	}
	if info.extension_name.len > 0 {
		parts['extensionName'] = json_str(info.extension_name)
	}
	if info.extension_version.len > 0 {
		parts['extensionVersion'] = json_str(info.extension_version)
	}
	if parts.len == 0 {
		return ''
	}
	return build_params(parts)
}

// to_json renders the `gitHubToken.getToken` answer.
pub fn (r GitHubTokenResult) to_json() string {
	if r.cancelled || r.access_token.len == 0 {
		return '{"kind":"cancelled"}'
	}
	mut parts := map[string]string{}
	parts['kind'] = '"token"'
	parts['accessToken'] = json_str(r.access_token)
	if r.token_type.len > 0 {
		parts['tokenType'] = json_str(r.token_type)
	}
	parts['expiresIn'] = '${r.expires_in}'
	return build_params(parts)
}

// to_json renders `permissions.sandbox`.
pub fn (s SandboxConfig) to_json() string {
	mut parts := map[string]string{}
	parts['enabled'] = bool_json(s.enabled)
	if s.allow_bypass {
		parts['allowBypass'] = 'true'
	}
	if value := s.add_current_working_directory {
		parts['addCurrentWorkingDirectory'] = bool_json(value)
	}
	if value := s.sandbox_mcp_servers {
		parts['sandboxMcpServers'] = bool_json(value)
	}
	if s.user_policy.len > 0 {
		parts['userPolicy'] = s.user_policy
	}
	return build_params(parts)
}

// to_json renders `inference.capabilities` (limits use snake_case wire keys).
pub fn (m ModelCapabilitiesOverride) to_json() string {
	mut supports := map[string]string{}
	if value := m.supports_vision {
		supports['vision'] = bool_json(value)
	}
	if value := m.supports_tool_calls {
		supports['toolCalls'] = bool_json(value)
	}
	if value := m.supports_reasoning_effort {
		supports['reasoningEffort'] = bool_json(value)
	}
	mut limits := map[string]string{}
	if m.max_prompt_tokens > 0 {
		limits['max_prompt_tokens'] = '${m.max_prompt_tokens}'
	}
	if m.max_output_tokens > 0 {
		limits['max_output_tokens'] = '${m.max_output_tokens}'
	}
	if m.max_context_window_tokens > 0 {
		limits['max_context_window_tokens'] = '${m.max_context_window_tokens}'
	}
	mut parts := map[string]string{}
	if supports.len > 0 {
		parts['supports'] = build_params(supports)
	}
	if limits.len > 0 {
		parts['limits'] = build_params(limits)
	}
	return build_params(parts)
}

// to_json renders `tools.imageGeneration`.
pub fn (i ImageGenerationConfig) to_json() string {
	mut parts := map[string]string{}
	if value := i.enabled {
		parts['enabled'] = bool_json(value)
	}
	if value := i.watermark {
		parts['watermark'] = bool_json(value)
	}
	if value := i.save_to_disk {
		parts['saveToDisk'] = bool_json(value)
	}
	return build_params(parts)
}

// to_json renders `execution.autopilot`.
pub fn (a AutopilotConfig) to_json() string {
	mut parts := map[string]string{}
	if value := a.continuation_enabled {
		parts['continuationEnabled'] = bool_json(value)
	}
	if value := a.max_continues {
		parts['maxContinues'] = '${value}'
	}
	return build_params(parts)
}

fn add_connection_fields(mut parts map[string]string, provider_type string, base_url string, api_key string, api_key_command string, bearer_token string, wire_api string, transport string, model_provider string, azure AzureProviderOptions, headers map[string]string) {
	if provider_type.len > 0 {
		parts['type'] = json_str(provider_type)
	}
	if base_url.len > 0 {
		parts['baseUrl'] = json_str(base_url)
	}
	if api_key.len > 0 {
		parts['apiKey'] = json_str(api_key)
	}
	if api_key_command.len > 0 {
		parts['apiKeyCommand'] = json_str(api_key_command)
	}
	if bearer_token.len > 0 {
		parts['bearerToken'] = json_str(bearer_token)
	}
	if wire_api.len > 0 {
		parts['wireApi'] = json_str(wire_api)
	}
	if transport.len > 0 {
		parts['transport'] = json_str(transport)
	}
	if model_provider.len > 0 {
		parts['modelProvider'] = json_str(model_provider)
	}
	if azure.api_version.len > 0 {
		parts['azure'] = '{"apiVersion":${json_str(azure.api_version)}}'
	}
	if headers.len > 0 {
		mut header_parts := map[string]string{}
		for name, value in headers {
			header_parts[json_str(name)] = json_str(value)
		}
		parts['headers'] = build_params(header_parts)
	}
}

// to_json renders the legacy flat `provider` (translated by group_session_params).
pub fn (p ProviderConfig) to_json() string {
	mut parts := map[string]string{}
	add_connection_fields(mut parts, p.provider_type, p.base_url, p.api_key, p.api_key_command,
		p.bearer_token, p.wire_api, p.transport, p.model_provider, p.azure, p.headers)
	if p.model_id.len > 0 {
		parts['modelId'] = json_str(p.model_id)
	}
	if p.wire_model.len > 0 {
		parts['wireModel'] = json_str(p.wire_model)
	}
	if p.max_prompt_tokens > 0 {
		parts['maxPromptTokens'] = '${p.max_prompt_tokens}'
	}
	if p.max_context_window_tokens > 0 {
		parts['maxContextWindowTokens'] = '${p.max_context_window_tokens}'
	}
	if p.max_output_tokens > 0 {
		parts['maxOutputTokens'] = '${p.max_output_tokens}'
	}
	return build_params(parts)
}

// to_json renders one `inference.providers` entry.
pub fn (p NamedProviderConfig) to_json() string {
	mut parts := map[string]string{}
	parts['name'] = json_str(p.name)
	add_connection_fields(mut parts, p.provider_type, p.base_url, p.api_key, p.api_key_command,
		p.bearer_token, p.wire_api, p.transport, p.model_provider, p.azure, p.headers)
	return build_params(parts)
}

// to_json renders one `inference.models` entry.
pub fn (m ProviderModelConfig) to_json() string {
	mut parts := map[string]string{}
	parts['provider'] = json_str(m.provider)
	parts['id'] = json_str(m.id)
	if m.model_id.len > 0 {
		parts['modelId'] = json_str(m.model_id)
	}
	if m.wire_model.len > 0 {
		parts['wireModel'] = json_str(m.wire_model)
	}
	if m.name.len > 0 {
		parts['name'] = json_str(m.name)
	}
	if m.max_prompt_tokens > 0 {
		parts['maxPromptTokens'] = '${m.max_prompt_tokens}'
	}
	if m.max_context_window_tokens > 0 {
		parts['maxContextWindowTokens'] = '${m.max_context_window_tokens}'
	}
	if m.max_output_tokens > 0 {
		parts['maxOutputTokens'] = '${m.max_output_tokens}'
	}
	if caps := m.capabilities {
		parts['capabilities'] = caps.to_json()
	}
	return build_params(parts)
}

// to_json renders `github.capi`.
pub fn (c CapiConfig) to_json() string {
	if value := c.enabled {
		return '{"enabled":${bool_json(value)}}'
	}
	return '{}'
}

// parse_policy_helper_failure decodes a raw `policyHelperFailure` object.
pub fn parse_policy_helper_failure(raw string) ?PolicyHelperFailure {
	value := json2.decode[json2.Any](raw) or { return none }
	if value !is map[string]json2.Any {
		return none
	}
	obj := value.as_map()
	return PolicyHelperFailure{
		category:                 any_str(obj, 'category')
		failure_mode:             any_str(obj, 'failureMode')
		message:                  any_str(obj, 'message')
		previous_policy_retained: any_bool(obj, 'previousPolicyRetained')
		reason:                   any_str(obj, 'reason')
		authority:                any_str(obj, 'authority')
		code:                     any_str(obj, 'code')
		diagnostic:               any_str(obj, 'diagnostic')
		details:                  any_raw(obj, 'details')
		help_link:                any_raw(obj, 'helpLink')
	}
}

// policy_helper_failure returns the structured Policy Helper failure carried in
// an RPC error (`error.data.policyHelperFailure`), for example when
// session.create or session.resume is refused by managed policy.
pub fn policy_helper_failure(err IError) ?PolicyHelperFailure {
	if err is RpcError {
		obj := decode_object(err.data)
		raw := any_raw(obj, 'policyHelperFailure')
		if raw.len > 0 {
			return parse_policy_helper_failure(raw)
		}
	}
	return none
}

// parse_permission_mode_result decodes a session.permissions.setMode result.
pub fn parse_permission_mode_result(raw string) PermissionModeResult {
	obj := decode_object(raw)
	return PermissionModeResult{
		success: any_bool(obj, 'success')
		mode:    any_str(obj, 'mode')
		reason:  any_str(obj, 'reason')
	}
}

// parse_shell_output decodes the data of a `tool.shell_output` event.
pub fn parse_shell_output(raw string) ShellOutputData {
	obj := decode_object(raw)
	return ShellOutputData{
		tool_call_id: any_str(obj, 'toolCallId')
		text:         any_str(obj, 'text')
		sequence:     any_int(obj, 'sequence')
		stream:       any_str(obj, 'stream')
	}
}

// parse_user_input_request decodes `userInput.request` params, passing
// `imageAttachmentConstraints`, `requestId` and `_meta` (raw JSON) through.
pub fn parse_user_input_request(raw string) UserInputRequest {
	obj := decode_object(raw)
	mut request := UserInputRequest{
		session_id: any_str(obj, 'sessionId')
		question:   any_str(obj, 'question')
		choices:    any_str_list(obj, 'choices')
		request_id: any_str(obj, 'requestId')
		meta:       any_raw(obj, '_meta')
	}
	if value := obj['allowFreeform'] {
		if value is bool {
			request.allow_freeform = value
		}
	}
	if value := obj['imageAttachmentConstraints'] {
		if value is map[string]json2.Any {
			request.image_attachment_constraints = UserInputImageAttachmentConstraints{
				allowed_mime_types:  any_str_list(value, 'allowedMimeTypes')
				max_bytes_per_image: any_int(value, 'maxBytesPerImage')
				max_count:           any_int(value, 'maxCount')
			}
		}
	}
	return request
}

// to_json renders one ask_user image attachment (`type` is always "image").
pub fn (a UserInputImageAttachment) to_json() string {
	mut parts := map[string]string{}
	parts['type'] = '"image"'
	parts['data'] = json_str(a.data)
	parts['mimeType'] = json_str(a.mime_type)
	if a.description.len > 0 {
		parts['description'] = json_str(a.description)
	}
	if a.display_name.len > 0 {
		parts['displayName'] = json_str(a.display_name)
	}
	return build_params(parts)
}

// to_json renders the `userInput.request` answer; `attachments` is sent only when set.
pub fn (r UserInputResponse) to_json() string {
	mut parts := map[string]string{}
	parts['answer'] = json_str(r.answer)
	parts['wasFreeform'] = bool_json(r.was_freeform)
	if r.attachments.len > 0 {
		parts['attachments'] = '[${r.attachments.map(it.to_json()).join(',')}]'
	}
	return build_params(parts)
}

// parse_mcp_secrets_save_result decodes a `mcp.secrets.save` result.
pub fn parse_mcp_secrets_save_result(raw string) McpSecretsSaveResult {
	return McpSecretsSaveResult{
		used_keychain: any_bool(decode_object(raw), 'usedKeychain')
	}
}

fn parse_extension_approval(obj map[string]json2.Any) PermissionsExtensionApproval {
	return PermissionsExtensionApproval{
		extension_name:     any_str(obj, 'extensionName')
		plugin_name:        any_str(obj, 'pluginName')
		capabilities:       any_str_list(obj, 'capabilities')
		granted_at:         any_str(obj, 'grantedAt')
		installation_key:   any_str(obj, 'installationKey')
		installation_label: any_str(obj, 'installationLabel')
	}
}

// parse_extension_approvals_grant_result decodes a
// `permissions.extensionApprovals.grant` result.
pub fn parse_extension_approvals_grant_result(raw string) PermissionsExtensionApprovalsGrantResult {
	obj := decode_object(raw)
	if value := obj['approval'] {
		if value is map[string]json2.Any {
			return PermissionsExtensionApprovalsGrantResult{
				granted:  any_bool(obj, 'granted')
				approval: parse_extension_approval(value)
			}
		}
	}
	return PermissionsExtensionApprovalsGrantResult{
		granted: any_bool(obj, 'granted')
	}
}

// parse_extension_approvals_list_result decodes a
// `permissions.extensionApprovals.list` result.
pub fn parse_extension_approvals_list_result(raw string) PermissionsExtensionApprovalsListResult {
	obj := decode_object(raw)
	mut approvals := []PermissionsExtensionApproval{}
	if value := obj['approvals'] {
		if value is []json2.Any {
			for item in value {
				if item is map[string]json2.Any {
					approvals << parse_extension_approval(item)
				}
			}
		}
	}
	return PermissionsExtensionApprovalsListResult{
		approvals: approvals
	}
}

// parse_extension_approvals_revoke_result decodes a
// `permissions.extensionApprovals.revoke` result.
pub fn parse_extension_approvals_revoke_result(raw string) PermissionsExtensionApprovalsRevokeResult {
	return PermissionsExtensionApprovalsRevokeResult{
		revoked: any_bool(decode_object(raw), 'revoked')
	}
}

// verify_protocol_version checks the `connect` / `ping` result. The server
// must report exactly `protocol_version`.
pub fn verify_protocol_version(result string) ! {
	obj := decode_object(result)
	reported := obj['protocolVersion'] or {
		return error('SDK protocol version mismatch: SDK supports version ${protocol_version}, but server does not report a protocol version. Please update your SDK or server to ensure compatibility.')
	}
	if reported is json2.Null {
		return error('SDK protocol version mismatch: SDK supports version ${protocol_version}, but server does not report a protocol version. Please update your SDK or server to ensure compatibility.')
	}
	server_version := reported.int()
	if server_version != protocol_version {
		return error('SDK protocol version mismatch: SDK supports version ${protocol_version}, but server reports version ${reported.str()}. Please update your SDK or server to ensure compatibility.')
	}
}

// --- v3.2.0: protocol 4 event-path and feature payloads ---

fn any_i64(obj map[string]json2.Any, key string) i64 {
	value := obj[key] or { return 0 }
	if value is json2.Null || value is string || value is bool {
		return 0
	}
	return value.i64()
}

fn any_opt_bool(obj map[string]json2.Any, key string) ?bool {
	value := obj[key] or { return none }
	if value is bool {
		return value
	}
	return none
}

fn string_list_json(items []string) string {
	return '[${items.map(json_str(it)).join(',')}]'
}

fn string_map_json(values map[string]string) string {
	mut parts := map[string]string{}
	for key, value in values {
		parts[json_str(key)] = json_str(value)
	}
	return build_params(parts)
}

// parse_permission_request decodes `permission.requested` event data. The
// legacy `action`, `resource` and `description` fields are derived from the
// protocol 4 request.
pub fn parse_permission_request(raw string, session_id string) PermissionRequest {
	data := decode_object(raw)
	mut request := map[string]json2.Any{}
	if value := data['permissionRequest'] {
		if value is map[string]json2.Any {
			request = value.clone()
		}
	}
	mut resource := ''
	for key in ['path', 'fileName', 'url', 'fullCommandText', 'toolName', 'serverName'] {
		resource = any_str(request, key)
		if resource.len > 0 {
			break
		}
	}
	mut description := any_str(request, 'intention')
	if description.len == 0 {
		description = any_str(request, 'toolDescription')
	}
	return PermissionRequest{
		resource:             resource
		action:               any_str(request, 'kind')
		description:          description
		kind:                 any_str(request, 'kind')
		tool_call_id:         any_str(request, 'toolCallId')
		tool_name:            any_str(request, 'toolName')
		session_id:           session_id
		request_id:           any_str(data, 'requestId')
		raw:                  any_raw(data, 'permissionRequest')
		prompt_request:       any_raw(data, 'promptRequest')
		agent_mode:           any_str(data, 'agentMode')
		permission_mode:      any_str(data, 'permissionMode')
		owner_session_id:     any_str(data, 'ownerSessionId')
		program_tool_call_id: any_str(data, 'programToolCallId')
	}
}

// permission_wire_kind returns the protocol 4 decision kind of a response:
// `kind` with legacy values mapped, or `approved` when `kind` is empty.
pub fn permission_wire_kind(response PermissionResponse) string {
	if response.kind.len == 0 {
		return if response.approved { permission_approve_once } else { permission_reject }
	}
	return match response.kind {
		'approved', 'approve', 'allow' {
			permission_approve_once
		}
		'approved-for-session' {
			permission_approve_for_session
		}
		'approved-for-location' {
			permission_approve_for_location
		}
		'denied-interactively-by-user', 'denied-by-rules',
		'denied-no-approval-rule-and-could-not-request-from-user',
		'denied-by-content-exclusion-policy', 'denied-by-permission-request-hook', 'denied', 'deny' {
			permission_reject
		}
		else {
			response.kind
		}
	}
}

// permission_result_json renders the `result` of
// `session.permissions.handlePendingPermissionRequest`.
pub fn permission_result_json(response PermissionResponse) string {
	mut parts := raw_object_members(response.extra)
	kind := permission_wire_kind(response)
	parts['kind'] = json_str(kind)
	if kind == permission_reject && response.feedback.len > 0 {
		parts['feedback'] = json_str(response.feedback)
	}
	return build_params(parts)
}

// parse_elicitation_request decodes `elicitation.requested` event data.
pub fn parse_elicitation_request(raw string, session_id string) ElicitationRequest {
	data := decode_object(raw)
	return ElicitationRequest{
		session_id:         session_id
		request_id:         any_str(data, 'requestId')
		message:            any_str(data, 'message')
		mode:               any_str(data, 'mode')
		requested_schema:   any_raw(data, 'requestedSchema')
		elicitation_source: any_str(data, 'elicitationSource')
		url:                any_str(data, 'url')
		meta:               any_raw(data, '_meta')
	}
}

// to_json renders the `result` of `session.ui.handlePendingElicitation`;
// `content` and `_meta` are sent only when they are JSON objects.
pub fn (r ElicitationResult) to_json() string {
	mut parts := map[string]string{}
	parts['action'] = json_str(if r.action.len > 0 { r.action } else { 'cancel' })
	if r.content.trim_space().starts_with('{') {
		parts['content'] = r.content
	}
	if r.meta.trim_space().starts_with('{') {
		parts['_meta'] = r.meta
	}
	return build_params(parts)
}

// parse_exit_plan_mode_request decodes `exitPlanMode.request` params.
pub fn parse_exit_plan_mode_request(raw string) ExitPlanModeRequest {
	obj := decode_object(raw)
	return ExitPlanModeRequest{
		session_id:         any_str(obj, 'sessionId')
		summary:            any_str(obj, 'summary')
		plan_content:       any_str(obj, 'planContent')
		actions:            any_str_list(obj, 'actions')
		recommended_action: any_str(obj, 'recommendedAction')
	}
}

// exit_plan_mode_response_json renders the `exitPlanMode.request` answer.
pub fn exit_plan_mode_response_json(response ExitPlanModeResponse) string {
	mut parts := map[string]string{}
	parts['approved'] = bool_json(response.approved)
	if response.selected_action.len > 0 {
		parts['selectedAction'] = json_str(response.selected_action)
	}
	if response.feedback.len > 0 {
		parts['feedback'] = json_str(response.feedback)
	}
	return build_params(parts)
}

// parse_host_policy_pre_check_request decodes `hostPolicy.preCheck` params.
pub fn parse_host_policy_pre_check_request(raw string) HostPolicyPreCheckRequest {
	obj := decode_object(raw)
	return HostPolicyPreCheckRequest{
		session_id:         any_str(obj, 'sessionId')
		request_id:         any_str(obj, 'requestId')
		permission_request: any_raw(obj, 'permissionRequest')
		prompt_request:     any_raw(obj, 'promptRequest')
		agent_mode:         any_str(obj, 'agentMode')
		policy_revision:    any_i64(obj, 'policyRevision')
	}
}

// parse_permissions_capabilities decodes a `session.permissions.getCapabilities` result.
pub fn parse_permissions_capabilities(raw string) PermissionsCapabilities {
	obj := decode_object(raw)
	return PermissionsCapabilities{
		assisted_approval:     any_bool(obj, 'assistedApproval')
		bypass_permissions:    any_bool(obj, 'bypassPermissions')
		host_policy_pre_check: any_opt_bool(obj, 'hostPolicyPreCheck')
	}
}

fn (p PermissionsConfigureParams) to_parts() map[string]string {
	mut parts := map[string]string{}
	if check := p.host_policy_pre_check {
		parts['hostPolicyPreCheck'] = '{"enabled":${bool_json(check.enabled)},"policyRevision":${check.policy_revision}}'
	}
	if value := p.approve_all_tool_permission_requests {
		parts['approveAllToolPermissionRequests'] = bool_json(value)
	}
	if value := p.approve_all_read_permission_requests {
		parts['approveAllReadPermissionRequests'] = bool_json(value)
	}
	if value := p.assisted_approval_instructions {
		parts['assistedApprovalInstructions'] = json_str(value)
	}
	if value := p.host_policy_permission_handler {
		parts['hostPolicyPermissionHandler'] = bool_json(value)
	}
	return parts
}

// to_json renders the set fields of `session.permissions.configure` params.
pub fn (p PermissionsConfigureParams) to_json() string {
	return build_params(p.to_parts())
}

// to_json renders root-level `extensionSources` with only the keys that are set.
pub fn (e ExtensionSources) to_json() string {
	mut parts := map[string]string{}
	if value := e.user {
		parts['user'] = bool_json(value)
	}
	if value := e.project {
		parts['project'] = bool_json(value)
	}
	if value := e.plugins {
		parts['plugins'] = bool_json(value)
	}
	return build_params(parts)
}

// to_json renders one `mcp.servers` entry; `deferTools` is sent only when set.
pub fn (m McpServerConfig) to_json() string {
	mut parts := map[string]string{}
	parts['type'] = json_str(match m.server_type {
		.stdio { 'stdio' }
		.http { 'http' }
	})
	if m.command.len > 0 {
		parts['command'] = json_str(m.command)
	}
	if m.args.len > 0 {
		parts['args'] = string_list_json(m.args)
	}
	if m.url.len > 0 {
		parts['url'] = json_str(m.url)
	}
	if m.env.len > 0 {
		parts['env'] = string_map_json(m.env)
	}
	if m.headers.len > 0 {
		parts['headers'] = string_map_json(m.headers)
	}
	if m.defer_tools.len > 0 {
		parts['deferTools'] = json_str(m.defer_tools)
	}
	return build_params(parts)
}

// to_json renders one `interaction.commands` entry (the handler is not sent).
pub fn (c CommandDefinition) to_json() string {
	return '{"name":${json_str(c.name)},"description":${json_str(c.description)}}'
}

// to_json renders `commands.list` params with only the fields that are set.
pub fn (r RuntimeCommandCatalogRequest) to_json() string {
	mut parts := map[string]string{}
	if value := r.include_unavailable {
		parts['includeUnavailable'] = bool_json(value)
	}
	if value := r.forge_agent_enabled {
		parts['forgeAgentEnabled'] = bool_json(value)
	}
	return build_params(parts)
}

fn parse_slash_command_info(obj map[string]json2.Any) SlashCommandInfo {
	mut input := ?SlashCommandInput(none)
	if value := obj['input'] {
		if value is map[string]json2.Any {
			input = SlashCommandInput{
				hint:                     any_str(value, 'hint')
				choices:                  any_raw(value, 'choices')
				required:                 any_opt_bool(value, 'required')
				completion:               any_str(value, 'completion')
				preserve_multiline_input: any_opt_bool(value, 'preserveMultilineInput')
			}
		}
	}
	return SlashCommandInfo{
		name:                         any_str(obj, 'name')
		description:                  any_str(obj, 'description')
		kind:                         any_str(obj, 'kind')
		allow_during_agent_execution: any_bool(obj, 'allowDuringAgentExecution')
		display_name:                 any_str(obj, 'displayName')
		source:                       any_str(obj, 'source')
		aliases:                      any_str_list(obj, 'aliases')
		input:                        input
		stops_queue_processing:       any_opt_bool(obj, 'stopsQueueProcessing')
		available_at_session_start:   any_opt_bool(obj, 'availableAtSessionStart')
		cli_args_json:                any_str(obj, 'cliArgsJson')
		skill_name:                   any_str(obj, 'skillName')
		plugin_name:                  any_str(obj, 'pluginName')
		experimental:                 any_opt_bool(obj, 'experimental')
		schedulable:                  any_opt_bool(obj, 'schedulable')
	}
}

// parse_command_list decodes a `commands.list` result.
pub fn parse_command_list(raw string) CommandList {
	obj := decode_object(raw)
	mut commands := []SlashCommandInfo{}
	if value := obj['commands'] {
		if value is []json2.Any {
			for item in value {
				if item is map[string]json2.Any {
					commands << parse_slash_command_info(item)
				}
			}
		}
	}
	return CommandList{
		commands: commands
	}
}