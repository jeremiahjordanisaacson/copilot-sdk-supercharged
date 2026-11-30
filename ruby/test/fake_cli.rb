# frozen_string_literal: true

# Copyright (c) Microsoft Corporation. All rights reserved.

require "minitest/autorun"
require "json"
require "securerandom"
require "socket"
require "time"

$LOAD_PATH.unshift(File.expand_path("../lib", __dir__))
require "copilot"

# In-process fake Copilot CLI that speaks Content-Length framed JSON-RPC over TCP. Unit tests
# drive the SDK through its public API (CopilotClient with +cli_url+) and script the runtime
# side: answer the SDK's requests, push session events and send server-to-client requests.
class FakeCli
  # A scripted JSON-RPC error answer.
  RpcError = Struct.new(:code, :message)

  attr_reader :port

  def initialize
    @server = TCPServer.new("127.0.0.1", 0)
    @port = @server.addr[1]
    @lock = Mutex.new
    @cond = ConditionVariable.new
    @write_lock = Mutex.new
    @requests = []
    @responses = {}
    @next_id = 0
    @socket = nil
    @handlers = {
      "ping" => ->(_p) { { "message" => "pong", "protocolVersion" => Copilot.sdk_protocol_version } },
      "session.create" => ->(p) { { "sessionId" => p["sessionId"] || "session-1" } },
      "session.resume" => ->(p) { { "sessionId" => p["sessionId"] } },
      "session.tools.handlePendingToolCall" => ->(_p) { { "success" => true } },
      "session.permissions.handlePendingPermissionRequest" => ->(_p) { { "success" => true } },
      "session.ui.handlePendingElicitation" => ->(_p) { { "success" => true } },
      "session.commands.handlePendingCommand" => ->(_p) { { "success" => true } },
      "session.mcp.oauth.handlePendingRequest" => ->(_p) { { "success" => true } },
      "session.permissions.getCapabilities" => ->(_p) { { "assistedApproval" => true, "bypassPermissions" => true } },
      "session.permissions.configure" => ->(_p) { { "success" => true } },
    }
    @thread = Thread.new { serve }
  end

  # Scripts the answer to a request method: a fixed value, an RpcError, or a block that
  # receives the params (it runs on its own thread, so it may block or emit events first).
  def on(method, result = nil, &block)
    handler = block || ->(_params) { result }
    @lock.synchronize { @handlers[method] = handler }
  end

  # @return [Array<Hash>] the SDK requests received so far (optionally only one method)
  def requests(method = nil)
    @lock.synchronize { method ? @requests.select { |r| r["method"] == method } : @requests.dup }
  end

  # Waits until the SDK sent +count+ requests of +method+ and returns the last one's params.
  def wait_for_request(method, count: 1, timeout: 5)
    deadline = Time.now + timeout
    @lock.synchronize do
      loop do
        matching = @requests.select { |r| r["method"] == method }
        return matching[count - 1]["params"] if matching.length >= count

        remaining = deadline - Time.now
        raise "timed out waiting for #{method}; received #{@requests.map { |r| r['method'] }}" if remaining <= 0

        @cond.wait(@lock, remaining)
      end
    end
  end

  # Pushes a session event notification to the SDK.
  def emit_event(session_id, type, data, **envelope)
    event = {
      "id" => SecureRandom.uuid,
      "timestamp" => Time.now.utc.iso8601,
      "parentId" => nil,
      "type" => type,
      "data" => data,
    }
    envelope.each { |key, value| event[key.to_s] = value }
    write("jsonrpc" => "2.0", "method" => "session.event",
          "params" => { "sessionId" => session_id, "event" => event })
  end

  # Sends a server-to-client request and returns the SDK's response message.
  def call(method, params, timeout: 5)
    id = @lock.synchronize { "server-#{@next_id += 1}" }
    write("jsonrpc" => "2.0", "id" => id, "method" => method, "params" => params)
    deadline = Time.now + timeout
    @lock.synchronize do
      loop do
        return @responses.delete(id) if @responses.key?(id)

        remaining = deadline - Time.now
        raise "timed out waiting for the response to #{method}" if remaining <= 0

        @cond.wait(@lock, remaining)
      end
    end
  end

  def close
    begin
      @socket&.close
    rescue IOError
      # already closed
    end
    @server.close
    @thread.join(2)
  end

  private

  def serve
    @socket = @server.accept
    loop do
      message = read_message
      break unless message

      dispatch(message)
    end
  rescue IOError, SystemCallError
    # connection closed
  end

  def dispatch(message)
    if message.key?("method") && message.key?("id")
      handler = @lock.synchronize do
        @requests << message
        @cond.broadcast
        @handlers.fetch(message["method"], ->(_p) { {} })
      end
      Thread.new { respond(message, handler) }
    elsif message.key?("id")
      @lock.synchronize do
        @responses[message["id"]] = message
        @cond.broadcast
      end
    end
  end

  def respond(message, handler)
    result = handler.call(message["params"] || {})
    if result.is_a?(RpcError)
      write("jsonrpc" => "2.0", "id" => message["id"], "error" => { "code" => result.code, "message" => result.message })
    else
      write("jsonrpc" => "2.0", "id" => message["id"], "result" => result)
    end
  rescue IOError, SystemCallError
    # connection closed
  end

  def write(message)
    body = JSON.generate(message)
    @write_lock.synchronize do
      @socket.write("Content-Length: #{body.bytesize}\r\n\r\n#{body}")
      @socket.flush
    end
  end

  def read_message
    header = @socket.gets
    return nil if header.nil?

    length = header.split(":", 2)[1].to_i
    @socket.gets
    JSON.parse(@socket.read(length))
  end
end

# Base class: a connected client against a fresh FakeCli for every test.
class FakeCliTest < Minitest::Test
  def setup
    @cli = FakeCli.new
    @client = Copilot::CopilotClient.new(cli_url: "127.0.0.1:#{@cli.port}")
    @client.start
  end

  def teardown
    # Closing the fake first ends the SDK's reader thread, so the client stops at once.
    @cli.close
    @client.force_stop
  end

  # Asserts that no request of +method+ arrives within +wait+ seconds.
  def refute_request(method, wait: 0.4)
    sleep(wait)
    assert_empty @cli.requests(method), "expected no #{method} request"
  end
end
