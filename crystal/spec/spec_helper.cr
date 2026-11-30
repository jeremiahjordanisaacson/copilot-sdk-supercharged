# Copyright (c) Microsoft Corporation. All rights reserved.

require "spec"
require "../src/copilot_sdk"

# Shared test helpers for Crystal specs.

# Create a pair of connected IO pipes for testing JSON-RPC communication.
def create_pipe_pair : Tuple(IO, IO)
  reader, writer = IO.pipe
  {reader, writer}
end

# Build a JSON-RPC message with Content-Length framing.
def frame_message(body : String) : String
  "Content-Length: #{body.bytesize}\r\n\r\n#{body}"
end

# Build a JSON-RPC response message.
def json_rpc_response(id : String, result : String) : String
  body = %Q({"jsonrpc":"2.0","id":"#{id}","result":#{result}})
  frame_message(body)
end

# Build a JSON-RPC error response.
def json_rpc_error(id : String, code : Int32, message : String) : String
  body = %Q({"jsonrpc":"2.0","id":"#{id}","error":{"code":#{code},"message":"#{message}"}})
  frame_message(body)
end

# Build a JSON-RPC notification.
def json_rpc_notification(method : String, params : String) : String
  body = %Q({"jsonrpc":"2.0","method":"#{method}","params":#{params}})
  frame_message(body)
end

# A scripted stand-in for the Copilot CLI: a local TCP server (connect with
# `cli_url: fake.url`) speaking Content-Length framed JSON-RPC. It records every
# message the client sends and answers each request with the responder's
# result, or a default one when the responder returns nil. A responder result
# of `{"__error": {...}}` is sent as a JSON-RPC error.
class FakeCli
  getter messages = [] of JSON::Any
  @server : TCPServer
  @socket : TCPSocket? = nil
  @write_mutex = Mutex.new
  @next_id = 0
  @responder : Proc(String, JSON::Any, JSON::Any?)

  def initialize(&responder : String, JSON::Any -> JSON::Any?)
    @responder = responder
    @server = TCPServer.new("127.0.0.1", 0)
    spawn { serve }
  end

  def url : String
    "127.0.0.1:#{@server.local_address.port}"
  end

  # Default results: `ping` reports protocol 4, `session.create` /
  # `session.resume` echo the requested session ID (or `s1`), and everything
  # else succeeds.
  def self.default_result(method : String, params : JSON::Any) : JSON::Any
    case method
    when "ping"
      JSON.parse(%({"message":"pong","protocolVersion":4}))
    when "session.create", "session.resume"
      JSON::Any.new({"sessionId" => params["sessionId"]? || JSON::Any.new("s1")})
    else
      JSON::Any.new({"success" => JSON::Any.new(true)})
    end
  end

  # Sends a notification to the client.
  def notify(method : String, params : JSON::Any) : Nil
    write({"jsonrpc" => JSON::Any.new("2.0"), "method" => JSON::Any.new(method), "params" => params})
  end

  # Sends a `session.event` notification; `data` is a JSON object literal.
  def event(session_id : String, type : String, data : String, occurred_at : String? = nil) : Nil
    event = {"type" => JSON::Any.new(type), "data" => JSON.parse(data), "id" => JSON::Any.new("e-#{type}")}
    event["occurredAt"] = JSON::Any.new(occurred_at) if occurred_at
    notify("session.event", JSON::Any.new({
      "sessionId" => JSON::Any.new(session_id),
      "event"     => JSON::Any.new(event),
    }))
  end

  # Sends a server-to-client request and waits for the client's response.
  def request(method : String, params : String) : JSON::Any
    @next_id += 1
    id = "srv-#{@next_id}"
    write({
      "jsonrpc" => JSON::Any.new("2.0"),
      "id"      => JSON::Any.new(id),
      "method"  => JSON::Any.new(method),
      "params"  => JSON.parse(params),
    })
    wait_for { @messages.find { |m| m["id"]?.try(&.as_s?) == id && m["method"]?.nil? } }
  end

  # The requests and notifications the client sent with `method`.
  def calls(method : String) : Array(JSON::Any)
    @messages.select { |m| m["method"]?.try(&.as_s?) == method }
  end

  # The params of the first `method` call.
  def params_of(method : String) : JSON::Any
    wait_for_calls(method).first["params"]
  end

  # Waits until the client sent at least `count` `method` calls.
  def wait_for_calls(method : String, count : Int32 = 1) : Array(JSON::Any)
    wait_for do
      found = calls(method)
      found.size >= count ? found : nil
    end
  end

  def wait_for(timeout : Time::Span = 10.seconds, &)
    attempts = (timeout.total_milliseconds / 5).to_i
    attempts.times do
      if value = yield
        return value
      end
      sleep 5.milliseconds
    end
    raise "timed out waiting for the client"
  end

  def close : Nil
    @socket.try &.close rescue nil
    @server.close rescue nil
  end

  private def serve : Nil
    socket = @server.accept
    @socket = socket
    while message = read_message(socket)
      @messages << message
      method = message["method"]?.try(&.as_s?)
      next unless method && message["id"]?
      params = message["params"]? || JSON::Any.new(nil)
      reply = @responder.call(method, params) || FakeCli.default_result(method, params)
      if error = reply.as_h?.try(&.["__error"]?)
        write({"jsonrpc" => JSON::Any.new("2.0"), "id" => message["id"], "error" => error})
      else
        write({"jsonrpc" => JSON::Any.new("2.0"), "id" => message["id"], "result" => reply})
      end
    end
  rescue IO::Error
  end

  private def write(message : Hash(String, JSON::Any)) : Nil
    socket = @socket || raise "the client is not connected"
    body = message.to_json
    @write_mutex.synchronize do
      socket << "Content-Length: " << body.bytesize << "\r\n\r\n" << body
      socket.flush
    end
  end

  private def read_message(io : IO) : JSON::Any?
    length = nil
    while line = io.gets
      line = line.chomp
      break if line.empty?
      length = line.split(":", 2)[1].strip.to_i if line.starts_with?("Content-Length:")
    end
    return nil unless length
    JSON.parse(io.read_string(length))
  end
end
