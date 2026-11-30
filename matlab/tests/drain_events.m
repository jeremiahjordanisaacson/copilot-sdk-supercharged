function drain_events(client)
%drain_events  Dispatch every message the fake CLI has queued.
    while client.processEvents(0) > 0
    end
end
