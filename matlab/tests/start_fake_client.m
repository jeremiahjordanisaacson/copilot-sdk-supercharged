function client = start_fake_client(fake)
%start_fake_client  A started copilot.CopilotClient connected to a FakeCli.
    client = copilot.CopilotClient();
    client.start(fake.transport());
end
