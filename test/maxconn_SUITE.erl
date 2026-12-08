-module(maxconn_SUITE).

-include("testsuite.hrl").
-include_lib("kernel/include/file.hrl").

-compile(nowarn_export_all).
-compile(export_all).

all() ->
    [
     max_connections,
     max_connections_after_reconfig,
     max_connections_reject_under_load
    ].

groups() ->
    [
    ].

%%====================================================================
init_per_suite(Config) ->
    Id    = "testsuite-server",
    YConf = filename:join(?tempdir(?MODULE), "yaws.conf"),
    application:load(yaws),
    application:set_env(yaws, id,   Id),
    application:set_env(yaws, conf, YConf),
    ok = yaws:start(),
    [{yaws_id, Id}, {yaws_config, YConf} | Config].

end_per_suite(_Config) ->
    ok = application:stop(yaws),
    ok = application:unload(yaws),
    ok.

init_per_group(_Group, Config) ->
    Config.

end_per_group(_Group, _Config) ->
    ok.

init_per_testcase(_Test, Config) ->
    Config.

end_per_testcase(_Test, _Config) ->
    ok.

%%====================================================================
max_connections(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url  = testsuite:make_url(http, "127.0.0.1", Port, "/"),
    ConnHdr = {"Connection", "close"},

    ?assertMatch({ok, {{_,204,_}, _, _}}, testsuite:http_get(Url, [ConnHdr])),

    {ok, Sock1} = gen_tcp:connect("127.0.0.1", Port, []),
    ?assertMatch({ok, {{_,204,_}, _, _}}, testsuite:http_get(Url, [ConnHdr])),

    {ok, Sock2} = gen_tcp:connect("127.0.0.1", Port, []),
    {ok, Sock3} = gen_tcp:connect("127.0.0.1", Port, [{active, once}]),
    Res = receive
              {tcp_closed, Sock3} -> ok
          after
              1000 -> {error, timeout}
          end,
    ?assertEqual(Res, ok),

    ?assertEqual(ok, gen_tcp:close(Sock1)),
    ?assertMatch({ok, {{_,204,_}, _, _}}, testsuite:http_get(Url, [ConnHdr])),

    ?assertEqual(ok, gen_tcp:close(Sock2)),
    ?assertMatch({ok, {{_,204,_}, _, _}}, testsuite:http_get(Url, [ConnHdr])),
    ok.

%% Reconfiguring a running server (here a soft setconf, i.e. update_sconf)
%% must not leak connections. Two sequential requests leave a
%% reused acceptor as the current one (Last), which is the one stop_ready/2
%% has to terminate on reconfiguration. If it survives as an unlinked
%% acceptor, the connection it serves afterwards is never decremented and,
%% with max_connections = 2, the server refuses all connections after a few
%% reconfigurations.
max_connections_after_reconfig(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url  = testsuite:make_url(http, "127.0.0.1", Port, "/"),
    ConnHdr = {"Connection", "close"},
    {ok, GC, Groups0} = yaws_api:getconf(),

    lists:foreach(
      fun(I) ->
              ?assertMatch({ok, {{_,204,_}, _, _}},
                           testsuite:http_get(Url, [ConnHdr])),
              ?assertMatch({ok, {{_,204,_}, _, _}},
                           testsuite:http_get(Url, [ConnHdr])),
              %% A changed opaque value is enough for a soft reconfiguration
              %% (update_sconf) of the running server.
              Groups = [[SC#sconf{opaque = [{reconfig, I}]} || SC <- G]
                        || G <- Groups0],
              ?assertEqual(ok, yaws_api:setconf(GC, Groups))
      end, lists:seq(1, 10)),

    ?assertEqual(ok, wait_for_connections(Port, 0, 50)),
    ?assertMatch({ok, {{_,204,_}, _, _}}, testsuite:http_get(Url, [ConnHdr])),

    ?assertEqual(ok, yaws_api:setconf(GC, Groups0)),
    ok.

%% When max_connections is reached, yaws_server closes the accepted socket
%% while the acceptor reads from it. The read then returns {error, closed}
%% or, if the close lands during the read, {error, einval}. Neither must be
%% logged as an unhandled reply. The window is small, so flood the server.
max_connections_reject_under_load(Config) ->
    Port = testsuite:get_yaws_port(1, Config),

    %% Use up both allowed connections, so every other one is rejected.
    {ok, _} = gen_tcp:connect("127.0.0.1", Port, []),
    {ok, _} = gen_tcp:connect("127.0.0.1", Port, []),
    ?assertEqual(ok, wait_for_connections(Port, 2, 50)),

    ok = logger:add_handler(?FUNCTION_NAME, ?MODULE, #{config => self()}),
    Client = fun() ->
                     {ok, S} = gen_tcp:connect("127.0.0.1", Port,
                                               [{active, false}]),
                     gen_tcp:send(S, "GET / HTTP/1.1\r\nHost: x\r\n\r\n"),
                     gen_tcp:recv(S, 0, 2000),
                     gen_tcp:close(S)
             end,
    %% Run 100 clients in parallel, each opening 200 connections.
    Worker  = fun() -> [Client() || _ <- lists:seq(1, 200)] end,
    Workers = [spawn_monitor(Worker) || _ <- lists:seq(1, 100)],

    %% Wait for all of them to finish.
    WaitFor = fun({_Pid, Ref}) ->
                      receive {'DOWN', Ref, process, _, _} -> ok end
              end,
    lists:foreach(WaitFor, Workers),
    timer:sleep(500),
    ok = logger:remove_handler(?FUNCTION_NAME),

    receive {unhandled_reply, Err} -> ct:fail({unhandled_reply, Err})
    after 0 -> ok
    end.

%% logger handler callback: report "Unhandled reply" errors to the test.
log(#{msg := {report, #{format := "Unhandled reply" ++ _, args := Args}}},
    #{config := Pid}) ->
    Pid ! {unhandled_reply, Args};
log(_Event, _Config) ->
    ok.

wait_for_connections(Port, Expected, 0) ->
    {error, {connections, current_connections(Port), expected, Expected}};
wait_for_connections(Port, Expected, Retries) ->
    case current_connections(Port) of
        Expected -> ok;
        _ ->
            timer:sleep(100),
            wait_for_connections(Port, Expected, Retries - 1)
    end.

current_connections(Port) ->
    {_, Stats} = yaws_server:stats(),
    hd([Conns || {_, P, Conns, _, _} <- Stats, P == Port]).
