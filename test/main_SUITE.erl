-module(main_SUITE).

-include("testsuite.hrl").
-include_lib("kernel/include/file.hrl").

-compile(nowarn_export_all).
-compile(export_all).

all() ->
    [
     http_options,
     options_asterisk_methods,
     method_not_allowed,
     query_fixed_length,
     query_chunked,
     query_content_type,
     query_appmod_discovery,
     query_page_config,
     query_page_discovery,
     query_page_methods,
     query_page_authorization,
     patch_appmod,
     http_head,
     slow_get,
     appmod,
     dispatchmod,
     chunked_response,
     small_post,
     large_post,
     small_chunked_post,
     large_chunked_post,
     flush_small_post,
     flush_large_post,
     flush_chunked_post,
     post_multi_different_content_length,
     post_multi_same_content_length,
     post_bogus_transfer_encoding,
     post_bad_order_transfer_encoding,
     post_content_length_transfer_encoding,
     flush_small_get,
     flush_large_get,
     flush_chunked_get,
     te_trailer_and_extensions,
     expires,
     reentrant,
     cgi_redirect,
     cgi_bad_env,
     cgi_sanitize,
     php_handler,
     arg_rewrite_rewrite,
     arg_rewrite_redirect,
     arg_rewrite_response,
     shaper,
     sslaccept_timeout,
     ssl_multipart_post,
     throw_appmod,
     too_many_headers,
     index_files,
     embedded_id_dir,
     chained_appmods,
     appmod_with_yssi,
     appmod_with_yssi_strip_undefined_bindings,
     appmod_strip_undefined_bindings,
     cache_appmod,
     multi_forwarded_for,
     log_rotation,
     exhtml,
     accept_ranges,
     status_and_content_length,
     content_length_values,
     encoded_url,
     encoded_url_no_docroot_escape,
     header_order,
     extra_response_headers
    ].

groups() ->
    [
    ].

%%====================================================================
init_per_suite(Config) ->
    ok = prepare_docroots(),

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
http_options(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    AllowRes = "GET, HEAD, OPTIONS, PUT, POST, DELETE",

    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {options, "*", "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)}]
                  )),
    {ok, {{_,200,_}, Hdrs, <<>>}} = testsuite:receive_http_response(Sock),

    ?assertEqual("0", proplists:get_value("content-length", Hdrs)),
    ?assertEqual(AllowRes, proplists:get_value("allow", Hdrs)),
    ?assert(proplists:is_defined("server", Hdrs)),
    ?assert(proplists:is_defined("date", Hdrs)),
    ?assertEqual(ok, gen_tcp:close(Sock)),
    ok.

options_asterisk_methods(Config) ->
    %% Custom configured methods are returned for OPTIONS *
    Port1 = testsuite:get_yaws_port(9, Config),
    {ok, Sock1} = gen_tcp:connect("127.0.0.1", Port1, [binary, {active, false}]),
    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock1, {options, "*", "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port1)}]
                  )),
    {ok, {{_,200,_}, Hdrs1, <<>>}} = testsuite:receive_http_response(Sock1),

    AllowRes = "GET, HEAD, POST, PUT, DELETE, CONNECT, OPTIONS, TRACE, PATCH, QUERY",
    ?assertEqual("0", proplists:get_value("content-length", Hdrs1)),
    ?assertEqual(AllowRes, proplists:get_value("allow", Hdrs1)),
    ?assert(proplists:is_defined("server", Hdrs1)),
    ?assert(proplists:is_defined("date", Hdrs1)),
    ?assertEqual(ok, gen_tcp:close(Sock1)),

    Port2 = testsuite:get_yaws_port(10, Config),
    {ok, Sock2} = gen_tcp:connect("127.0.0.1", Port2, [binary, {active, false}]),
    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock2, {options, "*", "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port2)}]
                  )),
    {ok, {{_,400,_}, Hdrs2, _}} = testsuite:receive_http_response(Sock2),
    ?assert(not proplists:is_defined("allow", Hdrs2)),
    ?assert(proplists:is_defined("server", Hdrs2)),
    ?assert(proplists:is_defined("date", Hdrs2)),
    ?assertEqual(ok, gen_tcp:close(Sock2)),

    ok.

method_not_allowed(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Headers = [{"Host", "127.0.0.1:" ++ integer_to_list(Port)}],
    Resources = [{"/hello.txt", "GET, HEAD, OPTIONS"},
                 {"/exhtml.yaws", "GET, POST, HEAD, OPTIONS"}],
    lists:foreach(
      fun({Path, Allow}) ->
              {ok, Sock} = gen_tcp:connect("127.0.0.1", Port,
                                           [binary, {active, false}]),
              try
                  ok = testsuite:send_http_request(Sock,
                                                  {patch, Path, "HTTP/1.1"},
                                                  Headers),
                  {ok, {{_,405,_}, Hdrs, Body}} =
                      testsuite:receive_http_response(patch, Sock, 5000),
                  ?assertEqual(Allow, proplists:get_value("allow", Hdrs)),
                  ?assertEqual("close", proplists:get_value("connection", Hdrs)),
                  MethodsMsg = list_to_binary("This resource allows " ++ Allow),
                  ?assertMatch({_, _}, binary:match(Body, MethodsMsg)),
                  ?assertEqual({error, closed}, gen_tcp:recv(Sock, 0, 5000))
              after
                  gen_tcp:close(Sock)
              end
      end, Resources).

query_fixed_length(Config) ->
    with_query_socket(
      Config,
      fun(Sock, Host) ->
              Small = <<0, 255, 128, 13, 10>>,
              Type = "Application/Octet-Stream; token=value; note=\"a,b;\\\"c\\\\d\"",
              ok = testsuite:send_http_request(
                     Sock, "QUERY /query?view=weekly HTTP/1.1",
                     [Host, {"Content-Type", Type}], Small),
              expect_query_response(Sock, 'QUERY', Type, [], Small),

              Large = <<Small/binary, Small/binary, Small/binary, 0, 255>>,
              ok = testsuite:send_http_headers(
                     Sock, "QUERY /query?view=weekly HTTP/1.1",
                     [Host, {"Content-Type", Type}, {"Expect", "100-continue"},
                      {"Content-Length", integer_to_list(byte_size(Large))}]),
              {ok, {{_,100,_}, _}} = testsuite:receive_http_headers(Sock),
              ok = gen_tcp:send(Sock, Large),
              expect_query_response(Sock, 'QUERY', Type, [8, 8], Large),

              lists:foreach(
                fun(Method) ->
                        ok = testsuite:send_http_request(
                               Sock, [Method, " /query?view=weekly HTTP/1.1"],
                               [Host], Small),
                        expect_query_response(Sock, Method, undefined, [], Small)
                end, ["query", "Query"]),
              expect_query_keepalive(Sock, Host)
      end).

query_chunked(Config) ->
    with_query_socket(
      Config,
      fun(Sock, Host) ->
              Type = "application/octet-stream",
              First = <<128, 0, 13, 10>>,
              Second = <<0, 255, 128, 13, 10, 1, 2, 3, 4, 5, 6, 7, 8>>,
              ok = testsuite:send_http_headers(
                     Sock, "QUERY /query?view=weekly HTTP/1.1",
                     [Host, {"Content-Type", Type}, {"Transfer-Encoding", "chunked"}]),
              ok = gen_tcp:send(Sock, [<<"4\r\n">>, First, <<"\r\nD\r\n">>, Second,
                                       <<"\r\n0\r\n\r\n">>]),
              expect_query_response(Sock, 'QUERY', Type, [4, 8, 5],
                                    <<First/binary, Second/binary>>),
              expect_query_keepalive(Sock, Host)
      end).

query_content_type(Config) ->
    with_query_socket(
      Config,
      fun(Sock, Host) ->
              ok = testsuite:send_http_request(
                     Sock, "QUERY /query/dispatch-probe HTTP/1.1",
                     [Host, {"Content-Type", "application/octet-stream"}]),
              {ok, {{_,204,_}, _, <<>>}} = testsuite:receive_http_response(unknown, Sock, 5000)
      end),
    Invalid = [[], [{"Content-Type", ""}],
               [{"Content-Type", "text/plain"}, {"cOnTeNt-TyPe", "text/plain"}],
               [{"Content-Type", "text"}], [{"Content-Type", "text /plain"}],
               [{"Content-Type", "text/plain, application/json"}],
               [{"Content-Type", "text/plain; charset"}],
               [{"Content-Type", "text/plain; charset =utf-8"}],
               [{"Content-Type", "text/plain; charset="}],
               [{"Content-Type", "text/plain; note=\"unclosed"}],
               [{"Content-Type", "text/plain; note=\"ok\"extra"}]],
    lists:foreach(
      fun(Fields) ->
              with_query_socket(
                Config,
                fun(Sock, Host) ->
                        ok = testsuite:send_http_headers(
                               Sock, "QUERY /query/dispatch-probe HTTP/1.1",
                               [Host, {"Expect", "100-continue"}, {"Content-Length", "4"} | Fields]),
                        expect_query_rejection(Sock, [closed])
                end)
      end, Invalid),
    with_query_socket(
      Config,
      fun(Sock, {"Host", Host}) ->
              Body = ["GET /hello.txt HTTP/1.1\r\nHost: ", Host, "\r\n\r\n"],
              ok = gen_tcp:send(Sock, ["QUERY /query HTTP/1.1\r\nHost: ", Host,
                                       "\r\nContent-Length: ", integer_to_list(iolist_size(Body)),
                                       "\r\n\r\n", Body]),
              expect_query_rejection(Sock, [closed, econnreset])
      end).

query_appmod_discovery(Config) ->
    with_query_socket(
      Config,
      fun(Sock, Host) ->
              Type = "application/octet-stream",
              ok = testsuite:send_http_headers(Sock, {options, "/query", "HTTP/1.1"}, [Host]),
              {ok, {{_,200,_}, Options, <<>>}} =
                  testsuite:receive_http_response(unknown, Sock, 5000),
              ?assertEqual("OPTIONS, QUERY", proplists:get_value("allow", Options)),
              ?assertEqual(Type, proplists:get_value("accept-query", Options)),
              ok = testsuite:send_http_request(
                     Sock, "QUERY /query HTTP/1.1", [Host, {"Content-Type", "text/plain"}], <<"?">>),
              {ok, {{_,415,_}, Unsupported, <<>>}} =
                  testsuite:receive_http_response(unknown, Sock, 5000),
              ?assertEqual(Type, proplists:get_value("accept-query", Unsupported)),
              ok = testsuite:send_http_request(
                     Sock, "QUERY /query HTTP/1.1", [Host, {"Content-Type", Type}], <<"!">>),
              {ok, {{_,422,_}, _, <<>>}} = testsuite:receive_http_response(unknown, Sock, 5000),
              expect_query_keepalive(Sock, Host)
      end).

query_page_config(Config) ->
    Path = "/reports.yaws",
    Type = "application/json",
    Resources = [{Path, [Type]}],
    Docroot = filename:join(?data_srcdir(?MODULE), "www"),
    GC = yaws:create_gconf([], "query-page-config"),
    SC = yaws:create_sconf(Docroot, [{query_resources, Resources}]),
    ?assertEqual(Resources, yaws:sconf_query_resources(SC)),
    ?assertMatch({ok, _, [[_]]}, yaws_config:validate_cs(GC, [SC])),
    Default = yaws:sconf_query_resources(SC, []),
    ?assertNot(yaws_config:eq_sconfs(SC, Default)),
    Invalid = [{[{Path, []}], ["query_resource = /reports.yaws\n"]},
               {[{Path, ["application/*"]}], ["query_resource = /reports.yaws application/*\n"]},
               {[{Path, ["noslash"]}], ["query_resource = /reports.yaws noslash\n"]},
               {[{Path, ["1example/json"]}], ["query_resource = /reports.yaws 1example/json\n"]},
               {[{Path, ["application/json; charset=UTF-8"]}],
                ["query_resource = /reports.yaws \"application/json; charset=UTF-8\"\n"]},
               {[{Path ++ "?view=weekly", [Type]}],
                ["query_resource = /reports.yaws?view=weekly application/json\n"]},
               {Resources ++ Resources, ["query_resource = /reports.yaws application/json\n",
                                          "query_resource = /reports.yaws text/plain\n"]}],
    ConfigFile = filename:join(?config(priv_dir, Config), "query-resource.conf"),
    lists:foreach(
      fun({Embedded, Directives}) ->
              ?assertMatch({error, _}, yaws_config:validate_cs(
                                        GC, [yaws:sconf_query_resources(SC, Embedded)])),
              ok = file:write_file(ConfigFile,
                                   ["<server localhost>\nport = 8000\ndocroot = \"",
                                    Docroot, "\"\n", Directives, "</server>\n"]),
              Env = #env{conf = {file, ConfigFile}, id = "query-page-config", debug = false},
              {error, Message} = yaws_config:load(Env),
              ?assert(string:str(Message, "query_resource") > 0)
      end, Invalid).

query_page_discovery(Config) ->
    with_query_socket(
      Config,
      fun(Sock, Host) ->
              lists:foreach(
                fun({Target, TargetHost, Allow, Accept}) ->
                        {ok, {{_,200,_}, Headers, <<>>}} =
                            query_page_request(Sock, TargetHost, "OPTIONS", Target, [], <<>>),
                        ?assertEqual(Allow, proplists:get_value("allow", Headers)),
                        ?assertEqual(Accept, proplists:get_value("accept-query", Headers))
                end,
                [{"/reports.yaws?view=weekly", Host, query_page_allow(), query_page_types()},
                 {"/query-page-alias", Host, query_page_allow(), query_page_types()},
                 {"/reports.yaws/extra", Host, "GET, POST, HEAD, OPTIONS", undefined},
                 {"/reports.yaws", {"Host", "query-disabled.localhost"},
                  "GET, POST, HEAD, OPTIONS", undefined},
                 {"/hello.txt", Host, "GET, HEAD, OPTIONS", undefined}])
      end).

query_page_methods(Config) ->
    with_query_socket(
      Config,
      fun(Sock, Host) ->
              Type = "aPpLiCaTiOn/JsOn; charset=UTF-8; x=\"a;b\"",
              Bytes = <<"{\"view\":\"weekly\"}">>,
              {ok, {{_,200,_}, _, Payload}} =
                  query_page_request(Sock, Host, "QUERY", "/query-page-alias",
                                     [{"Content-Type", Type}], Bytes),
              ?assertEqual({Type, "view=weekly", [8, 8], Bytes}, binary_to_term(Payload, [safe])),
              SecondType = "application/vnd.example+json",
              {ok, {{_,200,_}, _, SecondPayload}} =
                  query_page_request(Sock, Host, "QUERY", "/reports.yaws",
                                     [{"Content-Type", SecondType}], <<"{}">>),
              ?assertEqual({SecondType, undefined, [], <<"{}">>},
                           binary_to_term(SecondPayload, [safe])),
              expect_query_keepalive(Sock, Host),
              ok = gen_tcp:send(Sock, ["QUERY /reports.yaws HTTP/1.1\r\nHost: ", element(2, Host),
                                       "\r\nContent-Type: text/plain\r\nContent-Length: 20\r\n\r\n",
                                       "12345678"]),
              {ok, {{_,415,_}, Rejection, _}} = testsuite:receive_http_response(unknown, Sock, 5000),
              ?assertEqual(query_page_types(), proplists:get_value("accept-query", Rejection)),
              ?assertEqual("close", proplists:get_value("connection", Rejection)),
              ?assertEqual({error, closed}, gen_tcp:recv(Sock, 0, 5000))
      end),
    lists:foreach(
      fun({Method, Target, OtherHost, Allow}) ->
              with_query_socket(
                Config,
                fun(Sock, Host) ->
                        TargetHost = case OtherHost of undefined -> Host; _ -> OtherHost end,
                        {ok, {{_,405,_}, Rejection, _}} =
                            query_page_request(Sock, TargetHost, Method, Target,
                                               [{"Content-Type", "application/json"}], <<"{}">>),
                        ?assertEqual(Allow, proplists:get_value("allow", Rejection)),
                        ?assertNot(proplists:is_defined("accept-query", Rejection))
                end)
      end, [{"QUERY", "/exhtml.yaws", undefined, "GET, POST, HEAD, OPTIONS"},
            {"QUERY", "/reports.yaws?redispatch", undefined, "GET, POST, HEAD, OPTIONS"},
            {"QUERY", "/reports.yaws/extra", undefined, "GET, POST, HEAD, OPTIONS"},
            {"QUERY", "/reports.yaws", {"Host", "query-disabled.localhost"}, "GET, POST, HEAD, OPTIONS"},
            {"QUERY", "/hello.txt", undefined, "GET, HEAD, OPTIONS"},
            {"PATCH", "/reports.yaws", undefined, query_page_allow()}]).

query_page_authorization(Config) ->
    lists:foreach(
      fun(Method) ->
              with_query_socket(
                Config,
                fun(Sock, Host) ->
                        {ok, {{_,401,_}, Headers, _}} =
                            query_page_request(Sock, Host, Method, "/secure-query/reports.yaws",
                                               [{"Content-Type", "text/plain"}], <<>>),
                        ?assertNot(proplists:is_defined("accept-query", Headers))
                end)
      end, ["OPTIONS", "QUERY"]),
    with_query_socket(
      Config,
      fun(Sock, Host) ->
              {ok, {{_,200,_}, Headers, <<>>}} =
                  query_page_request(Sock, Host, "OPTIONS", "/secure-query/reports.yaws",
                                     [{"Authorization", "Basic Zm9vOmJhcg=="}], <<>>),
              ?assertEqual(query_page_allow(), proplists:get_value("allow", Headers)),
              ?assertEqual("application/json", proplists:get_value("accept-query", Headers)),
              {ok, {{_,200,_}, _, Payload}} =
                  query_page_request(Sock, Host, "QUERY", "/secure-query/reports.yaws",
                                     [{"Authorization", "Basic Zm9vOmJhcg=="},
                                      {"Content-Type", "application/json"}], <<"{}">>),
              ?assertEqual({"application/json", undefined, [], <<"{}">>},
                           binary_to_term(Payload, [safe]))
      end).

query_page_request(Sock, Host, Method, Target, Headers, Body) ->
    Request = Method ++ " " ++ Target ++ " HTTP/1.1",
    ok = testsuite:send_http_request(Sock, Request, [Host | Headers], Body),
    testsuite:receive_http_response(unknown, Sock, 5000).

patch_appmod(Config) ->
    Source = filename:join([?top_srcdir, "examples", "src", "patch_counter.erl"]),
    Include = filename:join(?top_srcdir, "include"),
    {ok, patch_counter, Binary} = compile:file(Source, [binary, {i, Include}]),
    {module, patch_counter} = code:load_binary(patch_counter, Source, Binary),
    try
        Port = testsuite:get_yaws_port(12, Config),
        Type = "application/vnd.example.counter-patch",
        with_patch_socket(Port, fun patch_appmod_requests/3, Type),
        with_patch_socket(Port, fun patch_unsupported_media/3, Type)
    after
        case whereis(patch_counter) of
            undefined -> ok;
            Pid -> gen_server:stop(Pid)
        end,
        code:delete(patch_counter),
        code:purge(patch_counter)
    end.

with_patch_socket(Port, Test, Type) ->
    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    try Test(Sock, {"Host", "localhost:" ++ integer_to_list(Port)}, Type)
    after gen_tcp:close(Sock)
    end.

patch_appmod_requests(Sock, Host, Type) ->
    ok = testsuite:send_http_request(Sock, {options, "/counter", "HTTP/1.1"}, [Host]),
    {ok, {{_,200,_}, Options, <<>>}} = testsuite:receive_http_response(unknown, Sock, 5000),
    ?assertEqual("GET, HEAD, OPTIONS, PATCH", proplists:get_value("allow", Options)),
    ?assertEqual(Type, proplists:get_value("accept-patch", Options)),
    InitialTag = patch_counter_value(Sock, Host, <<"0\n">>),
    ?assertEqual("\"0\"", InitialTag),
    ok = testsuite:send_http_request(Sock, {head, "/counter", "HTTP/1.1"}, [Host]),
    {ok, {{_,200,_}, Head, <<>>}} = testsuite:receive_http_response(head, Sock, 5000),
    ?assertEqual(InitialTag, proplists:get_value("etag", Head)),

    Body = <<"set 10\nadd 2\n">>,
    Match = {"If-Match", InitialTag},
    {ok, {{_,428,_}, Required, <<>>}} = patch_counter_request(Sock, [Host], Type, Body),
    ?assertEqual("no-store", proplists:get_value("cache-control", Required)),
    ?assertMatch({ok, {{_,412,_}, _, <<>>}},
                 patch_counter_request(Sock, [Host, {"If-Match", "W/" ++ InitialTag}], Type, Body)),

    TagList = {"If-Match", "\"other,tag\", " ++ InitialTag},
    ok = testsuite:send_http_request(Sock, "PATCH /counter HTTP/1.1", [Host, TagList], {Type, Body}),
    {ok, {{_,204,_}, Patched}} = testsuite:receive_http_headers(Sock),
    UpdatedTag = patch_counter_value(Sock, Host, <<"12\n">>),
    ?assertNotEqual(InitialTag, UpdatedTag),
    ?assertEqual(UpdatedTag, proplists:get_value("etag", Patched)),

    ?assertMatch({ok, {{_,412,_}, _, <<>>}},
                 patch_counter_request(Sock, [Host, Match], Type, Body)),
    Chunked = {chunks, <<"6\r\nadd 5\n\r\n7\r\nset -1\n\r\n0\r\n\r\n">>},
    ?assertMatch({ok, {{_,422,_}, _, <<>>}},
                 patch_counter_request(Sock, [Host, {"If-Match", UpdatedTag}], Type, Chunked)),
    ?assertEqual(UpdatedTag, patch_counter_value(Sock, Host, <<"12\n">>)).

patch_unsupported_media(Sock, Host, Type) ->
    {ok, {{_,415,_}, Headers, <<>>}} =
        patch_counter_request(Sock, [Host, {"If-Match", "*"}], "text/plain", <<"set 10\nadd 2\n">>),
    ?assertEqual(Type, proplists:get_value("accept-patch", Headers)),
    ?assertEqual("close", proplists:get_value("connection", Headers)).

patch_counter_request(Sock, Headers, Type, Body) ->
    ok = testsuite:send_http_request(Sock, "PATCH /counter HTTP/1.1", Headers, {Type, Body}),
    testsuite:receive_http_response(patch, Sock, 5000).

patch_counter_value(Sock, Host, ExpectedBody) ->
    ok = testsuite:send_http_request(Sock, {get, "/counter", "HTTP/1.1"}, [Host]),
    {ok, {{_,200,_}, Headers, ExpectedBody}} = testsuite:receive_http_response(get, Sock, 5000),
    proplists:get_value("etag", Headers).

query_page_types() -> "application/json, application/vnd.example+json".

query_page_allow() -> "GET, POST, HEAD, OPTIONS, QUERY".

with_query_socket(Config, Test) ->
    Port = testsuite:get_yaws_port(11, Config),
    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    try Test(Sock, {"Host", "localhost:" ++ integer_to_list(Port)})
    after gen_tcp:close(Sock)
    end.

expect_query_response(Sock, Method, Type, PartialSizes, Body) ->
    {ok, {{_,200,_}, _, Response}} = testsuite:receive_http_response(unknown, Sock, 5000),
    ?assertEqual({Method, {Method, Method}, Type, PartialSizes,
                  "view=weekly", [{"view", "weekly"}], Body},
                 binary_to_term(Response, [safe])).

expect_query_rejection(Sock, CloseReasons) ->
    {ok, {{_,400,_}, Headers, _}} = testsuite:receive_http_response(unknown, Sock, 5000),
    ?assertEqual("close", proplists:get_value("connection", Headers)),
    {error, Reason} = gen_tcp:recv(Sock, 0, 5000),
    ?assert(lists:member(Reason, CloseReasons)).

expect_query_keepalive(Sock, Host) ->
    ok = testsuite:send_http_headers(Sock, {get, "/hello.txt", "HTTP/1.1"}, [Host]),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(unknown, Sock, 5000)).

http_head(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url  = testsuite:make_url(http, "127.0.0.1", Port, "/"),

    ?assertMatch({ok, {{_,200,_}, _, <<>>}}, testsuite:http_req(head, Url)),
    ok.

slow_get(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Parent = self(),
    Pids = lists:map(fun(I) ->
                             spawn(fun() -> slow_client(I, Parent, Port) end)
                     end, lists:seq(1,100)),
    %% max 5 connectors at a time
    ?assertEqual(ok, allow_connects(Pids, 5)),
    ?assertEqual({ok, {100,0}}, collect_pids(Pids)),
    ok.

appmod(Config) ->
    Port1 = testsuite:get_yaws_port(2, Config),
    Port2 = testsuite:get_yaws_port(3, Config),
    Port3 = testsuite:get_yaws_port(1, Config),
    Url1  = testsuite:make_url(http, "127.0.0.1", Port1, "/"),
    Url2  = testsuite:make_url(http, "127.0.0.1", Port2, "/"),
    Url3  = testsuite:make_url(http, "127.0.0.1", Port2, "/icons/layout.gif"),
    Url4  = testsuite:make_url(http, "127.0.0.1", Port3, "/non_root_appmod"),

    {ok, {{_,200,_}, Hdrs1, _}} = testsuite:http_get(Url1),
    ?assertEqual("true", proplists:get_value("appmod-called", Hdrs1)),

    {ok, {{_,200,_}, Hdrs2, _}} = testsuite:http_get(Url2),
    ?assertEqual("true", proplists:get_value("appmod-called", Hdrs2)),

    {ok, {{_,200,_}, Hdrs3, _}} = testsuite:http_get(Url3),
    ?assertEqual(undefined, proplists:get_value("appmod-called", Hdrs3)),

    {ok, {{_,200,_}, Hdrs4, _}} = testsuite:http_get(Url4),
    ?assertEqual("true", proplists:get_value("appmod-called", Hdrs4)),
    ok.

dispatchmod(Config) ->
    Port = testsuite:get_yaws_port(6, Config),
    Url1 = testsuite:make_url(http, "127.0.0.1", Port, "/done"),
    Url2 = testsuite:make_url(http, "127.0.0.1", Port, "/closed"),
    Url3 = testsuite:make_url(http, "127.0.0.1", Port, "/index.yaws"),

    {ok, {{_,204,_}, Hdrs1, _}} = testsuite:http_get(Url1),
    ?assertEqual("true", proplists:get_value("x-dispatchmod", Hdrs1)),

    {ok, {{_,200,_}, Hdrs2, _}} = testsuite:http_get(Url2),
    ?assertEqual("true", proplists:get_value("x-dispatchmod", Hdrs2)),
    ?assertEqual("close", proplists:get_value("connection", Hdrs2)),

    {ok, {{_,200,_}, Hdrs3, _}} = testsuite:http_get(Url3),
    ?assertEqual(undefined, proplists:get_value("x-dispatchmod", Hdrs3)),
    ok.

chunked_response(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url1 = testsuite:make_url(http, "127.0.0.1", Port, "/streamtest/1"),
    Url2 = testsuite:make_url(http, "127.0.0.1", Port, "/streamtest/2"),
    Res1 = <<"this is an iolist">>,
    Res2 = <<"closing the socket">>,

    {ok, {{_,200,_}, Hdrs1, Res1}} = testsuite:http_get(Url1),
    ?assertEqual("chunked", proplists:get_value("transfer-encoding", Hdrs1)),

    ?assertMatch({ok, {{_,200,_}, _, Res2}}, testsuite:http_get(Url2)),
    ok.

small_post(Config) ->
    File = filename:join(?tempdir(?MODULE), "www/1000.txt"),
    {ok, FI}  = file:read_file_info(File),
    Sz = integer_to_list(FI#file_info.size),

    Port = testsuite:get_yaws_port(1, Config),
    Url   = testsuite:make_url(http, "127.0.0.1", Port, "/posttest/"++Sz),
    ClHdr = {"Content-Length", Sz},
    CT    = "binary/octet-stream",
    Body  = {fun testsuite:post_file/1, {File,1024000}},
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:http_post(Url, [ClHdr], {CT, Body})),
    ok.

large_post(Config) ->
    File = filename:join(?tempdir(?MODULE), "www/10000.txt"),
    {ok, FI}  = file:read_file_info(File),
    Sz = integer_to_list(FI#file_info.size),

    Port  = testsuite:get_yaws_port(1, Config),
    Url   = testsuite:make_url(http, "127.0.0.1", Port, "/posttest/"++Sz),
    ClHdr = {"Content-Length", Sz},
    CT    = "binary/octet-stream",
    Body  = {fun testsuite:post_file/1, {File,FI#file_info.size}},
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:http_post(Url, [ClHdr], {CT, Body})),
    ok.

small_chunked_post(Config) ->
    File = filename:join(?tempdir(?MODULE), "www/3000.txt"),
    {ok, FI} = file:read_file_info(File),
    Sz = integer_to_list(FI#file_info.size),

    Port = testsuite:get_yaws_port(1, Config),
    Url  = testsuite:make_url(http, "127.0.0.1", Port, "/posttest/chunked/"++Sz),
    CT   = "binary/octet-stream",
    Body = {chunkify, fun testsuite:post_file/1, {File,1000*1000}},
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:http_post(Url, {CT, Body})),
    ok.

large_chunked_post(Config) ->
    File = filename:join(?tempdir(?MODULE), "www/10000.txt"),
    {ok, FI} = file:read_file_info(File),
    Sz = integer_to_list(FI#file_info.size),

    Port = testsuite:get_yaws_port(1, Config),
    Url  = testsuite:make_url(http, "127.0.0.1", Port, "/posttest/chunked/"++Sz),
    CT   = "binary/octet-stream",

    %% size of chunk _IS_NOT_ a multiple of partial_post_size
    Body1 = {chunkify, fun testsuite:post_file/1, {File,4000*1000}},
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:http_post(Url, {CT, Body1})),

    %% size of chunk _IS_ a multiple of partial_post_size
    Body2 = {chunkify, fun testsuite:post_file/1, {File,4000*1024}},
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:http_post(Url, {CT, Body2})),
    ok.

flush_small_post(Config) ->
    File = filename:join(?tempdir(?MODULE), "www/1000.txt"),
    {ok, FI} = file:read_file_info(File),
    Sz = integer_to_list(FI#file_info.size),

    Port  = testsuite:get_yaws_port(1, Config),
    Path1 = "/flushtest/"++Sz,
    Path2 = "/hello.txt",
    CT    = "binary/octet-stream",
    Body  = {fun testsuite:post_file/1, {File,FI#file_info.size}},

    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {post, Path1, "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)},
                    {"Content-Length", Sz}],
                   {CT, Body}
                  )),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(Sock)),

    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {get, Path2, "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)}]
                  )),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(Sock)),
    ?assertEqual(ok, gen_tcp:close(Sock)),
    ok.

flush_large_post(Config) ->
    File = filename:join(?tempdir(?MODULE), "www/10000.txt"),
    {ok, FI} = file:read_file_info(File),
    Sz = integer_to_list(FI#file_info.size),

    Port  = testsuite:get_yaws_port(1, Config),
    Path1 = "/flushtest/"++Sz,
    Path2 = "/hello.txt",
    CT    = "binary/octet-stream",
    Body  = {fun testsuite:post_file/1, {File,FI#file_info.size}},

    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {post, Path1, "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)},
                    {"Content-Length", Sz}],
                   {CT, Body}
                  )),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(Sock)),

    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {get, Path2, "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)}]
                  )),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(Sock)),
    ?assertEqual(ok, gen_tcp:close(Sock)),
    ok.

flush_chunked_post(Config) ->
    File = filename:join(?tempdir(?MODULE), "www/10000.txt"),
    {ok, FI} = file:read_file_info(File),
    Sz = integer_to_list(FI#file_info.size),

    Port  = testsuite:get_yaws_port(1, Config),
    Path1 = "/flushtest/chunked"++Sz,
    Path2 = "/hello.txt",
    CT    = "binary/octet-stream",
    Body  = {chunkify, fun testsuite:post_file/1, {File, 4000*1000}},

    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {post, Path1, "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)}],
                   {CT, Body}
                  )),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(Sock)),

    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {get, Path2, "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)}]
                  )),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(Sock)),
    ?assertEqual(ok, gen_tcp:close(Sock)),
    ok.

post_multi_different_content_length(Config) ->
    Body = "body doesn't matter for this test",
    Sz = integer_to_list(length(Body)),

    Port  = testsuite:get_yaws_port(1, Config),
    Url   = testsuite:make_url(http, "127.0.0.1", Port, "/posttest/"++Sz),
    BadCL = "42",
    ClHdr1 = {"Content-Length", Sz},
    ClHdr2 = {"Content-Length", BadCL},
    CT     = "binary/octet-stream",
    ?assertMatch({ok, {{_,400,_}, _, _}}, testsuite:http_post(Url, [ClHdr1,ClHdr2], {CT, Body})),
    ok.

post_multi_same_content_length(Config) ->
    File = filename:join(?tempdir(?MODULE), "www/1000.txt"),
    {ok, FI}  = file:read_file_info(File),
    Sz = integer_to_list(FI#file_info.size),

    Port  = testsuite:get_yaws_port(1, Config),
    Url   = testsuite:make_url(http, "127.0.0.1", Port, "/posttest/"++Sz),
    ClHdr = {"Content-Length", Sz},
    CT    = "binary/octet-stream",
    Body  = {fun testsuite:post_file/1, {File,1024000}},
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:http_post(Url, [ClHdr,ClHdr], {CT, Body})),
    ok.

post_transfer_encoding(Config, TE, StatusCode) ->
    post_transfer_encoding(Config, TE, "", StatusCode).

post_transfer_encoding(Config, TE, CL, StatusCode) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url  = testsuite:make_url(http, "127.0.0.1", Port, "/posttest/chunked/5"),
    {ok, {Scheme, _, Host, Port, Path, _}} = yaws_dynopts:http_uri_parse(Url),
    case testsuite:sock_connect(Scheme, Host, Port, [binary,{active,false}], infinity) of
        {ok, Sock} ->
            try
                Req = ["POST " ++ Path ++ " HTTP/1.1\r\n",
                       "Host: " ++ Host ++ "\r\n",
                       "User-Agent: Yaws HTTP client\r\n",
                       "Transfer-Encoding: " ++ TE ++ "\r\n",
                       CL,  %% Content-Length
                       "\r\n",
                       "5\r\n",
                       "hello\r\n",
                       "0\r\n",
                       "\r\n"],
                ok = gen_tcp:send(Sock, Req),
                ?assertMatch({ok,{{_,StatusCode,_},_,_}}, testsuite:receive_http_response(Sock))
            after
                testsuite:sock_close(Sock)
            end;
        Error ->
            ?assertMatch(ok, Error)
    end,
    ok.

post_bogus_transfer_encoding(Config) ->
    %% RFC 7230 secrion 3.3.1 "A server that receives a request
    %% message with a transfer coding it does not understand SHOULD
    %% respond with 501 (Not Implemented)."
    post_transfer_encoding(Config, "bogus", 501).

post_bad_order_transfer_encoding(Config) ->
    %% RFC 7230 3.3.3 list item 3 states: "If a Transfer-Encoding
    %% header field is present in a request and the chunked transfer
    %% coding is not the final encoding, the message body length
    %% cannot be determined reliably; the server MUST respond with the
    %% 400 (Bad Request) status code and then close the connection."
    post_transfer_encoding(Config, "chunked, gzip", 400).

post_content_length_transfer_encoding(Config) ->
    %% RFC 9112 Section 6.1 Transfer-Encoding "A server MAY reject
    %% a request that contains both Content-Length and Transfer-Encoding
    %% or process such a request in accordance with the Transfer-Encoding
    %% alone. Regardless, the server MUST close the connection after
    %% responding to such a request to avoid the potential attacks."
    post_transfer_encoding(Config, "chunked", "Content-Length: bogus\r\n", 200),
    post_transfer_encoding(Config, "chunked",
                           "Content-Length: bogus\r\n"
                           "Content-Length: bogus2\r\n",
                           200).

flush_small_get(Config) ->
    File = filename:join(?tempdir(?MODULE), "www/1000.txt"),
    {ok, FI} = file:read_file_info(File),
    Sz = integer_to_list(FI#file_info.size),

    Port  = testsuite:get_yaws_port(1, Config),
    Path1 = "/flushtest/"++Sz,
    Path2 = "/hello.txt",
    CT    = "binary/octet-stream",
    Body  = {fun testsuite:post_file/1, {File,FI#file_info.size}},

    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {get, Path1, "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)},
                    {"Content-Length", Sz}],
                   {CT, Body}
                  )),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(Sock)),

    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {get, Path2, "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)}]
                  )),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(Sock)),
    ?assertEqual(ok, gen_tcp:close(Sock)),
    ok.

flush_large_get(Config) ->
    File = filename:join(?tempdir(?MODULE), "www/10000.txt"),
    {ok, FI} = file:read_file_info(File),
    Sz = integer_to_list(FI#file_info.size),

    Port  = testsuite:get_yaws_port(1, Config),
    Path1 = "/flushtest/"++Sz,
    Path2 = "/hello.txt",
    CT    = "binary/octet-stream",
    Body  = {fun testsuite:post_file/1, {File,FI#file_info.size}},

    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {get, Path1, "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)},
                    {"Content-Length", Sz}],
                   {CT, Body}
                  )),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(Sock)),

    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {get, Path2, "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)}]
                  )),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(Sock)),
    ?assertEqual(ok, gen_tcp:close(Sock)),
    ok.

flush_chunked_get(Config) ->
    File = filename:join(?tempdir(?MODULE), "www/10000.txt"),
    {ok, FI} = file:read_file_info(File),
    Sz = integer_to_list(FI#file_info.size),

    Port  = testsuite:get_yaws_port(1, Config),
    Path1 = "/flushtest/chunked/"++Sz,
    Path2 = "/hello.txt",
    CT    = "binary/octet-stream",
    Body  = {chunkify, fun testsuite:post_file/1, {File,4000*1000}},

    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {get, Path1, "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)}],
                   {CT, Body}
                  )),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(Sock)),

    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {get, Path2, "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)}]
                  )),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(Sock)),
    ?assertEqual(ok, gen_tcp:close(Sock)),
    ok.

te_trailer_and_extensions(Config) ->
    Data = [<<"This is the data in the first chunk\n">>,
            <<"and this is the second one\n">>,
            <<"con">>, <<"sequence">>],
    Body = {chunks,
            [[[erlang:integer_to_list(iolist_size(X), 16),"; foo=bar\r\n", X,"\r\n"] || X <- Data],
             "0\r\n",
             "Extra-Headers-WooHoo: something\r\n",
             "Content-Type: text/plain\r\n\r\n"]},
    Sz   = integer_to_list(iolist_size(Data)),

    Port  = testsuite:get_yaws_port(1, Config),
    Path  = "/posttest/chunked/"++Sz,

    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {post, Path, "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)},
                    {"Trailer", "Content-Type"},
                    {"Trailer", "Extra-Headers-WooHoo"},
                    {"Transfer-Encoding", "Chunked"}],
                   {"binary/octet-stream", Body}
                  )),
    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:receive_http_response(Sock)),
    ?assertEqual(ok, gen_tcp:close(Sock)),
    ok.

expires(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url1 = testsuite:make_url(http, "127.0.0.1", Port, "/hello.txt"),
    Url2 = testsuite:make_url(http, "127.0.0.1", Port, "/"),
    Url3 = testsuite:make_url(http, "127.0.0.1", Port, "/yaws_head.gif"),

    {ok, {{_,200,_}, Hdrs1, _}} = testsuite:http_get(Url1),
    {ok, {{_,200,_}, Hdrs2, _}} = testsuite:http_get(Url2),
    {ok, {{_,200,_}, Hdrs3, _}} = testsuite:http_get(Url3),

    %% Test "text/plain" rule
    %%   - Retrieve max-age value to test Expires header
    CCtrl1 = proplists:get_value("cache-control", Hdrs1),
    ?assertEqual({match, ["2592000"]}, re:run(CCtrl1, "max-age=(\\d+)",
                                              [{capture,all_but_first,list}])),

    %%   - Convert Date and Expires into datetime()
    Date       = proplists:get_value("date",    Hdrs1),
    Expires    = proplists:get_value("expires", Hdrs1),
    Date_DT    = httpd_util:convert_request_date(Date),
    Expires_DT = httpd_util:convert_request_date(Expires),

    %%   - Check if Expires value is equal to "Date + max-age"
    ?assertEqual(calendar:datetime_to_gregorian_seconds(Date_DT) + 2592000,
                 calendar:datetime_to_gregorian_seconds(Expires_DT)),

    %% Test "*/*" rule
    CCtrl2 = proplists:get_value("cache-control", Hdrs2),
    ?assertEqual({match, ["0"]}, re:run(CCtrl2, "max-age=(\\d+)",
                                        [{capture,all_but_first,list}])),

    %% Test "image/*" rule
    CCtrl3 = proplists:get_value("cache-control", Hdrs3),
    ?assertEqual({match, ["2592000"]}, re:run(CCtrl3, "max-age=(\\d+)",
                                              [{capture,all_but_first,list}])),
    ok.

reentrant(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url1 = testsuite:make_url(http, "127.0.0.1", Port, "/reentranttest/status"),
    Url2 = testsuite:make_url(http, "127.0.0.1", Port, "/reentranttest/delayed_headers"),

    ?assertMatch({ok, {{_,201,_}, _, _}}, testsuite:http_get(Url1)),

    {ok, {{_,200,_}, Hdrs, _}} = testsuite:http_get(Url2),
    ?assertEqual("no-cache",   proplists:get_value("cache-control", Hdrs)),
    ?assertEqual("static-tag", proplists:get_value("etag", Hdrs)),
    ?assertEqual("true",       proplists:get_value("x-delayed-header", Hdrs)),

    ok.

cgi_bad_env(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Headers = [{"Host", "127.0.0.1:" ++ integer_to_list(Port)}],
    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    try
        ok = testsuite:send_http_request(Sock, {post, "/bad_env.yaws", "HTTP/1.1"},
                                         [{"Content-Length", "4"} | Headers], <<"test">>),
        ?assertMatch({ok, {{_,400,_}, _, _}},
                     testsuite:receive_http_response(post, Sock, 5000)),
        ok = testsuite:send_http_request(Sock, {get, "/hello.txt", "HTTP/1.1"},
                                         Headers),
        ?assertMatch({ok, {{_,200,_}, _, _}},
                     testsuite:receive_http_response(get, Sock, 5000))
    after
        gen_tcp:close(Sock)
    end.

cgi_redirect(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url = testsuite:make_url(http, "127.0.0.1", Port, "/cgi-bin/redirect_test.cgi"),

    {ok, {{_,302,_}, Hdrs, _}} = testsuite:http_get(Url),
    ?assert(proplists:is_defined("location", Hdrs)),
    ok.

%% This test attempts to launch a shell command via CGI that writes a
%% file into the main_SUITE_data/www directory. First verify the file
%% doesn't exist, then verify that the attempt to execute the command
%% returns 403, then verify again that the file doesn't exist.
cgi_sanitize(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    File = "you-got-hacked",
    Filename = filename:join([?data_srcdir(?MODULE), "www", File]),
    _ = file:delete(Filename),
    ?assertEqual({error, enoent}, file:read_file_info(Filename)),
    [_|FileSegments] = filename:split(Filename),
    FileRejoined = yaws:join_sep(FileSegments, "$Z''"),
    Path = lists:flatten(["/cgi-bin/%22%60Z=$(pwd%7Ccut%20-c1);echo%20ouch%3E$Z''",
                          FileRejoined,
                          "%60%22"]),
    Url1 = testsuite:make_url(http, "127.0.0.1", Port, "/"++File),
    Url2 = testsuite:make_url(http, "127.0.0.1", Port, Path),

    ?assertMatch({ok, {{_,404,_}, _, _}}, testsuite:http_get(Url1)),
    ?assertMatch({ok, {{_,403,_}, _, _}}, testsuite:http_get(Url2)),
    ?assertMatch({ok, {{_,404,_}, _, _}}, testsuite:http_get(Url1)),
    ?assertEqual({error, enoent}, file:read_file_info(Filename)),
    ok.

php_handler(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url = testsuite:make_url(http, "127.0.0.1", Port, "/test.php"),
    {ok, Res} = file:read_file(filename:join(?data_srcdir(?MODULE), "www/test.php")),

    ?assertMatch({ok, {{_,200,_}, _, Res}}, testsuite:http_get(Url)),
    ok.

arg_rewrite_rewrite(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url = testsuite:make_url(http, "127.0.0.1", Port, "/rewrite"),
    {ok, FI} = file:read_file_info(filename:join(?data_srcdir(?MODULE), "www/hello.txt")),
    Etag = yaws:make_etag(FI),

    {ok, {{_,200,_}, Hdrs, _}} = testsuite:http_get(Url),
    ?assertEqual(Etag, proplists:get_value("etag", Hdrs)),
    ok.

arg_rewrite_redirect(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url = testsuite:make_url(http, "127.0.0.1", Port, "/redirect"),

    {ok, {{_,301,_}, Hdrs, _}} = testsuite:http_get(Url),
    ?assertEqual("http://www.yakaz.com", proplists:get_value("location", Hdrs)),
    ok.

arg_rewrite_response(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url = testsuite:make_url(http, "127.0.0.1", Port, "/response"),
    Res = <<"Goodbye, Cruel World!">>,

    {ok, {{_,200,_}, Hdrs, Res}} = testsuite:http_get(Url),
    ?assert(lists:prefix("text/plain", proplists:get_value("content-type", Hdrs))),
    ok.

shaper(Config) ->
    Port = testsuite:get_yaws_port(4, Config),
    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),

    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {get, "/", "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)}]
                  )),
    {ok, {{_,200,_}, _, _}} = testsuite:receive_http_response(Sock),

    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {get, "/", "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)}]
                  )),
    {ok, {{_,200,_}, _, _}} = testsuite:receive_http_response(Sock),

    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {get, "/", "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)}]
                  )),
    {ok, {{_,200,_}, _, _}} = testsuite:receive_http_response(Sock),

    ?assertEqual(ok,
                 testsuite:send_http_request(
                   Sock, {get, "/", "HTTP/1.1"},
                   [{"Host", "127.0.0.1:"++integer_to_list(Port)}]
                  )),
    {ok, {{_,503,_}, _, _}} = testsuite:receive_http_response(Sock),

    ?assertEqual(ok, gen_tcp:close(Sock)),
    ok.

sslaccept_timeout(Config) ->
    Port = testsuite:get_yaws_port(7, Config),
    {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, true}]),
    ?assertEqual(ok, receive
                         {tcp_closed, Sock} -> ok
                     after
                         %% keepalive_timeout is set to 10 secs. So,
                         %% wait 15 secs before returning an error
                         15000 -> error
                     end),
    ?assertEqual(ok, gen_tcp:close(Sock)),
    ok.

ssl_multipart_post(Config) ->
    File      = filename:join(?tempdir(?MODULE), "www/1000.txt"),
    {ok, Bin} = file:read_file(File),
    Boundary  = "3e9876546ecf",
    Body      = iolist_to_binary(["--", Boundary, "\r\n",
                                  "Content-Disposition: form-data; name=\"file\"; filename=\"1000.txt\"\r\n",
                                  "Content-Type: text/plain\r\n\r\n",
                                  Bin,
                                  "\r\n--", Boundary, "\r\n",
                                  "Content-Disposition: form-data; name=\"submit-name\"\r\n\r\n",
                                  "Larry",
                                  "\r\n--", Boundary, "--\r\n"]),
    CT        = "multipart/form-data; boundary=" ++ Boundary,

    Port    = testsuite:get_yaws_port(7, Config),
    Url     = testsuite:make_url(https, "127.0.0.1", Port, "/test_upload_ssl.yaws"),

    ?assertMatch({ok, {{_,200,_}, _, Body}}, testsuite:http_post(Url, {CT, Body})),
    ok.

throw_appmod(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url = testsuite:make_url(http, "127.0.0.1", Port, "/throw"),
    ?assertMatch({ok, {{_,500,_}, _, _}}, testsuite:http_get(Url)),
    ok.

too_many_headers(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url = testsuite:make_url(http, "127.0.0.1", Port, "/"),
    Hdrs1 = [{"X-Hdrs-"++integer_to_list(I), "true"} || I <- lists:seq(1, 1000)],

    ?assertMatch({ok, {{_,431,_}, _, _}}, testsuite:http_get(Url, Hdrs1)),
    ok.

index_files(Config) ->
    Port   = testsuite:get_yaws_port(5, Config),
    Url1   = testsuite:make_url(http, "127.0.0.1", Port, "/"),
    Url1_1 = testsuite:make_url(http, "127.0.0.1", Port, "/testdir"),
    Url1_2 = testsuite:make_url(http, "127.0.0.1", Port, "/testdir/"),
    Url2   = testsuite:make_url(http, "127.0.0.1", Port, "/?a=1&b=2"),
    Url2_1 = testsuite:make_url(http, "127.0.0.1", Port, "/testdir?a=1&b=2"),
    Url2_2 = testsuite:make_url(http, "127.0.0.1", Port, "/testdir/?a=1&b=2"),

    {ok, Res} = file:read_file(filename:join(?wwwdir, "testdir/index.html")),

    %% "/" should be redirected to "/testdir", then to "/testdir/" and finally
    %% get "/testdir/index.html"
    {ok, {{_,302,_}, Hdrs1_1, _}} = testsuite:http_get(Url1),
    ?assertEqual(Url1_1, proplists:get_value("location", Hdrs1_1)),
    {ok, {{_,302,_}, Hdrs1_2, _}} = testsuite:http_get(Url1_1),
    ?assertEqual(Url1_2, proplists:get_value("location", Hdrs1_2)),
    ?assertMatch({ok, {{_,200,_}, _, Res}}, testsuite:http_get(Url1_2)),

    %% Do the same thing but with a query-string
    {ok, {{_,302,_}, Hdrs2_1, _}} = testsuite:http_get(Url2),
    ?assertMatch(Url2_1, proplists:get_value("location", Hdrs2_1)),
    {ok, {{_,302,_}, Hdrs2_2, _}} = testsuite:http_get(Url2_1),
    ?assertMatch(Url2_2, proplists:get_value("location", Hdrs2_2)),
    ?assertMatch({ok, {{_,200,_}, _, Res}}, testsuite:http_get(Url2_2)),
    ok.

embedded_id_dir(_Config) ->
    Id = "id_dir_test",
    GconfList = [{id, Id},
                 {logdir, filename:join(?tempdir(?MODULE), "logs")},
                 {ebin_dir, [filename:join(?tempdir(?MODULE), "ebin")]}],
    Docroot = ?tempdir(?MODULE),
    SconfList = [{port, 0},
                 {servername, Id},
                 {listen, {127,0,0,1}},
                 {docroot, Docroot}],
    ?assertMatch({ok, _SCList, _GC, _ChildSpecs},
                 yaws_api:embedded_start_conf(Docroot, SconfList, GconfList, Id)),

    try
        ?assertMatch({ok, _}, file:read_file_info(yaws:id_dir(Id)))
    after
        ?assertEqual(ok, file:del_dir(yaws:id_dir(Id)))
    end,
    ok.

chained_appmods(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url  = testsuite:make_url(http, "127.0.0.1", Port, "/chained"),

    {ok, Res} = file:read_file(filename:join(?data_srcdir(?MODULE), "www/chained.txt")),

    {ok, {{_,200,_}, Hdrs, Res}} = testsuite:http_get(Url),
    ?assertEqual("appmod1[/chained], appmod2[/appmod2], appmod1[/appmod1], appmod3[/chained.txt]",
                 proplists:get_value("x-appmods", Hdrs)),
    ok.

appmod_with_yssi(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url  = testsuite:make_url(http, "127.0.0.1", Port, "/appmod_with_yssi"),

    {ok, {{_,200,_}, Hdrs, _}} = testsuite:http_get(Url),
    ?assertEqual("state=yssi", proplists:get_value("x-yssi", Hdrs)),
    ok.

appmod_with_yssi_strip_undefined_bindings(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url  = testsuite:make_url(http, "127.0.0.1", Port, "/appmod_with_yssi_strip_undefined_bindings"),

    {ok, {{_,200,_}, _, Body}} = testsuite:http_get(Url),
    ?assertEqual(<<"<p></p>\n<p>hello world!</p>\n">>, Body),
    ok.

appmod_strip_undefined_bindings(Config) ->
    Port = testsuite:get_yaws_port(8, Config),
    Url1 = testsuite:make_url(http, "127.0.0.1", Port, "/appmod_strip_undefined_bindings"),
    Url2 = testsuite:make_url(http, "127.0.0.1", Port, "/variables.html"),

    %% verify undefined bindings are stripped
    {ok, {{_,200,_}, _, Body}} = testsuite:http_get(Url1),
    ?assertEqual(<<"<p></p>\n<p>hello world!</p>\n">>, Body),

    %% verify that text in regular pages that happens to look like a
    %% binding is not stripped
    {ok, Res} = file:read_file(filename:join(?data_srcdir(?MODULE), "www/variables.html")),
    {ok, {{_,200,_}, _, Res}} = testsuite:http_get(Url2),
    ok.

cache_appmod(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url1 = testsuite:make_url(http, "127.0.0.1", Port, "/cache_appmod.yaws?no-cache=1"),
    Url2 = testsuite:make_url(http, "127.0.0.1", Port, "/cache_appmod.yaws"),

    %% call cache_appmod_test and disable page cache
    {ok, {{_,200,_}, Hdrs1_1, _}} = testsuite:http_get(Url1),
    ?assertEqual("cache_appmod_test", proplists:get_value("x-appmod", Hdrs1_1)),
    {ok, {{_,200,_}, Hdrs1_2, _}} = testsuite:http_get(Url1),
    ?assertEqual("cache_appmod_test", proplists:get_value("x-appmod", Hdrs1_2)),

    %% check that index.yaws is not cached
    {ok, {{_,200,_}, Hdrs2_1, _}} = testsuite:http_get(Url2),
    ?assertEqual("cache_appmod_test", proplists:get_value("x-appmod", Hdrs2_1)),

    %% retrieve index.yaws from the cache, so cache_appmod_test is not called
    {ok, {{_,200,_}, Hdrs2_2, _}} = testsuite:http_get(Url2),
    ?assertEqual(undefined, proplists:get_value("x-appmod", Hdrs2_2)),
    ok.

multi_forwarded_for(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url = testsuite:make_url(http, "127.0.0.1", Port, "/x_forwarded_for"),
    XFHdrs = [{"X-Forwarded-For", "192.168.1.1"},
            {"X-Forwarded-For", "192.168.1.2"}],

    {ok, {{_,200,_}, Hdrs, _}} = testsuite:http_get(Url, XFHdrs),
    ?assertEqual("192.168.1.1, 192.168.1.2",
                 proplists:get_value("x-result", Hdrs)),
    ok.

log_rotation(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url  = testsuite:make_url(http, "127.0.0.1", Port, "/wrap_log"),
    AccessLog = filename:join(?config(priv_dir, Config), "localhost:"++integer_to_list(Port)++".access"),
    AuthLog = filename:join(?config(priv_dir, Config),   "localhost:"++integer_to_list(Port)++".auth"),

    %% Write 1M of data in .access and .auth log to check the log rotation
    {ok, Fd1} = file:open(AccessLog, [write, append]),
    ?assertEqual(ok, file:write(Fd1, lists:duplicate(1000001, $a))),
    file:close(Fd1),
    file:sync(Fd1),

    {ok, Fd2} = file:open(AuthLog, [write, append]),
    ?assertEqual(ok, file:write(Fd2, lists:duplicate(1000001, $a))),
    file:close(Fd2),
    file:sync(Fd2),

    ?assertMatch({ok, {{_,200,_}, _, _}}, testsuite:http_get(Url)),

    timer:sleep(1000),

    ?assertMatch({ok, _}, file:read_file_info(AccessLog++".old")),
    ?assertMatch({ok, _}, file:read_file_info(AuthLog++".old")),
    ?assertMatch({ok, _}, file:read_file_info(AccessLog)),
    ?assertMatch({ok, _}, file:read_file_info(AuthLog)),
    ok.

exhtml(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url  = testsuite:make_url(http, "127.0.0.1", Port, "/exhtml.yaws"),
    Res  = <<"<p id=\"foo\">\n  bar\n</p>\n">>,

    ?assertMatch({ok, {{_,200,_}, _, Res}}, testsuite:http_get(Url)),
    ok.

accept_ranges(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url1  = testsuite:make_url(http, "127.0.0.1", Port, "/accept_ranges1.yaws"),
    {ok, {{_,200,_}, Hdrs1, _}} = testsuite:http_get(Url1),
    ?assertEqual("bytes", proplists:get_value("accept-ranges", Hdrs1)),
    Url2  = testsuite:make_url(http, "127.0.0.1", Port, "/accept_ranges2.yaws"),
    {ok, {{_,200,_}, Hdrs2, _}} = testsuite:http_get(Url2),
    ?assertEqual("bytes", proplists:get_value("accept-ranges", Hdrs2)),
    ok.

status_and_content_length(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url1 = testsuite:make_url(http, "127.0.0.1", Port, "/status?code=100"),
    {ok, {{_,100,_}, Hdrs1, _}} = testsuite:http_get(Url1),
    ?assertNot(proplists:is_defined("content-length", Hdrs1)),
    Url2 = testsuite:make_url(http, "127.0.0.1", Port, "/status?code=101"),
    {ok, {{_,101,_}, Hdrs2, _}} = testsuite:http_get(Url2),
    ?assertNot(proplists:is_defined("content-length", Hdrs2)),
    Url3 = testsuite:make_url(http, "127.0.0.1", Port, "/status?code=204"),
    {ok, {{_,204,_}, Hdrs3, _}} = testsuite:http_get(Url3),
    ?assertNot(proplists:is_defined("content-length", Hdrs3)),
    Url4 = testsuite:make_url(http, "127.0.0.1", Port, "/status?code=304"),
    {ok, {{_,304,_}, Hdrs4, _}} = testsuite:http_get(Url4),
    ?assertNot(proplists:is_defined("content-length", Hdrs4)),
    ok.

content_length_values(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    HostHdr = {"Host", "127.0.0.1:"++integer_to_list(Port)},

    %% Positive tests

    CLZeroHdr   = {"Content-Length", "0"},
    CLEmptyHdr1 = {"Content-Length", ""},
    CLEmptyHdr2 = {"Content-Length", "   "},

    %% GET Content-Length: 0
    {ok, Sock1} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok, testsuite:send_http_headers(Sock1, {get, "/", "HTTP/1.1"},
                                                 [HostHdr, CLZeroHdr])),
    {ok, {{_,200,_}, _}} = testsuite:receive_http_headers(Sock1),
    ?assertEqual(ok, gen_tcp:close(Sock1)),

    %% GET "Content-Length: "
    {ok, Sock2} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok, testsuite:send_http_headers(Sock2, {get, "/", "HTTP/1.1"},
                                                 [HostHdr, CLEmptyHdr1])),
    {ok, {{_,200,_}, _}} = testsuite:receive_http_headers(Sock2),
    ?assertEqual(ok, gen_tcp:close(Sock2)),

    %% GET "Content-Length:    "
    {ok, Sock3} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok, testsuite:send_http_headers(Sock3, {get, "/", "HTTP/1.1"},
                                                 [HostHdr, CLEmptyHdr2])),
    {ok, {{_,200,_}, _}} = testsuite:receive_http_headers(Sock3),
    ?assertEqual(ok, gen_tcp:close(Sock3)),

    %% Negative tests

    %% "Content-Length: "
    %% "Content-Length:     "
    CLNegHdr = {"Content-Length", "-1"},
    CLNanHdr = {"Content-Length", "abc"},

    %% POST "Content-Length: "
    {ok, Sock4} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok, testsuite:send_http_headers(Sock4, {post, "/", "HTTP/1.1"},
                                                 [HostHdr, CLEmptyHdr1])),
    {ok, {{_,411,_}, _}} = testsuite:receive_http_headers(Sock4),
    ?assertEqual(ok, gen_tcp:close(Sock4)),

    %% POST "Content-Length:    "
    {ok, Sock5} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok, testsuite:send_http_headers(Sock5, {post, "/", "HTTP/1.1"},
                                                 [HostHdr, CLEmptyHdr2])),
    {ok, {{_,411,_}, _}} = testsuite:receive_http_headers(Sock5),
    ?assertEqual(ok, gen_tcp:close(Sock5)),

    %% Content-Length: -1
    {ok, Sock6} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok, testsuite:send_http_headers(Sock6, {get, "/", "HTTP/1.1"},
                                                 [HostHdr, CLNegHdr])),
    {ok, {{_,400,_}, _}} = testsuite:receive_http_headers(Sock6),
    ?assertEqual(ok, gen_tcp:close(Sock6)),
    {ok, Sock7} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok, testsuite:send_http_headers(Sock7, {post, "/", "HTTP/1.1"},
                                                 [HostHdr, CLNegHdr])),
    {ok, {{_,400,_}, _}} = testsuite:receive_http_headers(Sock7),
    ?assertEqual(ok, gen_tcp:close(Sock7)),

    %% Content-Length: abc
    {ok, Sock8} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok, testsuite:send_http_headers(Sock8, {get, "/", "HTTP/1.1"},
                                                 [HostHdr, CLNanHdr])),
    {ok, {{_,400,_}, _}} = testsuite:receive_http_headers(Sock8),
    ?assertEqual(ok, gen_tcp:close(Sock8)),
    {ok, Sock9} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
    ?assertEqual(ok, testsuite:send_http_headers(Sock9, {post, "/", "HTTP/1.1"},
                                                 [HostHdr, CLNanHdr])),
    {ok, {{_,400,_}, _}} = testsuite:receive_http_headers(Sock9),
    ?assertEqual(ok, gen_tcp:close(Sock9)),

    ok.

encoded_url(Config) ->
    PathInfo = "/%2F/HA",
    UrlPath = "/policies" ++ PathInfo,
    Port = testsuite:get_yaws_port(1, Config),
    Url  = testsuite:make_url(http, "127.0.0.1", Port, UrlPath),
    {ok, {{_,200,_}, Hdrs, _}} = testsuite:http_get(Url),
    ?assertEqual(UrlPath, proplists:get_value("x-origreqpath", Hdrs)),
    ?assertEqual(UrlPath, proplists:get_value("x-reqpath", Hdrs)),
    ?assertEqual(UrlPath, proplists:get_value("x-serverpath", Hdrs)),
    ?assertEqual(PathInfo, proplists:get_value("x-pathinfo", Hdrs)),
    ok.

encoded_url_no_docroot_escape(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url1 = testsuite:make_url(http, "127.0.0.1", Port, "/..%2Fyaws.conf"),
    {ok, {{_,404,_}, _, _}} = testsuite:http_get(Url1),
    Url2 = testsuite:make_url(http, "127.0.0.1", Port, "/..%252Fyaws.conf"),
    {ok, {{_,404,_}, _, _}} = testsuite:http_get(Url2),
    Url3 = testsuite:make_url(http, "127.0.0.1", Port, "/%2E%2E/yaws.conf"),
    {ok, {{_,404,_}, _, _}} = testsuite:http_get(Url3),
    Url4 = testsuite:make_url(http, "127.0.0.1", Port, "/%252E%252E/yaws.conf"),
    {ok, {{_,404,_}, _, _}} = testsuite:http_get(Url4),
    %% the next two tests verify only one level of URL decoding occurs
    Url5 = testsuite:make_url(http, "127.0.0.1", Port, "/%252fexisting-file"),
    {ok, {{_,200,_}, _, _}} = testsuite:http_get(Url5),
    Url6 = testsuite:make_url(http, "127.0.0.1", Port, "/%25252fexisting-file"),
    {ok, {{_,200,_}, _, _}} = testsuite:http_get(Url6),
    %% path traversal with prepended directory
    Url7 = testsuite:make_url(http, "127.0.0.1", Port, "/dir/../%25252fexisting-file"),
    {ok, {{_,200,_}, _, _}} = testsuite:http_get(Url7),
    Url8 = testsuite:make_url(http, "127.0.0.1", Port, "/dir/..%2F../yaws.conf"),
    {ok, {{_,404,_}, _, _}} = testsuite:http_get(Url8),
    ok.

%% RFC 7230 section 3.3.2 discusses header order, and its opening
%% statement says that header order is not significant. But it then
%% says that it's good practice to order general headers and control
%% headers first. Yaws typically follows this good practice through
%% its use of its #outh record, which contains "known" common headers
%% and an "others" list for uncommon or unknown headers.
%%
%% This test verifies that Yaws doesn't unnecessarily reorder headers
%% returned by an appmod. We use a header known to Yaws in the #outh
%% record, Cache-Control, along with fabricated user headers, which
%% are stored in the #outh "other" field, to verify ordering between
%% "known" and "other" and also ordering among "other" headers.
header_order(Config) ->
    Port = testsuite:get_yaws_port(1, Config),
    Url  = testsuite:make_url(http, "127.0.0.1", Port, "/header_order"),
    {ok, {{_,200,_}, Hdrs, _}} = testsuite:http_get(Url),
    {_, IndexedHdrs} = lists:foldl(fun({Hdr,Val}, {Index,Acc}) ->
                                           {Index+1, [{Index,Hdr,Val}|Acc]}
                                   end, {1,[]}, Hdrs),
    {IndexX1, "x-test-header1", "1"} = lists:keyfind("x-test-header1", 2, IndexedHdrs),
    {IndexX2, "x-test-header2", "2"} = lists:keyfind("x-test-header2", 2, IndexedHdrs),
    ?assert(IndexX1 < IndexX2),
    {Index1, "cache-control", _} = lists:keyfind("cache-control", 2, IndexedHdrs),
    ?assert(Index1 < IndexX1),
    ok.

extra_response_headers(Config) ->
    SetCookieVals = ["cookie1=ABCDEFG",
                     "cookie2=1234567"],
    Port = testsuite:get_yaws_port(8, Config),
    Url1 = testsuite:make_url(http, "127.0.0.1", Port, "/"),
    {ok, {{_,200,_}, Hdrs1, _}} = testsuite:http_get(Url1),
    ?assertEqual("Bar", proplists:get_value("x-foo", Hdrs1)),
    ?assertEqual("multiple words", proplists:get_value("x-bar", Hdrs1)),
    ?assertEqual("extra_resp_hdrs", proplists:get_value("x-extramod", Hdrs1)),
    ?assertEqual(SetCookieVals, proplists:get_all_values("set-cookie", Hdrs1)),
    ?assertEqual("value1,value2", proplists:get_value("x-multi", Hdrs1)),
    ?assertNot(proplists:is_defined("etag", Hdrs1)),
    %% Verify always add directive
    ?assertNot(lists:member(202, yaws_api:http_extra_response_headers_add_status_codes())),
    Url2 = testsuite:make_url(http, "127.0.0.1", Port, "/status?code=202"),
    {ok, {{_,202,_}, Hdrs2, _}} = testsuite:http_get(Url2),
    ?assertNot(proplists:is_defined("x-foo", Hdrs2)),
    ?assertEqual("multiple words", proplists:get_value("x-bar", Hdrs2)),
    ?assertEqual(SetCookieVals, proplists:get_all_values("set-cookie", Hdrs2)),
    ok.

%%====================================================================
prepare_docroots() ->
    WWW = filename:join(?tempdir(?MODULE), "www"),
    ok = testsuite:create_dir(WWW),

    Data = lists:duplicate(1024, $0),
    ok = file:write_file(filename:join(WWW, "1000.txt"),  lists:duplicate(1000,  Data), [write]),
    ok = file:write_file(filename:join(WWW, "2000.txt"),  lists:duplicate(2000,  Data), [write]),
    ok = file:write_file(filename:join(WWW, "3000.txt"),  lists:duplicate(3000,  Data), [write]),
    ok = file:write_file(filename:join(WWW, "10000.txt"), lists:duplicate(10000, Data), [write]),

    ok = file:write_file(filename:join(WWW, "%252fexisting-file"), "existing file", [write]),
    ok = file:write_file(filename:join(WWW, "%2fexisting-file"), "existing file", [write]),
    ok.

allow_connects([], _) ->
    ct:log("all clients connected~n",[]);
allow_connects(Pids, 0) ->
    receive
        {Pid, connected} ->
            allow_connects(lists:delete(Pid, Pids), 1)
    end;
allow_connects(Pids, I) ->
    receive
        {Pid, allow} ->
            Pid ! allow,
            allow_connects(Pids, I-1);
        {Pid, connected} ->
            allow_connects(lists:delete(Pid, Pids), I+1)
    end.

collect_pids(Pids) ->
    collect_pids(Pids, {0, 0}).

collect_pids([], {Ok, Ko}) ->
    ct:log("all clients finished~n",[]),
    {ok, {Ok, Ko}};
collect_pids(Pids, {Ok, Ko}) ->
    receive
        {Pid, done}  -> collect_pids(lists:delete(Pid, Pids), {Ok+1,Ko});
        {Pid, error} -> collect_pids(lists:delete(Pid, Pids), {Ok,Ko+1})
    end.

read_loop(_Sock, _I, Sz) when Sz - 200000 < 0 ->
    ok;
read_loop(Sock, I, Sz)  ->
    {ok, B} = testsuite:receive_http_body(Sock, 0),
    timer:sleep(2),
    read_loop(Sock, I, Sz - size(B)).

slow_client(I, Parent, Port) ->
    try
        Parent ! {self(), allow},
        receive
            allow -> ok
        end,
        {ok, Sock} = gen_tcp:connect("127.0.0.1", Port, [binary, {active, false}]),
        Parent ! {self(), connected},
        ?assertEqual(ok,
                     testsuite:send_http_request(
                       Sock, {get, "/1000.txt", "HTTP/1.1"},
                       [{"Host", "127.0.0.1:"++integer_to_list(Port)}]
                      )),
        {ok, {{_,200,_}, Hdrs}} = testsuite:receive_http_headers(Sock),
        ?assertEqual("1024000", proplists:get_value("content-length", Hdrs)),
        read_loop(Sock, I, 1024000),
        ?assertEqual(ok, gen_tcp:close(Sock)),
        Parent ! {self(), done}
    catch
        _:Error ->
            ct:log(error, "Client ~p failed: ~p~n", [I, Error]),
            Parent ! {self(), error}
    end.
