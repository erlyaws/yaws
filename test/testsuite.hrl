-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").
-include("yaws.hrl").
-include("yaws_api.hrl").

-ifdef(YAWS_TEST_ROOT).
-define(top_srcdir,   ?YAWS_TEST_ROOT).
-define(top_builddir, filename:dirname(filename:dirname(filename:absname(code:which(testsuite))))).
-else.
-include("testsuite_paths.hrl").
-endif.

-define(srcdir,       filename:join(?top_srcdir, "src")).
-define(ebindir,      filename:join(?top_builddir, "ebin")).
-define(ts_srcdir,    filename:join(?top_srcdir, "test")).
-define(ts_builddir,  filename:join(?top_builddir, "test")).
-define(wwwdir,       filename:join(?top_srcdir, "www")).
-define(ssldir,       filename:join(?top_srcdir, "ssl")).
-define(sslkeyfile,   filename:join(?ssldir, "yaws-key.pem")).
-define(sslcertfile,  filename:join(?ssldir, "yaws-cert.pem")).

-define(data_srcdir  (SuiteName), filename:join(?ts_srcdir,   atom_to_list(SuiteName) ++ "_data")).
-define(data_builddir(SuiteName), filename:join([?top_builddir, ".ct-work", atom_to_list(SuiteName) ++ "_data"])).

-define(templatedir(SuiteName), filename:join(?data_srcdir(SuiteName),   "templates")).
-define(tempdir    (SuiteName), filename:join(?data_builddir(SuiteName), "temp")).

-ifdef(SHOW_LOG).

-define(LOG(Fmt),       io:format(standard_error, Fmt, [])).
-define(LOG(Fmt, Args), io:format(standard_error, Fmt, Args)).

-else.

-define(LOG(Fmt),       io_lib:format(Fmt, [])).
-define(LOG(Fmt, Args), io_lib:format(Fmt, Args)).

-endif.

-define(GET_ENV(VarName), case os:getenv(VarName) of
                              false -> "";
                              _     -> os:getenv(VarName)
                          end).
