%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 2007-2026. All Rights Reserved.
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.
%%
%% %CopyrightEnd%
%%

%%
-module(ssh_sftpd_erlclient_SUITE).

-behaviour(ct_suite).

-export([
         suite/0,
         all/0,
         groups/0,
         init_per_suite/1,
         end_per_suite/1,
         init_per_group/2,
         end_per_group/2,
         init_per_testcase/2,
         end_per_testcase/2
        ]).

-export([
         close_file/1,
         file_cb/1,
         list_dir_limited/1,
         no_read_link/1,
         quit/1,
         root_dir/1,
         ver6_basic/1
        ]).

-include_lib("common_test/include/ct.hrl").
-include_lib("kernel/include/file.hrl").
-include("ssh_test_lib.hrl").

-define(USER, "Alladin").
-define(PASSWD, "Sesame").
-define(SSH_MAX_PACKET_SIZE, 32768).

%%--------------------------------------------------------------------
%% Common Test interface functions -----------------------------------
%%--------------------------------------------------------------------

suite() ->
    [{ct_hooks,[ts_install_cth]},
     {timetrap,{seconds,20}}].

all() -> 
    [close_file, 
     quit, 
     file_cb,
     root_dir, 
     list_dir_limited,
     no_read_link,
     ver6_basic].

groups() -> 
    [].

%%--------------------------------------------------------------------

init_per_suite(Config) ->
    ?CHECK_CRYPTO(
       begin
           ?OLD_CATCH(ssh:stop()),
	   DataDir = proplists:get_value(data_dir, Config),
	   FileAlt = filename:join(DataDir, "ssh_sftpd_file_alt.erl"),
	   c:c(FileAlt),
           {ok, _} = c:c(filename:join(DataDir, "ssh_sftpd_file_no_read_link.erl")),
	   FileName = filename:join(DataDir, "test.txt"),
	   {ok, FileInfo} = file:read_file_info(FileName),
	   ok = file:write_file_info(FileName,
				     FileInfo#file_info{mode = 8#400}),
           ct:log("Pub keys setup for: ~p",
                  [ssh_test_lib:setup_all_user_host_keys(Config)]),
	   Config
       end).

end_per_suite(Config) ->
    ssh_test_lib:clean_all_user_host_keys(Config),
    ok.

%%--------------------------------------------------------------------

init_per_group(_GroupName, Config) ->
	Config.

end_per_group(_GroupName, Config) ->
	Config.
%%--------------------------------------------------------------------
init_per_testcase(TestCase, Config) ->
    ssh:start(),
    UserDir = PrivDir = proplists:get_value(priv_dir, Config),
    SysDir = filename:join(PrivDir,"system"),

    Options =
	case atom_to_list(TestCase) of
	    "file_cb" ++ _ ->
		Spec = ssh_sftpd:subsystem_spec([{file_handler,
                                                  ssh_sftpd_file_alt}]),
		[{subsystems, [Spec]}];
	    "root_dir" ->
                PrivDir = proplists:get_value(priv_dir, Config),
		Root = filename:join(PrivDir, root),
		file:make_dir(Root),
		Spec = ssh_sftpd:subsystem_spec([{root,Root}]),
		[{subsystems, [Spec]}];
	    "list_dir_limited" ->
		Spec = ssh_sftpd:subsystem_spec([{max_files,1}]),
		[{subsystems, [Spec]}];
	    "ver6_basic" ->
		Spec = ssh_sftpd:subsystem_spec([{sftpd_vsn, 6}]),
		[{subsystems, [Spec]}];
	    _ ->
                [{subsystems, [ssh_sftpd:subsystem_spec([])]}]
	end,

    {Sftpd, Host, Port} = ssh_test_lib:daemon([{preferred_algorithms,
                                                ssh_transport:supported_algorithms()},
                                               {system_dir, SysDir},
                                               {user_dir, UserDir},
                                               {user_passwords, [{?USER,?PASSWD}]}
                                               | Options]),

    {ok, ChannelPid, Connection} =
	ssh_sftp:start_channel(Host, Port,
			       [{silently_accept_hosts, true},
                                {preferred_algorithms, ssh_transport:supported_algorithms()},
				{user_dir, UserDir},
				{timeout, 30000}]),
    TmpConfig = lists:keydelete(sftp, 1, Config),
    NewConfig = lists:keydelete(sftpd, 1, TmpConfig),
    [{port, Port}, {sftp, {ChannelPid, Connection}}, {sftpd, Sftpd} | NewConfig].

end_per_testcase(_TestCase, Config) ->
    ?OLD_CATCH(ssh:stop_daemon(proplists:get_value(sftpd, Config))),
    {Sftp, Connection} = proplists:get_value(sftp, Config),
    ?OLD_CATCH(ssh_sftp:stop_channel(Sftp)),
    ?OLD_CATCH(ssh:close(Connection)),
    ssh:stop().

%%--------------------------------------------------------------------
%% Test cases starts here. -------------------------------------------
%%--------------------------------------------------------------------
close_file(Config) when is_list(Config) ->
    DataDir = proplists:get_value(data_dir, Config),
    FileName = filename:join(DataDir, "test.txt"),

    {Sftp, _} = proplists:get_value(sftp, Config),

    NumOfPorts = length(erlang:ports()),

    ct:log("Number of open ports:  ~p~n", [NumOfPorts]),

    {ok, <<_/binary>>} = ssh_sftp:read_file(Sftp, FileName),

    NumOfPorts = length(erlang:ports()).

%%--------------------------------------------------------------------
quit(Config) when is_list(Config) ->
    DataDir = proplists:get_value(data_dir, Config),
    FileName = filename:join(DataDir, "test.txt"),
    UserDir = proplists:get_value(priv_dir, Config), 
    Port = proplists:get_value(port, Config),

    {Sftp, _} = proplists:get_value(sftp, Config),

    {ok, <<_/binary>>} = ssh_sftp:read_file(Sftp, FileName),

    ok = ssh_sftp:stop_channel(Sftp),

    Host = ssh_test_lib:hostname(),

    timer:sleep(5000),
    {ok, NewSftp, _Conn} = ssh_sftp:start_channel(Host, Port,
						 [{silently_accept_hosts, true},
                                                  {preferred_algorithms,
                                                   ssh_transport:supported_algorithms()},
						  {user_dir, UserDir},
						  {user, ?USER}, {password, ?PASSWD}]),

    {ok, <<_/binary>>} = ssh_sftp:read_file(NewSftp, FileName),

    ok = ssh_sftp:stop_channel(NewSftp).

%%--------------------------------------------------------------------
file_cb(Config) when is_list(Config) ->
    DataDir = proplists:get_value(data_dir, Config),
    PrivDir =  proplists:get_value(priv_dir, Config),
    FileName = filename:join(DataDir, "test.txt"),

    register(sftpd_file_alt_tester, self()),

    {Sftp, _} = proplists:get_value(sftp, Config),

    {ok, Bin} = ssh_sftp:read_file(Sftp, FileName),
    alt_file_handler_check(alt_open),
    alt_file_handler_check(alt_read_file_info),
    alt_file_handler_check(alt_position),
    alt_file_handler_check(alt_read),
    alt_file_handler_check(alt_position),
    alt_file_handler_check(alt_read),
    alt_file_handler_check(alt_close),


    NewFileName = filename:join(PrivDir, "test.txt"),
    ok = ssh_sftp:write_file(Sftp, NewFileName, Bin),
    alt_file_handler_check(alt_open),
    alt_file_handler_check(alt_read_file_info),
    alt_file_handler_check(alt_position),
    alt_file_handler_check(alt_write),
    alt_file_handler_check(alt_close),

    ReFileName = filename:join(PrivDir, "test1.txt"),
    ok = ssh_sftp:rename(Sftp, NewFileName, ReFileName),
    alt_file_handler_check(alt_rename),

    ok = ssh_sftp:delete(Sftp, ReFileName),
    alt_file_handler_check(alt_delete),

    NewDir = filename:join(PrivDir, "testdir"),
    ok =  ssh_sftp:make_dir(Sftp, NewDir),
    alt_file_handler_check(alt_make_dir),
    alt_file_handler_check(alt_read_link_info),
    alt_file_handler_check(alt_write_file_info),

    ok = ssh_sftp:del_dir(Sftp, NewDir),
    alt_file_handler_check(alt_del_dir).
%%--------------------------------------------------------------------

root_dir(Config) when is_list(Config) ->
    {Sftp, _} = proplists:get_value(sftp, Config),
    FileName = "test.txt",
    Bin =  <<"Test file for root dir option">>,
    ok = ssh_sftp:write_file(Sftp, FileName, Bin),
    {ok, Bin} = ssh_sftp:read_file(Sftp, FileName),
    {ok, Listing} =
	ssh_sftp:list_dir(Sftp, "."),
    ct:log("Listing: ~p~n", [Listing]).

%%--------------------------------------------------------------------
list_dir_limited(Config) when is_list(Config) ->
    {Sftp, _} = proplists:get_value(sftp, Config),
    {ok, Listing} =
	ssh_sftp:list_dir(Sftp, "."),
    ct:log("Listing: ~p~n", [Listing]).

%%--------------------------------------------------------------------
%% A file handler may return another error than einval from read_link/2
%% for a path that is not a symlink (e.g. enotsup when it has no symlink
%% support). Without root that must work as before, read_link/2 is not
%% used. With root such a handler breaks the documented contract and
%% requests must fail, not bypass the symlink checks.
no_read_link(Config) when is_list(Config) ->
    [no_read_link(Reason, Root, Config)
     || Reason <- [enotsup, enoent], Root <- [false, true]],
    ok.

no_read_link(Reason, UseRoot, Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    Base = filename:join(PrivDir, "no_read_link_" ++ atom_to_list(Reason)),
    ok = filelib:ensure_path(Base),
    {RootOpt, Dir} = case UseRoot of
                         true -> {[{root, Base}], "/"};
                         false -> {[], Base}
                     end,
    ct:log("Reason: ~p, Root: ~p", [Reason, UseRoot]),
    Spec = ssh_sftpd:subsystem_spec(
             [{file_handler, {ssh_sftpd_file_no_read_link, Reason}} | RootOpt]),
    {Sftpd, Host, Port} =
        ssh_test_lib:daemon([{system_dir, filename:join(PrivDir, "system")},
                             {user_dir, PrivDir},
                             {user_passwords, [{?USER, ?PASSWD}]},
                             {subsystems, [Spec]}]),
    {ok, Sftp, Connection} =
        ssh_sftp:start_channel(Host, Port, [{silently_accept_hosts, true},
                                            {user_dir, PrivDir},
                                            {timeout, 30000}]),
    try
        Sub = filename:join(Dir, "dir"),
        File = filename:join(Sub, "file"),
        Bin = <<"no_read_link">>,
        case UseRoot of
            false ->
                ok = ssh_sftp:make_dir(Sftp, Sub),
                ok = ssh_sftp:write_file(Sftp, File, Bin),
                {ok, Bin} = ssh_sftp:read_file(Sftp, File),
                {ok, #file_info{type = regular}} = ssh_sftp:read_file_info(Sftp, File),
                {ok, ["file"]} = ssh_sftp:list_dir(Sftp, Sub),
                ok = ssh_sftp:rename(Sftp, File, File ++ "2"),
                ok = ssh_sftp:delete(Sftp, File ++ "2"),
                ok = ssh_sftp:del_dir(Sftp, Sub);
            true ->
                ok = file:make_dir(filename:join(Base, "dir")),
                ok = file:write_file(filename:join([Base, "dir", "file"]), Bin),
                {error, _} = ssh_sftp:read_file(Sftp, File),
                {error, _} = ssh_sftp:read_file_info(Sftp, File),
                {error, _} = ssh_sftp:list_dir(Sftp, Sub),
                {error, _} = ssh_sftp:delete(Sftp, File),
                {ok, Bin} = file:read_file(filename:join([Base, "dir", "file"]))
        end
    after
        ssh_sftp:stop_channel(Sftp),
        ssh:close(Connection),
        ssh:stop_daemon(Sftpd),
        file:del_dir_r(Base)
    end.

%%--------------------------------------------------------------------
ver6_basic(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    NewDir = filename:join(PrivDir, "testdir2"),
    {Sftp, _} = proplists:get_value(sftp, Config),
    ok =  ssh_sftp:make_dir(Sftp, NewDir),
    %%Test file_is_a_directory
    {error, file_is_a_directory} = ssh_sftp:delete(Sftp, NewDir).

%%--------------------------------------------------------------------
%% Internal functions ------------------------------------------------
%%--------------------------------------------------------------------
alt_file_handler_check(Msg) ->
    receive
	Msg ->
	    ok;
	Other ->
	    ct:fail({Msg, Other})
    after 10000 ->
	    ct:fail("Not alt file handler")
    end.
