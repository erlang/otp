%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 2006-2026. All Rights Reserved.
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
-module(ssh_sftpd_SUITE).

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
         access_outside_root/1,
         relative_root/1,
         links/1,
         links_root/1,
         mk_rm_dir/1,
         open_close_dir/1,
         open_close_file/1,
         open_file_dir_v5/1,
         open_file_dir_v6/1,
         read_dir/1,
         read_file/1,
         read_file_chunk_limit/1,
         max_path/1,
         real_path/1,
         real_path_root/1,
         real_path_links_root/1,
         relative_path/1,
         relpath/1,
         remove_file/1,
         rename_file/1,
         retrieve_attributes/1,
         root_with_cwd/1,
         set_attributes/1,
         ver3_open_flags/1,
         ver3_rename/1,
         ver6_basic/1,
         write_file/1,
         access_attributes_outside_root/1,
         extended_data_no_infinite_loop/1,
         ops/1,
         ops_root/1,
         dangling_links_root/1,
         symlink_loop_root/1,
         link_count_root/1,
         outward_link_root/1,
         unresolved_root/1,
         ops_root_follow/1,
         follow_outside_root_confined/1,
         follow_outside_root_bad_value/1,
         follow_outside_root_files/1,
         follow_outside_root_realpath/1,
         follow_outside_root_readlink/1,
         follow_outside_root_chains/1,
         follow_outside_root_swapped_root/1,
         outward_link_root_unchanged/1,
         dot_after_file_root/1
        ]).

-include_lib("common_test/include/ct.hrl").
-include_lib("kernel/include/file.hrl").
-include_lib("stdlib/include/assert.hrl").
-include("ssh_xfer.hrl").
-include("ssh.hrl").
-include("ssh_test_lib.hrl").

-record(link_test, {name,
                    link1,
                    link2,
                    expected
                   }).

-record(link, {location, target}).

-define(USER, "Alladin").
-define(PASSWD, "Sesame").
%% -define(XFER_PACKET_SIZE, 32768).
%% -define(XFER_WINDOW_SIZE, 4*?XFER_PACKET_SIZE).
-define(SSH_TIMEOUT, 5000).
-define(REG_ATTERS, <<0,0,0,0,1>>).
-define(UNIX_EPOCH,  62167219200).
-define(MAX_HANDLES, 10).
-define(MAX_PATH, 220).
-define(is_set(F, Bits), ((F) band (Bits)) == (F)).

%%--------------------------------------------------------------------
%% Common Test interface functions -----------------------------------
%%--------------------------------------------------------------------

suite() ->
    [{timetrap,{seconds,20}}].

all() -> 
    [open_close_file, 
     open_close_dir, 
     read_file, 
     read_file_chunk_limit,
     max_path,
     read_dir,
     write_file, 
     rename_file, 
     mk_rm_dir, 
     remove_file,
     real_path, 
     real_path_root,
     real_path_links_root,
     retrieve_attributes, 
     set_attributes, 
     links,
     links_root,
     ver3_rename,
     ver3_open_flags,
     relpath,
     ver6_basic,
     access_outside_root,
     relative_root,
     root_with_cwd,
     relative_path,
     open_file_dir_v5,
     open_file_dir_v6,
     access_attributes_outside_root,
     extended_data_no_infinite_loop,
     ops,
     ops_root,
     dangling_links_root,
     symlink_loop_root,
     link_count_root,
     outward_link_root,
     unresolved_root,
     ops_root_follow,
     follow_outside_root_confined,
     follow_outside_root_bad_value,
     follow_outside_root_files,
     follow_outside_root_realpath,
     follow_outside_root_readlink,
     follow_outside_root_chains,
     follow_outside_root_swapped_root,
     outward_link_root_unchanged,
     dot_after_file_root].

groups() -> 
    [].

%%--------------------------------------------------------------------

init_per_suite(Config) ->
    ?CHECK_CRYPTO(
       begin
           ssh:start(),
           ct:log("Pub keys setup for: ~p",
                  [ssh_test_lib:setup_all_user_host_keys(Config)]),
	   %% to make sure we don't use public-key-auth
	   %% this should be tested by other test suites
	   UserDir = filename:join(proplists:get_value(priv_dir, Config), nopubkey), 
	   file:make_dir(UserDir),  
	   Config
       end).

end_per_suite(Config) ->
    ssh_test_lib:clean_all_user_host_keys(Config),
    UserDir = filename:join(proplists:get_value(priv_dir, Config), nopubkey),
    file:del_dir(UserDir),
    ssh:stop().

%%--------------------------------------------------------------------

init_per_group(_GroupName, Config) ->
	Config.

end_per_group(_GroupName, Config) ->
	Config.

%%--------------------------------------------------------------------

init_per_testcase(relative_root, Config) ->
    ssh:start(),
    prep(Config),
    Config;
init_per_testcase(TestCase, Config0) ->
    ssh:start(),
    prep(Config0),
    PrivDir = proplists:get_value(priv_dir, Config0),
    ClientUserDir = filename:join(PrivDir, nopubkey),
    SystemDir = filename:join(proplists:get_value(priv_dir, Config0), system),

    Options = [{system_dir, SystemDir},
               {user_dir, PrivDir},
               {user_passwords,[{?USER, ?PASSWD}]},
               {pwdfun, fun(_,_) -> true end}],
    case prep_sftpd(TestCase, Config0) of
        {{"sftp", _} = Spec, Config} ->
            {ok, Sftpd} = ssh:daemon(0, [{subsystems, [Spec]} | Options]),
            Port = ssh_test_lib:daemon_port(Sftpd),
            Cm = ssh_test_lib:connect(Port,
                                      [{user_dir, ClientUserDir},
                                       {user, ?USER}, {password, ?PASSWD},
                                       {user_interaction, false},
                                       {silently_accept_hosts, true}]),
            {ok, Channel} =
                ssh_connection:session_channel(Cm, ?XFER_WINDOW_SIZE, ?XFER_PACKET_SIZE, ?SSH_TIMEOUT),
            success = ssh_connection:subsystem(Cm, Channel, "sftp", ?SSH_TIMEOUT),
            ProtocolVer = case atom_to_list(TestCase) of
                              "ver3_" ++ _ ->
                                  3;
                              _ ->
                                  ?SSH_SFTP_PROTOCOL_VERSION
                          end,
            Data = <<?UINT32(ProtocolVer)>>,
            Size = 1 + size(Data),
            ssh_connection:send(Cm, Channel, <<?UINT32(Size), ?SSH_FXP_INIT, Data/binary >>),
            {ok, <<?SSH_FXP_VERSION, ?UINT32(Version), _Ext/binary>>, _}
                = reply(Cm, Channel),
            ?CT_LOG("Client: ~p Server ~p~n", [ProtocolVer, Version]),
            [{sftp, {Cm, Channel}}, {sftpd, Sftpd }| Config];
        Other ->
            Other
    end.

end_per_testcase(relative_root, _Config) ->
    ssh:stop();
end_per_testcase(follow_outside_root_bad_value, _Config) ->
    ssh:stop();
end_per_testcase(access_attributes_outside_root, Config) ->
    Sftpd = proplists:get_value(sftpd, Config),
    {ok, DaemonInfo} = ssh:daemon_info(Sftpd),
    ssh_cleanup(Config),
    DaemonOpts = proplists:get_value(options, DaemonInfo),
    Subsystems = proplists:get_value(subsystems, DaemonOpts),
    {_, {_, SftpdOpts}} = lists:keyfind("sftp", 1, Subsystems),
    RootDir = proplists:get_value(root, SftpdOpts),
    file:del_dir_r(RootDir);
end_per_testcase(real_path_links_root, Config) ->
    %% Workaround for buggy filelib:fold_files/5-6, we have to remove symlinks after test
    LinkTests = proplists:get_value(link_tests, Config),
    [delete_link_test(LinkTest, Config) || LinkTest <- LinkTests],
    ssh_cleanup(Config);
end_per_testcase(symlink_loop_root, Config) ->
    delete_symlink_loop(Config),
    ssh_cleanup(Config);
end_per_testcase(_TestCase, Config) ->
    ssh_cleanup(Config).

ssh_cleanup(Config) ->
    try
        ssh:stop_daemon(proplists:get_value(sftpd, Config))
    catch
        C:E:St ->
            ?CT_LOG("~p:~p~n~p", [C, E, St])
    end,
    {Cm, Channel} = proplists:get_value(sftp, Config),
    ssh_connection:close(Cm, Channel),
    ssh:close(Cm),
    ssh:stop().

%%--------------------------------------------------------------------
%% Test Cases --------------------------------------------------------
%%--------------------------------------------------------------------
open_close_file(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    FileName = filename:join(PrivDir, "test.txt"),
    {Cm, Channel} = proplists:get_value(sftp, Config),
    ReqId = 0,

    {ok, <<?SSH_FXP_HANDLE, ?UINT32(ReqId), Handle/binary>>, _} =
	open_file(FileName, Cm, Channel, ReqId,
		  ?ACE4_READ_DATA  bor ?ACE4_READ_ATTRIBUTES,
		  ?SSH_FXF_OPEN_EXISTING),

    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId),
	  ?UINT32(?SSH_FX_OK), _/binary>>, _} = close(Handle, ReqId,
						      Cm, Channel),
    NewReqId = ReqId + 1,
    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId),
	  ?UINT32(?SSH_FX_INVALID_HANDLE), _/binary>>, _} =
	close(Handle, ReqId, Cm, Channel),

    NewReqId1 = NewReqId + 1,
    %%  {ok, <<?SSH_FXP_STATUS, ?UINT32(NewReqId),  % Ver 6 we have 5
    %% 	   ?UINT32(?SSH_FX_FILE_IS_A_DIRECTORY), _/binary>>, _} =
    {ok, <<?SSH_FXP_STATUS, ?UINT32(NewReqId1),
	  ?UINT32(?SSH_FX_FAILURE), _/binary>>, _} =
	open_file(PrivDir, Cm, Channel, NewReqId1,
		  ?ACE4_READ_DATA  bor ?ACE4_READ_ATTRIBUTES,
		  ?SSH_FXF_OPEN_EXISTING).

ver3_open_flags(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    FileName = filename:join(PrivDir, "not_exist.txt"),
    {Cm, Channel} = proplists:get_value(sftp, Config),
    ReqId = 0,
    
    {ok, <<?SSH_FXP_HANDLE, ?UINT32(ReqId), Handle/binary>>, _} =
	open_file_v3(FileName, Cm, Channel, ReqId,
		     ?SSH_FXF_CREAT bor ?SSH_FXF_TRUNC),
    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId),
	   ?UINT32(?SSH_FX_OK), _/binary>>, _} = close(Handle, ReqId,
						       Cm, Channel),
   
    NewFileName = filename:join(PrivDir, "not_exist2.txt"),
    NewReqId = ReqId + 1, 
    {ok, <<?SSH_FXP_HANDLE, ?UINT32(NewReqId), NewHandle/binary>>, _} =
     	open_file_v3(NewFileName, Cm, Channel, NewReqId,
    		     ?SSH_FXF_CREAT bor ?SSH_FXF_EXCL),
    {ok, <<?SSH_FXP_STATUS, ?UINT32(NewReqId),
    	   ?UINT32(?SSH_FX_OK), _/binary>>, _} = close(NewHandle, NewReqId,
    						       Cm, Channel),
    
    NewFileName1 = filename:join(PrivDir, "test.txt"),
    NewReqId1 = NewReqId + 1,
    {ok, <<?SSH_FXP_HANDLE, ?UINT32(NewReqId1), NewHandle1/binary>>, _} =
	open_file_v3(NewFileName1, Cm, Channel, NewReqId1,
		     ?SSH_FXF_READ bor ?SSH_FXF_WRITE bor ?SSH_FXF_APPEND),
     {ok, <<?SSH_FXP_STATUS, ?UINT32(NewReqId1),
	   ?UINT32(?SSH_FX_OK), _/binary>>, _} = close(NewHandle1, NewReqId1,
						       Cm, Channel).
    
%%--------------------------------------------------------------------
open_close_dir(Config) when is_list(Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    {Cm, Channel} = proplists:get_value(sftp, Config),
    FileName = filename:join(PrivDir, "test.txt"),
    ReqId = 0,

    {ok, <<?SSH_FXP_HANDLE, ?UINT32(ReqId), Handle/binary>>, _} =
	open_dir(PrivDir, Cm, Channel, ReqId),

    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId),
	  ?UINT32(?SSH_FX_OK), _/binary>>, _} = close(Handle, ReqId,
						      Cm, Channel),

    NewReqId = 1,
    case open_dir(FileName, Cm, Channel, NewReqId) of
	{ok, <<?SSH_FXP_STATUS, ?UINT32(NewReqId),
	      ?UINT32(?SSH_FX_NOT_A_DIRECTORY), _/binary>>, _} ->
	    %% Only if server is using vsn > 5.
	    ok;
	{ok, <<?SSH_FXP_STATUS, ?UINT32(NewReqId),
	      ?UINT32(?SSH_FX_FAILURE), _/binary>>, _} ->
	    ok
    end.

%%--------------------------------------------------------------------
read_file(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    FileName = filename:join(PrivDir, "test.txt"),
         {Cm, Channel} = proplists:get_value(sftp, Config),
    [begin
         R1 = req_id(),
         {ok, <<?SSH_FXP_HANDLE, ?UINT32(R1), Handle/binary>>, _} =
             open_file(FileName, Cm, Channel, R1, ?ACE4_READ_DATA bor ?ACE4_READ_ATTRIBUTES,
                       ?SSH_FXF_OPEN_EXISTING),
         R2 = req_id(),
         {ok, <<?SSH_FXP_DATA, ?UINT32(R2), ?UINT32(_Length), Data/binary>>, _} =
             read_file(Handle, 1000, 0, Cm, Channel, R2),
         {ok, Data} = file:read_file(FileName)
     end || _I <- lists:seq(0, ?MAX_HANDLES-1)],
    ReqId = req_id(),
    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId), ?UINT32(?SSH_FX_FAILURE),
           ?UINT32(MsgLen), Msg:MsgLen/binary,
           ?UINT32(LangTagLen), _LangTag:LangTagLen/binary>>, _} =
        open_file(FileName, Cm, Channel, ReqId, ?ACE4_READ_DATA bor ?ACE4_READ_ATTRIBUTES,
                  ?SSH_FXF_OPEN_EXISTING),
    ct:log("Message: ~s", [Msg]),
    ok.

%%--------------------------------------------------------------------
read_file_chunk_limit(Config) when is_list(Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    FileName = filename:join(PrivDir, "test2"),
    Length = ?SFTP_MAX_READ_SIZE + 1024,
    ok = file:write_file(FileName, binary:copy(<<0>>, Length)),

    ReqId = 0,
    {Cm, Channel} = proplists:get_value(sftp, Config),

    {ok, <<?SSH_FXP_HANDLE, ?UINT32(ReqId), Handle/binary>>, _} =
        open_file(FileName, Cm, Channel, ReqId,
                  ?ACE4_READ_DATA bor ?ACE4_READ_ATTRIBUTES,
                  ?SSH_FXF_OPEN_EXISTING),

    NewReqId = 1,

    {ok, <<?SSH_FXP_DATA, ?UINT32(NewReqId), ?UINT32(?SFTP_MAX_READ_SIZE),
           Data/binary>>, _} =
        read_file(Handle, Length, 0, Cm, Channel, NewReqId),

    Data = binary:copy(<<0>>, ?SFTP_MAX_READ_SIZE).

%%--------------------------------------------------------------------
max_path(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    FileName = filename:join(PrivDir, "test.txt"),
    {Cm, Channel} = proplists:get_value(sftp, Config),
    %% verify max_path limit
    LongFileName =
        filename:join(PrivDir,
                      "t" ++ lists:flatten(lists:duplicate(?MAX_PATH, "e")) ++ "st.txt"),
    {ok, _} = file:copy(FileName, LongFileName),
    ReqId1 = req_id(),
    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId1), ?UINT32(?SSH_FX_NO_SUCH_PATH),
	  _/binary>>, _} =
	open_file(LongFileName, Cm, Channel, ReqId1,
		  ?ACE4_READ_DATA  bor ?ACE4_READ_ATTRIBUTES,
		  ?SSH_FXF_OPEN_EXISTING).

%%--------------------------------------------------------------------
read_dir(Config) when is_list(Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    {Cm, Channel} = proplists:get_value(sftp, Config),
    [begin
         R1 = req_id(),
         {ok, <<?SSH_FXP_HANDLE, ?UINT32(R1), Handle/binary>>, _} =
             open_dir(PrivDir, Cm, Channel, R1),
         R2 = req_id(),
         ok = read_dir(Handle, Cm, Channel, R2)
     end || _I <- lists:seq(0, ?MAX_HANDLES-1)],
    ReqId = req_id(),
    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId), ?UINT32(?SSH_FX_FAILURE),
           ?UINT32(MsgLen), Msg:MsgLen/binary,
           ?UINT32(LangTagLen), _LangTag:LangTagLen/binary>>, _} =
        open_dir(PrivDir, Cm, Channel, ReqId),
    ct:log("Message: ~s", [Msg]),
    ok.

write_file(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    FileName = filename:join(PrivDir, "test.txt"),

    ReqId = 0,
    {Cm, Channel} = proplists:get_value(sftp, Config),

    {ok, <<?SSH_FXP_HANDLE, ?UINT32(ReqId), Handle/binary>>, _} =
	open_file(FileName, Cm, Channel, ReqId,
		  ?ACE4_WRITE_DATA  bor ?ACE4_WRITE_ATTRIBUTES,
		  ?SSH_FXF_OPEN_EXISTING),

    NewReqId = 1,
    Data =  list_to_binary("Write file test"),
    DataSize = byte_size(Data),
    {ok, <<?SSH_FXP_STATUS, ?UINT32(NewReqId), ?UINT32(?SSH_FX_OK),
	  _/binary>>, _}
	= write_file(Handle, Data, 0, Cm, Channel, NewReqId),

    {ok, <<Data:DataSize/binary, _/binary>>} = file:read_file(FileName).

%%--------------------------------------------------------------------
remove_file(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    FileName = filename:join(PrivDir, "test.txt"),
    ReqId = 0,
    {Cm, Channel} = proplists:get_value(sftp, Config),

    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId),
	   ?UINT32(?SSH_FX_OK), _/binary>>, _} =
	remove(FileName, Cm, Channel, ReqId),

    NewReqId = 1,
    %%  {ok, <<?SSH_FXP_STATUS, ?UINT32(NewReqId), % ver 6 we have 5
    %% 	  ?UINT32(?SSH_FX_FILE_IS_A_DIRECTORY ), _/binary>>, _} =

    {ok, <<?SSH_FXP_STATUS, ?UINT32(NewReqId),
	  ?UINT32(?SSH_FX_FAILURE), _/binary>>, _} =
	remove(PrivDir, Cm, Channel, NewReqId).

%%--------------------------------------------------------------------
rename_file(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    FileName = filename:join(PrivDir, "test.txt"),
    NewFileName = filename:join(PrivDir, "test1.txt"),
    LongFileName =
        filename:join(PrivDir,
                      "t" ++ lists:flatten(lists:duplicate(?MAX_PATH, "e")) ++ "st.txt"),
    {Cm, Channel} = proplists:get_value(sftp, Config),
    Version = 6,
    [begin
         case Action of
             {Code, AFile, BFile, Flags} ->
                 ReqId = req_id(),
                 ct:log("ReqId = ~p,~nCode = ~p,~nAFile = ~p,~nBFile = ~p,~nFlags = ~p",
                        [ReqId, Code, AFile, BFile, Flags]),
                 {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId), ?UINT32(Code), _/binary>>, _} =
                     rename(AFile, BFile, Cm, Channel, ReqId, Version, Flags);
             {file_copy, AFile, BFile} ->
                 {ok, _} = file:copy(AFile, BFile)
         end
     end ||
        Action <-
            [{?SSH_FX_OK, FileName, NewFileName, 0},
             {?SSH_FX_OK, NewFileName, FileName, ?SSH_FXP_RENAME_OVERWRITE},
             {file_copy, FileName, NewFileName},
             %% no overwrite
             {?SSH_FX_FILE_ALREADY_EXISTS, FileName, NewFileName, ?SSH_FXP_RENAME_NATIVE},
             {?SSH_FX_OP_UNSUPPORTED, FileName, NewFileName, ?SSH_FXP_RENAME_ATOMIC},
             %% max_path
             {?SSH_FX_NO_SUCH_PATH, FileName, LongFileName, 0}]],
    ok.

%%--------------------------------------------------------------------
mk_rm_dir(Config) when is_list(Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    {Cm, Channel} = proplists:get_value(sftp, Config),
    DirName = filename:join(PrivDir, "test"),
    ReqId = 0,
    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId), ?UINT32(?SSH_FX_OK),
	  _/binary>>, _} = mkdir(DirName, Cm, Channel, ReqId),

    NewReqId = 1,
    {ok, <<?SSH_FXP_STATUS, ?UINT32(NewReqId), ?UINT32(?SSH_FX_FILE_ALREADY_EXISTS),
	  _/binary>>, _} = mkdir(DirName, Cm, Channel, NewReqId),

    NewReqId1 = 2,
    {ok, <<?SSH_FXP_STATUS, ?UINT32(NewReqId1), ?UINT32(?SSH_FX_OK),
	    _/binary>>, _} = rmdir(DirName, Cm, Channel, NewReqId1),

    NewReqId2 = 3,
    {ok, <<?SSH_FXP_STATUS, ?UINT32(NewReqId2), ?UINT32(?SSH_FX_NO_SUCH_FILE),
	    _/binary>>, _} = rmdir(DirName, Cm, Channel, NewReqId2).

%%--------------------------------------------------------------------
real_path(Config) when is_list(Config) ->
    case os:type() of
	{win32, _} ->
	    {skip,  "Not a relevant test on windows"};
	_ ->
	    ReqId = 0,
	    {Cm, Channel} = proplists:get_value(sftp, Config),
	    PrivDir = proplists:get_value(priv_dir, Config),
	    TestDir = filename:join(PrivDir, "ssh_test"),
	    ok = file:make_dir(TestDir),

	    OrigPath = filename:join(TestDir, ".."),

	    {ok, <<?SSH_FXP_NAME, ?UINT32(ReqId), ?UINT32(_), ?UINT32(Len),
	     Path:Len/binary, _/binary>>, _}
		= real_path(OrigPath, Cm, Channel, ReqId),

	    RealPath = filename:absname(binary_to_list(Path)),
	    AbsPrivDir = filename:absname(PrivDir),

	    ct:log("Path: ~p PrivDir: ~p~n", [RealPath, AbsPrivDir]),

            true = RealPath == AbsPrivDir,

            %% Without root, symlinks are resolved like realpath(3).
            Link = filename:join(PrivDir, "l"),
            ok = file:make_symlink(TestDir, Link),
            RealPathOf = fun(P, R) ->
                                 {ok, <<?SSH_FXP_NAME, ?UINT32(R), ?UINT32(_), ?UINT32(L),
                                        RP:L/binary, _/binary>>, _} =
                                     real_path(P, Cm, Channel, R),
                                 RP
                         end,
            try
                RealTestDir = RealPathOf(TestDir, ReqId + 1),
                RealTestDir = RealPathOf(Link, ReqId + 2),
                Path = RealPathOf(filename:join(Link, ".."), ReqId + 3)
            after
                file:delete(Link)
            end
    end.

%%--------------------------------------------------------------------
real_path_root(Config) when is_list(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    Tests =
        [{filename:join("/", below_root),          "/below_root"},
         {filename:join("/", "."),                 "/"},
         {filename:join(["/", "..", above_root]),   no_such_file},
         %% .. is clamped at root (like OpenSSH sftp_realpath)
         {filename:join(["/", "..", below_root]),  "/below_root"},
         {filename:join(["/", "..", "..", ".."]),  "/"},
         {"below_root",                            "/below_root"},
         {".",                                     "/"},
         {filename:join("..", above_root),          no_such_file},
         {filename:join("..", below_root),         "/below_root"},
         %% .. clamping with trailing slash
         {"/../",                                  "/"},
         {"/../../../",                            "/"},
         {"../../",                                "/"},
         {"/below_root_dir/../../",                "/"},
         {"/../below_root_dir/",                   "/below_root_dir"},
         {"/below_root_dir/../../below_root_dir/", "/below_root_dir"},
         %% above_root_dir exists next to root, but not below it (escape
         %% guard, also holds without clamping)
         {"/../above_root_dir/",                    no_such_file},
         {"../../above_root_dir/",                  no_such_file}],
    [verify_realpath(Cm, Channel, ReqId, Path, Expected) ||
        {ReqId, {Path, Expected}} <- lists:enumerate(0, Tests)],
    ok.

%%--------------------------------------------------------------------
real_path_links_root(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    LinkTests = proplists:get_value(link_tests, Config),
    [prep_link_test(LinkTest, Config) || LinkTest <- LinkTests],
    [verify_realpath(Cm, Channel, ReqId, filename:join("/", Name), Expected) ||
        {ReqId, #link_test{name = Name, expected = Expected}} <-
            lists:enumerate(0, LinkTests)],
    %% Client supplied .. after a symlink pointing at the file system
    %% root must neither escape nor crash the server
    verify_realpath(Cm, Channel, length(LinkTests), "/abs_to_fs_root/../..",
                    no_such_file).

%%--------------------------------------------------------------------
links(Config) when is_list(Config) ->
    case os:type() of
        {win32, _} ->
            {skip, "Links are not fully supported by windows"};
        _ ->
            Sftp = proplists:get_value(sftp, Config),
            PrivDir = string:trim(proplists:get_value(priv_dir, Config), trailing, "/"),
            LinkPath = filename:join(".", "link"),

            AbsBelowCwd = filename:join(PrivDir, "file"),
            links_helper(Sftp, PrivDir, 0, LinkPath, AbsBelowCwd, AbsBelowCwd, AbsBelowCwd, AbsBelowCwd),

            AbsAtCwd = PrivDir,
            links_helper(Sftp, PrivDir, 1, LinkPath, AbsAtCwd, AbsAtCwd, AbsAtCwd, AbsAtCwd),

            AbsAboveCwd = filename:join([PrivDir, "..", "file"]),
            AbsAboveCwdExpected = filename:join(filename:dirname(PrivDir), "file"),
            links_helper(Sftp, PrivDir, 2, LinkPath, AbsAboveCwd, AbsAboveCwdExpected, AbsAboveCwd, AbsAboveCwdExpected),

            RelBelowCwd = filename:join(".", "file"),
            RelBelowCwdExpected = AbsBelowCwd,
            links_helper(Sftp, PrivDir, 3, LinkPath, RelBelowCwd, RelBelowCwdExpected, RelBelowCwd, RelBelowCwdExpected),

            RelAtCwd = ".",
            RelAtCwdExpected = AbsAtCwd,
            links_helper(Sftp, PrivDir, 4, LinkPath, RelAtCwd, RelAtCwdExpected, RelAtCwd, RelAtCwdExpected),

            RelAboveCwd = filename:join("..", "file"),
            RelAboveCwdExpected = AbsAboveCwdExpected,
            links_helper(Sftp, PrivDir, 5, LinkPath, RelAboveCwd, RelAboveCwdExpected, RelAboveCwd, RelAboveCwdExpected)
    end.

%%--------------------------------------------------------------------
links_root(Config) when is_list(Config) ->
    case os:type() of
        {win32, _} ->
            {skip, "Links are not fully supported by windows"};
        _ ->
            Sftp = proplists:get_value(sftp, Config),
            PrivDir = proplists:get_value(priv_dir, Config),
            Root = filename:join(PrivDir, links_root),
            LinkPath = filename:join("/", "link"),

            AbsBelowRoot = filename:join(Root, "file"),
            AbsBelowRootClient = filename:join("/", "file"),
            links_helper(Sftp, Root, 0, LinkPath, AbsBelowRoot, AbsBelowRoot, AbsBelowRootClient, AbsBelowRootClient),

            AbsAtRoot = Root,
            AbsAtRootExpected = AbsAtRoot,
            links_helper(Sftp, Root, 1, LinkPath, AbsAtRoot, AbsAtRootExpected, "/", "/"),

            AbsAboveRoot = filename:join(PrivDir, "file"),
            AbsAboveRootExpected = AbsAtRootExpected,
            AbsAboveRootClient = filename:join("/", ".."),
            links_helper(Sftp, Root, 2, LinkPath, AbsAboveRoot, AbsAboveRootExpected, AbsAboveRootClient, "/"),

            RelBelowRoot = filename:join(".", "file"),
            RelBelowRootExpected = filename:join(Root, "file"),
            RelBelowRootClient = RelBelowRoot,
            RelBelowRootClientExpected = AbsBelowRootClient,
            links_helper(Sftp, Root, 3, LinkPath, RelBelowRoot, RelBelowRootExpected, RelBelowRootClient, RelBelowRootClientExpected),

            RelAtRoot = ".",
            RelAtRootExpected = Root,
            links_helper(Sftp, Root, 4, LinkPath, RelAtRoot, RelAtRootExpected, ".", "/"),

            RelAboveRoot = "../file",
            RelAboveRootExpected = Root,
            RelAboveRootClient = filename:join("..", "file"),
            links_helper(Sftp, Root, 5, LinkPath, RelAboveRoot, RelAboveRootExpected, RelAboveRootClient, "/")
    end.

links_helper({Cm, Channel}, Root, ReqId0, LinkPath, RawTarget, RawExpected, ClientTarget, ClientExpected) ->
    ?CT_LOG("RawTarget: ~p, RawExpected: ~p~nClientTarget: ~p, ClientExpected: ~p~n",
            [RawTarget, RawExpected, ClientTarget, ClientExpected]),

    ReqId1 = ReqId0 * 3,
    LinkLocation = filename:join(Root, "link"),
    ok = file:make_symlink(RawTarget, LinkLocation),
    try
        {ok, <<?SSH_FXP_NAME, ?UINT32(ReqId1), ?UINT32(_),
               ?UINT32(Len1), ClientActualB1:Len1/binary, _/binary>>, _} =
            read_link(LinkPath, Cm, Channel, ReqId1),
        ClientActual1 = binary_to_list(ClientActualB1),
        ClientExpected = ClientActual1,

        ok = file:delete(LinkLocation),

        ReqId2 = ReqId1 + 1,
        {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId2),
               ?UINT32(?SSH_FX_OK), _/binary>>, _} =
            create_link(LinkPath, ClientTarget, Cm, Channel, ReqId2),

        {ok, RawActual} = file:read_link(LinkLocation),
        RawExpected = string:trim(RawActual, trailing, "/"),

        ReqId3 = ReqId2 + 1,
        {ok, <<?SSH_FXP_NAME, ?UINT32(ReqId3), ?UINT32(_),
               ?UINT32(Len3), ClientActualB2:Len3/binary, _/binary>>, _} =
            read_link(LinkPath, Cm, Channel, ReqId3),
        ClientActual2 = binary_to_list(ClientActualB2),
        ClientExpected = ClientActual2
    after
        file:delete(LinkLocation)
    end.

%%--------------------------------------------------------------------
retrieve_attributes(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    FileName = filename:join(PrivDir, "test.txt"),
    ReqId = 0,
    {Cm, Channel} = proplists:get_value(sftp, Config),

    {ok, FileInfo} = file:read_file_info(FileName),

    AttrValues =
	retrive_attributes(FileName, Cm, Channel, ReqId),

    Type =  encode_file_type(FileInfo#file_info.type),
    Size = FileInfo#file_info.size,
    Owner = FileInfo#file_info.uid,
    Group =  FileInfo#file_info.gid,
    Permissions = FileInfo#file_info.mode,
    Atime =  calendar:datetime_to_gregorian_seconds(
	       erlang:localtime_to_universaltime(FileInfo#file_info.atime))
	-  ?UNIX_EPOCH,
    Mtime =  calendar:datetime_to_gregorian_seconds(
	       erlang:localtime_to_universaltime(FileInfo#file_info.mtime))
	-  ?UNIX_EPOCH,
    Ctime =  calendar:datetime_to_gregorian_seconds(
	       erlang:localtime_to_universaltime(FileInfo#file_info.ctime))
	-  ?UNIX_EPOCH,

    lists:foreach(fun(Value) ->
			  <<?UINT32(Flags), _/binary>> = Value,
			  true = ?is_set(?SSH_FILEXFER_ATTR_SIZE,
					Flags),
			  true = ?is_set(?SSH_FILEXFER_ATTR_PERMISSIONS,
					Flags),
			  true = ?is_set(?SSH_FILEXFER_ATTR_ACCESSTIME,
					Flags),
			  true = ?is_set(?SSH_FILEXFER_ATTR_CREATETIME,
					Flags),
			  true = ?is_set(?SSH_FILEXFER_ATTR_MODIFYTIME,
					Flags),
			  true = ?is_set(?SSH_FILEXFER_ATTR_OWNERGROUP,
					 Flags),
			  false = ?is_set(?SSH_FILEXFER_ATTR_ACL,
					Flags),
			  false = ?is_set(?SSH_FILEXFER_ATTR_SUBSECOND_TIMES,
					Flags),
			  false = ?is_set(?SSH_FILEXFER_ATTR_BITS,
					Flags),
			  false = ?is_set(?SSH_FILEXFER_ATTR_EXTENDED,
					Flags),

			  <<?UINT32(_Flags), ?BYTE(Type),
			   ?UINT64(Size),
			   ?UINT32(OwnerLen), BinOwner:OwnerLen/binary,
			   ?UINT32(GroupLen), BinGroup:GroupLen/binary,
			   ?UINT32(Permissions),
			   ?UINT64(Atime),
			   ?UINT64(Ctime),
			   ?UINT64(Mtime)>> = Value,

			  Owner = list_to_integer(binary_to_list(BinOwner)),
			  Group =  list_to_integer(binary_to_list(BinGroup))
		  end, AttrValues).

%%--------------------------------------------------------------------
set_attributes(Config) when is_list(Config) ->
    case os:type() of
	{win32, _} ->
	    {skip,  "Known error bug in erts file:read_file_info"};
	_ ->
	    PrivDir =  proplists:get_value(priv_dir, Config),
	    FileName = filename:join(PrivDir, "test.txt"),
	    ReqId = 0,
	    {Cm, Channel} = proplists:get_value(sftp, Config),

	    {ok, FileInfo} = file:read_file_info(FileName),

	    OrigPermissions = FileInfo#file_info.mode,
	    Permissions = not_default_permissions(),

	    Flags = ?SSH_FILEXFER_ATTR_PERMISSIONS,

	    Atters = [?uint32(Flags), ?byte(?SSH_FILEXFER_TYPE_REGULAR),
		      ?uint32(Permissions)],

	    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId),
		   ?UINT32(?SSH_FX_OK), _/binary>>, _} =
		set_attributes_file(FileName, Atters, Cm, Channel, ReqId),

	    {ok, NewFileInfo} = file:read_file_info(FileName),
	    NewPermissions = NewFileInfo#file_info.mode,

	    %% Can not test that NewPermissions = Permissions as
	    %% on Unix platforms, other bits than those listed in the
	    %% API may be set.
	    ct:log("Org: ~p New: ~p~n", [OrigPermissions, NewPermissions]),
	    true = OrigPermissions =/= NewPermissions,

	    ct:log("Try to open the file"),
	    NewReqId = 2,
	    {ok, <<?SSH_FXP_HANDLE, ?UINT32(NewReqId), Handle/binary>>, _} =
		open_file(FileName, Cm, Channel, NewReqId,
			  ?ACE4_READ_DATA bor ?ACE4_WRITE_ATTRIBUTES,
			  ?SSH_FXF_OPEN_EXISTING),

	    NewAtters = [?uint32(Flags), ?byte(?SSH_FILEXFER_TYPE_REGULAR),
			 ?uint32(OrigPermissions)],

	    NewReqId1 = 3,

	    ct:log("Set original permissions on the now open file"),

	    {ok, <<?SSH_FXP_STATUS, ?UINT32(NewReqId1),
		   ?UINT32(?SSH_FX_OK), _/binary>>, _} =
		set_attributes_open_file(Handle, NewAtters, Cm, Channel, NewReqId1),

	    {ok, NewFileInfo1} = file:read_file_info(FileName),
	    OrigPermissions = NewFileInfo1#file_info.mode
    end.

%%--------------------------------------------------------------------
ver3_rename(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    FileName = filename:join(PrivDir, "test.txt"),
    NewFileName = filename:join(PrivDir, "test1.txt"),
    ReqId = 0,
    {Cm, Channel} = proplists:get_value(sftp, Config),

    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId),
	  ?UINT32(?SSH_FX_OK), _/binary>>, _} =
	rename(FileName, NewFileName, Cm, Channel, ReqId, 3, 0).

%%--------------------------------------------------------------------
relpath(Config) when is_list(Config) ->
    ReqId = 0,
    {Cm, Channel} = proplists:get_value(sftp, Config),

    case os:type() of
	{win32, _} ->
	    {skip,  "Not a relevant test on windows"};
	_ ->
	    {ok, <<?SSH_FXP_NAME, ?UINT32(ReqId), ?UINT32(_), ?UINT32(Len),
		  Root:Len/binary, _/binary>>, _}
		= real_path("/..", Cm, Channel, ReqId),

	    <<"/">> = Root,

	    {ok, <<?SSH_FXP_NAME, ?UINT32(ReqId), ?UINT32(_), ?UINT32(Len),
		  Path:Len/binary, _/binary>>, _}
		= real_path("/usr/bin/../..", Cm, Channel, ReqId),
	    Root = Path
    end.

ver6_basic(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    %FileName = filename:join(PrivDir, "test.txt"),
    {Cm, Channel} = proplists:get_value(sftp, Config),
    ReqId = 0,
    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId),  % Ver 6 we have 5
	   ?UINT32(?SSH_FX_FILE_IS_A_DIRECTORY), _/binary>>, _} =
	open_file(PrivDir, Cm, Channel, ReqId,
		  ?ACE4_READ_DATA  bor ?ACE4_READ_ATTRIBUTES,
		  ?SSH_FXF_OPEN_EXISTING).

%%--------------------------------------------------------------------
access_outside_root(Config) when is_list(Config) ->
    PrivDir  =  proplists:get_value(priv_dir, Config),
    BaseDir  = filename:join(PrivDir, ?FUNCTION_NAME),
    %% A file outside the tree below RootDir which is BaseDir/a
    %% Make the file  BaseDir/bad :
    BadFilePath = filename:join([BaseDir, "bad.txt"]),
    ok = file:write_file(BadFilePath, <<>>),
    FileInSiblingDir = filename:join([BaseDir, a2, "secret.txt"]),
    ok = filelib:ensure_dir(FileInSiblingDir),
    ok = file:write_file(FileInSiblingDir, <<"secret">>),
    TestFolderStructure = ~"""
         PrivDir
         |-- access_outside_root (BaseDir)
         |   |-- a (RootDir folder)
         |   |   |-- b (CWD folder)
         |   |   +-- a2 (created later, same name as sibling folder)
         |   |       |-- secret.txt ("inside")
         |   |       +-- inside_only.txt
         |   |-- a2 (sibling folder with name prefix equal to RootDir)
         |   |   +-- secret.txt
         |   +-- bad.txt
    """,
    ?CT_LOG("TestFolderStructure = ~n~s", [TestFolderStructure]),
    {Cm, Channel} = proplists:get_value(sftp, Config),
    %% Try to access a file parallel to the RootDir using parent traversal:
    try_access("/../bad.txt",   Cm, Channel, 0),
    %% Try to access the same file via the CWD which is /b relative to the RootDir:
    try_access("../../bad.txt", Cm, Channel, 1),
    %% Try to access sibling folder name prefixed with root dir
    try_access("/../a2/secret.txt", Cm, Channel, 2),
    try_access("../../a2/secret.txt", Cm, Channel, 3),
    %% Trailing slash: the sibling folder a2 must not be reachable either
    [expect_status(?SSH_FX_NO_SUCH_FILE, fun(R) -> open_dir(P, Cm, Channel, R) end)
     || P <- ["/../a2/", "../../a2/"]],
    %% When a2 also exists below RootDir, .. is clamped at RootDir and
    %% the a2 below RootDir is used, never the sibling one
    InsideFile = filename:join([BaseDir, a, a2, "secret.txt"]),
    ok = filelib:ensure_dir(InsideFile),
    ok = file:write_file(InsideFile, <<"inside">>),
    ok = file:write_file(filename:join([BaseDir, a, a2, "inside_only.txt"]), <<>>),
    [begin
         DirHandle = expect_handle(fun(R) -> open_dir(P, Cm, Channel, R) end),
         ReadDirId = next_reqid(),
         {ok, <<?SSH_FXP_NAME, ?UINT32(ReadDirId), Names/binary>>, _} =
             read_dir_reply(DirHandle, Cm, Channel, ReadDirId),
         %% Only the a2 below RootDir has this file
         {_, _} = binary:match(Names, <<"inside_only.txt">>),
         expect_status(?SSH_FX_OK, fun(R) -> close(DirHandle, R, Cm, Channel) end)
     end || P <- ["/../a2/", "../../a2/"]],
    [begin
         Handle = expect_handle(
                    fun(R) ->
                            open_file(P, Cm, Channel, R,
                                      ?ACE4_READ_DATA bor ?ACE4_READ_ATTRIBUTES,
                                      ?SSH_FXF_OPEN_EXISTING)
                    end),
         ReadId = next_reqid(),
         {ok, <<?SSH_FXP_DATA, ?UINT32(ReadId), ?UINT32(_), "inside">>, _} =
             read_file(Handle, 100, 0, Cm, Channel, ReadId),
         expect_status(?SSH_FX_OK, fun(R) -> close(Handle, R, Cm, Channel) end)
     end || P <- ["/../a2/secret.txt", "../../a2/secret.txt", "/../../a2/../a2/secret.txt"]],
    ok.

relative_root(Config) when is_list(Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    %% ClientUserDir = filename:join(PrivDir, nopubkey),
    SystemDir = filename:join(proplists:get_value(priv_dir, Config), system),
    Options = [{system_dir, SystemDir},
               {user_dir, PrivDir},
               {user_passwords,[{?USER, ?PASSWD}]},
               {pwdfun, fun(_,_) -> true end}],
    RootDir = "a/b",
    SubSystems = [ssh_sftpd:subsystem_spec([{root, RootDir}])],
    ExpectedErrMsg = "SFTP root option must be an absolute path, got: \"" ++ RootDir ++ "\"",
    ?assertMatch(
       {error, {eoptions,
                {{subsystems, {"sftp", {ssh_sftpd,[{root, RootDir}]}}},
                 ExpectedErrMsg}}},
       ssh:daemon(0, [{subsystems, SubSystems}|Options])),
    ok.

try_access(Path, Cm, Channel, ReqId) ->
    Return =
        open_file(Path, Cm, Channel, ReqId,
                  ?ACE4_READ_DATA bor ?ACE4_READ_ATTRIBUTES,
                  ?SSH_FXF_OPEN_EXISTING),
    ?CT_LOG("Try open ~p -> ~w",[Path,Return]),
    case Return of
        {ok, <<?SSH_FXP_HANDLE, ?UINT32(ReqId), _Handle0/binary>>, _} ->
            ?CT_LOG("Got the unexpected ?SSH_FXP_HANDLE",[]),
            ct:fail("Could open a file outside the root tree!");
        {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId), ?UINT32(?SSH_FX_NO_SUCH_FILE), _Rest/binary>>, <<>>} ->
            ?CT_LOG("Got the expected SSH_FX_NO_SUCH_FILE status", []),
            ok;
        {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId), ?UINT32(Code), Rest/binary>>, <<>>} ->
            case Rest of
                <<?UINT32(Len), Txt:Len/binary, _/binary>> ->
                    ct:fail("Got unexpected SSH_FX_code: ~p (~p)",[Code,Txt]);
                _ ->
                    ct:fail("Got unexpected SSH_FX_code: ~p",[Code])
            end;
        _ ->
            ct:fail("Completely unexpected return: ~p", [Return])
    end.

%%--------------------------------------------------------------------
root_with_cwd(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    RootDir = filename:join(PrivDir, root_with_cwd),
    CWD     = filename:join(RootDir, home),
    FileName = "root_with_cwd.txt",
    FilePath = filename:join(CWD, FileName),
    ok = filelib:ensure_dir(FilePath),
    {Cm, Channel} = proplists:get_value(sftp, Config),

    %% repeat procedure to make sure uniq file handles are generated
    FileHandles =
        [begin
             ReqIdStr = integer_to_list(ReqId),
             ok = file:write_file(FilePath ++ ReqIdStr, <<>>),
             {ok, <<?SSH_FXP_HANDLE, ?UINT32(ReqId), Handle/binary>>, _} =
                 open_file(FileName ++ ReqIdStr, Cm, Channel, ReqId,
                           ?ACE4_READ_DATA  bor ?ACE4_READ_ATTRIBUTES,
                           ?SSH_FXF_OPEN_EXISTING),
             Handle
         end ||
            ReqId <- lists:seq(0,2)],
    ?assertEqual(length(FileHandles),
                 length(lists:uniq(FileHandles))),
    %% create a gap in file handles
    [_, MiddleHandle, _] = FileHandles,
    close(MiddleHandle, 3, Cm, Channel),

    %% check that gap in file handles is is re-used
    GapReqId = 4,
    {ok, <<?SSH_FXP_HANDLE, ?UINT32(GapReqId), MiddleHandle/binary>>, _} =
        open_file(FileName ++ integer_to_list(1), Cm, Channel, GapReqId,
                  ?ACE4_READ_DATA  bor ?ACE4_READ_ATTRIBUTES,
                  ?SSH_FXF_OPEN_EXISTING),
    ok.

%%--------------------------------------------------------------------
relative_path(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    FileName = "test_relative_path.txt",
    FilePath = filename:join(PrivDir, FileName),
    ok = filelib:ensure_dir(FilePath),
    ok = file:write_file(FilePath, <<>>),
    {Cm, Channel} = proplists:get_value(sftp, Config),
    ReqId = 0,
    {ok, <<?SSH_FXP_HANDLE, ?UINT32(ReqId), _Handle/binary>>, _} =
        open_file(FileName, Cm, Channel, ReqId,
                  ?ACE4_READ_DATA  bor ?ACE4_READ_ATTRIBUTES,
                  ?SSH_FXF_OPEN_EXISTING).

%%--------------------------------------------------------------------
open_file_dir_v5(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    FileName = "open_file_dir_v5",
    FilePath = filename:join(PrivDir, FileName),
    ok = filelib:ensure_dir(FilePath),
    ok = file:make_dir(FilePath),
    {Cm, Channel} = proplists:get_value(sftp, Config),
    ReqId = 0,
    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId),
	   ?UINT32(?SSH_FX_FAILURE), _/binary>>, _} =
        open_file(FileName, Cm, Channel, ReqId,
                  ?ACE4_READ_DATA  bor ?ACE4_READ_ATTRIBUTES,
                  ?SSH_FXF_OPEN_EXISTING).

%%--------------------------------------------------------------------
open_file_dir_v6(Config) when is_list(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    FileName = "open_file_dir_v6",
    FilePath = filename:join(PrivDir, FileName),
    ok = filelib:ensure_dir(FilePath),
    ok = file:make_dir(FilePath),
    {Cm, Channel} = proplists:get_value(sftp, Config),
    ReqId = 0,
    {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId),
	   ?UINT32(?SSH_FX_FILE_IS_A_DIRECTORY), _/binary>>, _} =
        open_file(FileName, Cm, Channel, ReqId,
                  ?ACE4_READ_DATA  bor ?ACE4_READ_ATTRIBUTES,
                  ?SSH_FXF_OPEN_EXISTING).

%%--------------------------------------------------------------------
access_attributes_outside_root(Config) when is_list(Config) ->
    Sftpd = proplists:get_value(sftpd, Config),
    {ok, DaemonInfo} = ssh:daemon_info(Sftpd),
    DaemonOpts = proplists:get_value(options, DaemonInfo),
    Subsystems = proplists:get_value(subsystems, DaemonOpts),
    {_, {_, SftpdOpts}} = lists:keyfind("sftp", 1, Subsystems),
    RootDir = proplists:get_value(root, SftpdOpts),

    TargetName = "target-" ++ filename:basename(RootDir) ++ ".txt",
    InsideRootFile = filename:join([RootDir, "tmp", TargetName]),
    ok = file:make_dir(filename:dirname(InsideRootFile)),
    ok = file:write_file(InsideRootFile, <<"inside root">>),
    {ok, InsideRootFileInfo} = file:read_file_info(InsideRootFile),
    InsideRootFileMode = InsideRootFileInfo#file_info.mode,

    OutsideRootFile = filename:join("/tmp", TargetName),
    ok = file:write_file(OutsideRootFile, <<"outside root">>),
    try
        {ok, OutsideRootFileInfo} = file:read_file_info(OutsideRootFile),
        OutsideRootFileMode = OutsideRootFileInfo#file_info.mode,

        {Cm, Channel} = proplists:get_value(sftp, Config),
        ReqId0 = 0,
        {ok, <<?SSH_FXP_HANDLE, ?UINT32(ReqId0), Handle/binary>>, _} =
            open_file(OutsideRootFile, Cm, Channel, ReqId0,
                      ?ACE4_READ_DATA bor ?ACE4_WRITE_ATTRIBUTES,
                      ?SSH_FXF_OPEN_EXISTING),

        Attrs = [?uint32(?SSH_FILEXFER_ATTR_PERMISSIONS), ?byte(?SSH_FILEXFER_TYPE_REGULAR),
                 ?uint32(not_default_permissions())],

        ReqId1 = 1,
        {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId1), ?UINT32(?SSH_FX_OK), _/binary>>, _} =
            set_attributes_open_file(Handle, Attrs, Cm, Channel, ReqId1),

        {ok, NewOutsideRootFileInfo} = file:read_file_info(OutsideRootFile),
        NewOutsideRootFileMode = NewOutsideRootFileInfo#file_info.mode,
        ?assertEqual(OutsideRootFileMode, NewOutsideRootFileMode),

        {ok, NewInsideRootFileInfo} = file:read_file_info(InsideRootFile),
        NewInsideRootFileMode = NewInsideRootFileInfo#file_info.mode,
        ?assertNotEqual(InsideRootFileMode, NewInsideRootFileMode)
    after
        file:delete(OutsideRootFile)
    end.

%%--------------------------------------------------------------------
extended_data_no_infinite_loop(Config) when is_list(Config) ->
    %% Regression test for CVE-2026-54886, sending extended data to ssh_sftpd.erl
    %% caused an infinite loop
    {Cm, Channel} = proplists:get_value(sftp, Config),
    ok = ssh_connection:send(Cm, Channel, 1, <<"trigger">>),

    Data = <<?UINT32(5), ?SSH_FXP_INIT, ?UINT32(6)>>,
    ok = ssh_connection:send(Cm, Channel, Data),
    {ok, <<?SSH_FXP_VERSION, ?UINT32(_Version), _/binary>>, _} = reply(Cm, Channel).

%%--------------------------------------------------------------------
ops(Config) when is_list(Config) ->
    case os:type() of
        {win32, _} ->
            {skip, "Links are not fully supported by windows"};
        _ ->
            PrivDir = proplists:get_value(priv_dir, Config),
            Root = filename:join(PrivDir, ?FUNCTION_NAME),
            file:make_dir(Root),
            run_ops(Config, Root, true)
    end.

%%--------------------------------------------------------------------
ops_root(Config) when is_list(Config) ->
    case os:type() of
        {win32, _} ->
            {skip, "Links are not fully supported by windows"};
        _ ->
            PrivDir = proplists:get_value(priv_dir, Config),
            Root = filename:join(PrivDir, ?FUNCTION_NAME),
            run_ops(Config, Root, false)
    end.

%%--------------------------------------------------------------------
%% follow_symlinks_outside_root: symlinks below root are followed out of
%% root, as without root (ops/1).
ops_root_follow(Config) when is_list(Config) ->
    Root = filename:join(proplists:get_value(priv_dir, Config), ?FUNCTION_NAME),
    try
        run_ops(Config, Root, true)
    after
        file:del_dir_r(Root)
    end.

%%--------------------------------------------------------------------
%% follow_symlinks_outside_root: .. after a symlink must not reach a
%% directory outside root that no symlink points to.
follow_outside_root_confined(Config) when is_list(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    PrivDir = proplists:get_value(priv_dir, Config),
    Root = filename:join(PrivDir, follow_outside_root_confined),
    Outside = filename:join(PrivDir, follow_confined_outside),
    Secret = filename:join(PrivDir, follow_confined_secret),
    SecretFile = filename:join(Secret, "secret"),
    ok = filelib:ensure_path(Outside),
    ok = filelib:ensure_path(Secret),
    ok = file:write_file(filename:join(Outside, "file"), <<"outside">>),
    ok = file:write_file(SecretFile, <<"secret">>),
    ok = file:make_symlink(Outside, filename:join(Root, "out")),
    try
        ?assertEqual(<<"outside">>, sftp_read("/out/file", Cm, Channel)),
        UpToFsRoot = lists:append(
                       lists:duplicate(length(filename:split(Outside)), "/..")),
        SecretDirs = ["/out/../follow_confined_secret",
                      "/out" ++ UpToFsRoot ++ Secret],
        Flags = ?SSH_FILEXFER_ATTR_PERMISSIONS,
        Probes =
            lists:append(
              [[{open, D ++ "/secret",
                 fun(P, R) -> open_file(P, Cm, Channel, R, ?ACE4_READ_DATA,
                                        ?SSH_FXF_OPEN_EXISTING) end},
                {stat, D ++ "/secret",
                 fun(P, R) -> retrive_attributes_file(P, Flags, Cm, Channel, R) end},
                {opendir, D,
                 fun(P, R) -> open_dir(P, Cm, Channel, R) end},
                {create, D ++ "/created",
                 fun(P, R) -> open_file(P, Cm, Channel, R, ?ACE4_WRITE_DATA,
                                        ?SSH_FXF_OPEN_OR_CREATE) end},
                {mkdir, D ++ "/new_dir",
                 fun(P, R) -> mkdir(P, Cm, Channel, R) end},
                {remove, D ++ "/secret",
                 fun(P, R) -> remove(P, Cm, Channel, R) end}]
               || D <- SecretDirs]),
        Results = [{Op, P, reply_status(F(P, R))}
                   || {Op, P, F} <- Probes, R <- [next_reqid()]],
        ?CT_LOG("Results: ~p~n", [Results]),
        ?assertEqual([], [Res || {_, _, Status} = Res <- Results,
                                 Status =/= ?SSH_FX_NO_SUCH_FILE]),
        ?assertEqual({ok, <<"secret">>}, file:read_file(SecretFile)),
        [?assertEqual({error, enoent},
                      file:read_link_info(filename:join(Secret, N)))
         || N <- ["created", "new_dir"]],
        ok
    after
        file:del_dir_r(Outside),
        file:del_dir_r(Secret),
        file:del_dir_r(Root)
    end.

%%--------------------------------------------------------------------
%% follow_symlinks_outside_root: non-boolean values are refused.
follow_outside_root_bad_value(Config) when is_list(Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    Root = filename:join(PrivDir, ?FUNCTION_NAME),
    ok = filelib:ensure_path(Root),
    try
        [?assertMatch({error, {eoptions, _}},
                      start_daemon([{root, Root}, {follow_symlinks_outside_root, V}], Config))
         || V <- [yes, "true", 1, undefined]],
        %% The option requires the root option: true without root is refused,
        %% the default false without root is accepted
        ?assertMatch({error, {eoptions, _}},
                     start_daemon([{follow_symlinks_outside_root, true}], Config)),
        [begin
             {ok, Sftpd} = start_daemon(Args, Config),
             ok = ssh:stop_daemon(Sftpd)
         end || Args <- [[{root, Root}, {follow_symlinks_outside_root, true}],
                         [{root, Root}, {follow_symlinks_outside_root, false}],
                         [{follow_symlinks_outside_root, false}]]],
        ok
    after
        file:del_dir_r(Root)
    end.

start_daemon(SftpdArgs, Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    Spec = ssh_sftpd:subsystem_spec(SftpdArgs),
    Res = ssh:daemon(0, [{system_dir, filename:join(PrivDir, system)},
                         {user_dir, PrivDir},
                         {user_passwords, [{?USER, ?PASSWD}]},
                         {pwdfun, fun(_, _) -> true end},
                         {subsystems, [Spec]}]),
    ?CT_LOG("sftpd args ~p: ~p", [SftpdArgs, Res]),
    Res.

%%--------------------------------------------------------------------
%% follow_symlinks_outside_root: REALPATH returns a client visible path
%% that resolves to the same file as the original path.
follow_outside_root_realpath(Config) when is_list(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    PrivDir = proplists:get_value(priv_dir, Config),
    Root = filename:join(PrivDir, follow_outside_root_realpath),
    Outside = filename:join(PrivDir, follow_realpath_outside),
    Other = filename:join(PrivDir, follow_realpath_other),
    ok = filelib:ensure_path(filename:join(Root, "dir")),
    ok = filelib:ensure_path(filename:join(Outside, "dir")),
    ok = filelib:ensure_path(Other),
    [ok = file:write_file(F, F) || F <- [filename:join(Outside, "file"),
                                         filename:join([Outside, "dir", "file"]),
                                         filename:join(Other, "file")]],
    ok = file:make_symlink(Outside, filename:join(Root, "out")),
    ok = file:make_symlink(filename:join(Outside, "file"), filename:join(Root, "flink")),
    ok = file:make_symlink("dir", filename:join(Root, "indir")),
    ok = file:make_symlink(Other, filename:join(Outside, "nested")),
    ok = file:make_symlink(filename:join(Outside, "dir"), filename:join(Other, "back")),
    try
        Expected = [{"/out",                        "/out"},
                    {"/out/dir",                    "/out/dir"},
                    {"/out/..",                     "/"},
                    {"/out/file",                   "/out/file"},
                    {"/out/nested",                 "/out/nested"},
                    {"/out/nested/..",              "/out"},
                    {"/out/nested/../..",           "/"},
                    {"/out/nested/../dir",          "/out/dir"},
                    {"/out/nested/file",            "/out/nested/file"},
                    {"/out/nested/back",            "/out/nested/back"},
                    {"/out/nested/back/..",         "/out/nested"},
                    {"/out/nested/back/../../..",   "/"},
                    {"/out/nested/back/file",       "/out/nested/back/file"},
                    {"/flink",                      "/flink"},
                    {"/indir/..",                   "/"},
                    {"/dir/../out/dir",             "/out/dir"},
                    {"/",                           "/"}],
        Stat = fun(P) ->
                       expect_attrs(fun(R) -> retrive_attributes_file(
                                                P, ?SSH_FILEXFER_ATTR_SIZE,
                                                Cm, Channel, R) end)
               end,
        Results = [{P, realpath_name(P, Cm, Channel)} || {P, _} <- Expected],
        ?CT_LOG("Results: ~p~n", [Results]),
        ?assertEqual(Expected, Results),
        [?assertEqual({P, Stat(P)}, {P, Stat(V)}) || {P, V} <- Results],
        ok
    after
        file:del_dir_r(Outside),
        file:del_dir_r(Other),
        file:del_dir_r(Root)
    end.

realpath_name(Path, Cm, Channel) ->
    R = next_reqid(),
    case real_path(Path, Cm, Channel, R) of
        {ok, <<?SSH_FXP_NAME, ?UINT32(R), ?UINT32(_), ?UINT32(Len),
               Name:Len/binary, _/binary>>, _} ->
            binary_to_list(Name);
        Other ->
            reply_status(Other)
    end.

%%--------------------------------------------------------------------
%% follow_symlinks_outside_root: READLINK returns the target as a client
%% visible path. A target with no visible path (the symlink itself leads
%% out of root) is refused.
follow_outside_root_readlink(Config) when is_list(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    PrivDir = proplists:get_value(priv_dir, Config),
    Root = filename:join(PrivDir, follow_outside_root_readlink),
    Outside = filename:join(PrivDir, follow_readlink_outside),
    Other = filename:join(PrivDir, follow_readlink_other),
    ok = filelib:ensure_path(filename:join([Outside, "dir", "sub"])),
    ok = filelib:ensure_path(Other),
    ok = file:write_file(filename:join([Outside, "dir", "marker"]), <<"outside_dir">>),
    ok = file:write_file(filename:join([Outside, "dir", "file"]), <<"dir_file">>),
    ok = file:write_file(filename:join(Outside, "file"), <<"outside_file">>),
    ok = file:write_file(filename:join(Root, "file"), <<"root_file">>),
    ok = file:make_symlink(filename:join(Root, "file"), filename:join(Root, "inlink")),
    ok = file:make_symlink(Outside, filename:join(Root, "out")),
    ok = file:make_symlink(filename:join(Outside, "dir"), filename:join(Outside, "x")),
    %% Admin targets climbing above root, and decoys where .. at root would
    %% lead if they were resolved as client paths
    ok = file:make_symlink("../follow_readlink_outside", filename:join(Root, "esc")),
    ok = file:make_symlink("../follow_outside_root_readlink/file", filename:join(Root, "back")),
    ok = filelib:ensure_path(filename:join(Root, "follow_readlink_outside")),
    ok = filelib:ensure_path(filename:join(Root, "follow_outside_root_readlink")),
    ok = file:write_file(filename:join([Root, "follow_outside_root_readlink", "file"]), <<"decoy">>),
    ok = file:make_symlink("dir", filename:join(Outside, "relx")),
    ok = file:make_symlink(Other, filename:join(Outside, "nested")),
    ok = file:make_symlink(filename:join(Outside, "dir"), filename:join(Other, "back")),
    %% Target through a further symlink (nested) that leads to a new tree
    ok = file:make_symlink(filename:join([Outside, "nested", "back"]), filename:join(Outside, "nlink")),
    %% a/../file is Outside/dir/file physically, Outside/file lexically
    ok = file:make_symlink(filename:join([Outside, "dir", "sub"]), filename:join(Outside, "a")),
    ok = file:make_symlink("a/../file", filename:join(Outside, "plink")),
    %% Unresolvable targets whose text without . and .. leads to a file
    ok = file:make_symlink("missing/../file", filename:join(Outside, "dotdot")),
    ok = file:make_symlink("file/.", filename:join(Root, "dotlink")),
    try
        %% A symlink created by the client, with a target through "out"
        expect_status(?SSH_FX_OK,
                      fun(R) -> create_link("/mk", "/out/dir", Cm, Channel, R) end),
        Expected = [{"/inlink",           "/file"},
                    {"/out/x",            "/out/dir"},
                    {"/out/relx",         "/out/dir"},
                    {"/out/nested/back",  "/out/dir"},
                    {"/out/nlink",        "/out/nested/back"},
                    {"/out/plink",        "/out/dir/file"},
                    {"/mk",               "/out/dir"},
                    {"/back",             "/file"},
                    {"/esc",              ?SSH_FX_PERMISSION_DENIED},
                    {"/out/dotdot",       ?SSH_FX_NO_SUCH_FILE},
                    {"/dotlink",          ?SSH_FX_NO_SUCH_FILE},
                    {"/out",              ?SSH_FX_PERMISSION_DENIED},
                    {"/out/nested",       ?SSH_FX_PERMISSION_DENIED}],
        Results = [{P, readlink_name(P, Cm, Channel)} || {P, _} <- Expected],
        ?CT_LOG("Results: ~p~n", [Results]),
        ?assertEqual(Expected, Results),
        [?assertEqual(nomatch, string:find(Name, PrivDir))
         || {_, Name} <- Results, is_list(Name)],
        %% A visible target is a canonical client path and leads to the same
        %% file or directory as the symlink (possibly under another visible name)
        Targets = [{P, Name} || {P, Name} <- Results, is_list(Name), P =/= "/inlink"],
        [?assertEqual({P, Name}, {P, realpath_name(Name, Cm, Channel)})
         || {P, Name} <- Targets],
        FileLinks = ["/out/plink", "/back"],
        [?assertEqual({P, sftp_read(P ++ "/marker", Cm, Channel)},
                      {P, sftp_read(Name ++ "/marker", Cm, Channel)})
         || {P, Name} <- Targets, not lists:member(P, FileLinks)],
        [?assertEqual({P, sftp_read(P, Cm, Channel)}, {P, sftp_read(Name, Cm, Channel)})
         || {P, Name} <- Targets, lists:member(P, FileLinks)],
        ?assertEqual(<<"outside_dir">>, sftp_read("/out/dir/marker", Cm, Channel)),
        ?assertEqual(<<"dir_file">>, sftp_read("/out/plink", Cm, Channel)),
        ok
    after
        file:del_dir_r(Outside),
        file:del_dir_r(Other),
        file:del_dir_r(Root)
    end.

readlink_name(Path, Cm, Channel) ->
    R = next_reqid(),
    case read_link(Path, Cm, Channel, R) of
        {ok, <<?SSH_FXP_NAME, ?UINT32(R), ?UINT32(_), ?UINT32(Len),
               Name:Len/binary, _/binary>>, _} ->
            binary_to_list(Name);
        Other ->
            reply_status(Other)
    end.

%%--------------------------------------------------------------------
%% follow_symlinks_outside_root: symlinks from outside root back into
%% root, and chains of symlinks outside root.
follow_outside_root_chains(Config) when is_list(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    PrivDir = proplists:get_value(priv_dir, Config),
    Root = filename:join(PrivDir, follow_outside_root_chains),
    Outside = filename:join(PrivDir, follow_chains_outside),
    Data = filename:join(PrivDir, follow_chains_data),
    Real = filename:join(Data, "real"),
    ok = filelib:ensure_path(filename:join(Root, "dir")),
    ok = filelib:ensure_path(Outside),
    ok = filelib:ensure_path(Real),
    ok = file:write_file(filename:join([Root, "dir", "df"]), <<"root_dir_file">>),
    ok = file:write_file(filename:join(Real, "rf"), <<"real_file">>),
    ok = file:write_file(filename:join(Data, "realfile"), <<"data_file">>),
    Links = [{Outside, filename:join(Root, "out")},
             {filename:join(Root, "dir"), filename:join(Outside, "back_in")},
             {Real, filename:join(Data, "l1")},
             {filename:join(Data, "l1"), filename:join(Root, "chain")},
             {filename:join(Data, "realfile"), filename:join(Data, "l2")},
             {filename:join(Data, "l2"), filename:join(Root, "fchain")},
             {filename:join(Root, "dir"), filename:join(Data, "l3")},
             {filename:join(Data, "l3"), filename:join(Root, "inchain")}],
    [ok = file:make_symlink(T, L) || {T, L} <- Links],
    try
        RealPaths = [{"/out/back_in",     "/dir"},
                     {"/out/back_in/..",  "/"},
                     {"/chain",           "/chain"},
                     {"/chain/rf",        "/chain/rf"},
                     {"/chain/..",        "/"},
                     {"/fchain",          "/fchain"},
                     {"/inchain",         "/dir"}],
        RealResults = [{P, realpath_name(P, Cm, Channel)} || {P, _} <- RealPaths],
        ?CT_LOG("REALPATH: ~p~n", [RealResults]),
        ?assertEqual(RealPaths, RealResults),

        Reads = [{"/out/back_in/df", <<"root_dir_file">>},
                 {"/chain/rf",       <<"real_file">>},
                 {"/fchain",         <<"data_file">>},
                 {"/inchain/df",     <<"root_dir_file">>},
                 {"/fchain/x",       ?SSH_FX_FAILURE},
                 {"/fchain/..",      ?SSH_FX_FAILURE}],
        ReadResults = [{P, sftp_read(P, Cm, Channel)} || {P, _} <- Reads],
        ?CT_LOG("Reads: ~p~n", [ReadResults]),
        ?assertEqual(Reads, ReadResults),

        %% The intermediate symlinks Data/l1, l2, l3 have no visible path
        ReadLinks = [{"/out/back_in", "/dir"},
                     {"/chain",       ?SSH_FX_PERMISSION_DENIED},
                     {"/fchain",      ?SSH_FX_PERMISSION_DENIED},
                     {"/inchain",     ?SSH_FX_PERMISSION_DENIED}],
        ReadLinkResults = [{P, readlink_name(P, Cm, Channel)} || {P, _} <- ReadLinks],
        ?CT_LOG("READLINK: ~p~n", [ReadLinkResults]),
        ?assertEqual(ReadLinks, ReadLinkResults),
        ok
    after
        file:del_dir_r(Outside),
        file:del_dir_r(Data),
        file:del_dir_r(Root)
    end.

%%--------------------------------------------------------------------
%% follow_symlinks_outside_root: a root path component replaced by a
%% symlink after the session is started must not be followed.
follow_outside_root_swapped_root(Config) when is_list(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    Base = proplists:get_value(swap_base, Config),
    Swap = filename:join(Base, "swap"),
    Evil = filename:join(Base, "evil"),
    ok = file:write_file(filename:join([Swap, "root", "file"]), <<"root_file">>),
    ?assertEqual(<<"root_file">>, sftp_read("/file", Cm, Channel)),
    ok = filelib:ensure_path(filename:join(Evil, "root")),
    ok = file:write_file(filename:join([Evil, "root", "file"]), <<"evil_file">>),
    ok = file:rename(Swap, filename:join(Base, "swap_old")),
    ok = file:make_symlink(Evil, Swap),
    try
        ?assertEqual(?SSH_FX_NO_SUCH_FILE, sftp_read("/file", Cm, Channel)),
        ?assertEqual(?SSH_FX_NO_SUCH_FILE, realpath_name("/", Cm, Channel)),
        ok
    after
        file:del_dir_r(Base)
    end.

%%--------------------------------------------------------------------
%% Without follow_symlinks_outside_root, a symlink pointing outside root
%% is not followed, and REALPATH and READLINK reply as before.
outward_link_root_unchanged(Config) when is_list(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    PrivDir = proplists:get_value(priv_dir, Config),
    Root = filename:join(PrivDir, outward_link_root_unchanged),
    Outside = filename:join(PrivDir, unchanged_outside),
    ok = filelib:ensure_path(Outside),
    ok = filelib:ensure_path(filename:join(Outside, "exists")),
    ok = file:write_file(filename:join(Outside, "file"), <<"outside_file">>),
    ok = file:make_symlink(Outside, filename:join(Root, "out")),
    ok = file:make_symlink(filename:join(Outside, "file"), filename:join(Root, "fout")),
    try
        ?assertEqual(?SSH_FX_NO_SUCH_FILE, realpath_name("/out", Cm, Channel)),
        ?assertEqual(?SSH_FX_NO_SUCH_FILE, sftp_read("/out/file", Cm, Channel)),
        [?assertEqual({P, ?SSH_FX_NO_SUCH_FILE},
                      {P, reply_status(retrive_attributes_file(
                                         P, ?SSH_FILEXFER_ATTR_PERMISSIONS,
                                         Cm, Channel, next_reqid()))})
         || P <- ["/out/x", "/fout/x"]],
        ?assertEqual("/", readlink_name("/out", Cm, Channel)),
        #ssh_xfer_attr{type = symlink} =
            expect_attrs(fun(R) -> retrive_attributes_file_or_link(
                                     "/out", ?SSH_FILEXFER_ATTR_PERMISSIONS,
                                     Cm, Channel, R) end),
        %% READLINK of client created symlinks through the outward symlink
        %% must not depend on what exists outside root
        [expect_status(?SSH_FX_OK,
                       fun(R) -> create_link(L, T, Cm, Channel, R) end)
         || {L, T} <- [{"/mk_exists", "/out/exists/z"},
                       {"/mk_missing", "/out/missing/z"}]],
        ?assertEqual({"/out/exists/z", "/out/missing/z"},
                     {readlink_name("/mk_exists", Cm, Channel),
                      readlink_name("/mk_missing", Cm, Channel)}),
        ok
    after
        file:del_dir_r(Outside),
        file:del_dir_r(Root)
    end.

%%--------------------------------------------------------------------
%% . and .. after a non-directory fail with enotdir, also as the last
%% path component, as in POSIX ("ls file/." and "ls file/..").
dot_after_file_root(Config) when is_list(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    PrivDir = proplists:get_value(priv_dir, Config),
    Root = filename:join(PrivDir, dot_after_file_root),
    ok = filelib:ensure_path(filename:join(Root, "dir")),
    ok = file:write_file(filename:join(Root, "file"), <<"root_file">>),
    ok = file:make_symlink(filename:join(Root, "file"), filename:join(Root, "inlink")),
    try
        Name = {reply, ?SSH_FXP_NAME},
        Attr = {reply, ?SSH_FXP_ATTRS},
        Hndl = {reply, ?SSH_FXP_HANDLE},
        Fail = ?SSH_FX_FAILURE,
        check_path_ops(
          [%% Last component after a file
           {"/file/.",       [Fail, Fail, Fail, Fail]},
           {"/file/..",      [Fail, Fail, Fail, Fail]},
           {"/inlink/.",     [Fail, Fail, Fail, Fail]},
           {"/inlink/..",    [Fail, Fail, Fail, Fail]},
           %% More components after a file
           {"/file/./x",     [Fail, Fail, Fail, Fail]},
           {"/file/../x",    [Fail, Fail, Fail, Fail]},
           %% After a directory . and .. work as before
           {"/dir/.",        [Name, Attr, Hndl, Fail]},
           {"/dir/..",       [Name, Attr, Hndl, Fail]},
           {"/dir/../file",  [Name, Attr, Fail, Hndl]}], Cm, Channel)
    after
        file:del_dir_r(Root)
    end.

%% Expected is [{Path, [Realpath, Stat, Opendir, Open]}] replies
check_path_ops(Expected, Cm, Channel) ->
    Attrs = ?SSH_FILEXFER_ATTR_PERMISSIONS,
    Ops = [fun(P, R) -> real_path(P, Cm, Channel, R) end,
           fun(P, R) -> retrive_attributes_file(P, Attrs, Cm, Channel, R) end,
           fun(P, R) -> open_dir(P, Cm, Channel, R) end,
           fun(P, R) -> open_file(P, Cm, Channel, R, ?ACE4_READ_DATA,
                                  ?SSH_FXF_OPEN_EXISTING) end],
    Results = [{P, [reply_status(F(P, next_reqid())) || F <- Ops]}
               || {P, _} <- Expected],
    ?CT_LOG("Results: ~p~n", [Results]),
    ?assertEqual(Expected, Results).

%% File contents, or the status code if it can not be read
sftp_read(Path, Cm, Channel) ->
    R = next_reqid(),
    case open_file(Path, Cm, Channel, R, ?ACE4_READ_DATA, ?SSH_FXF_OPEN_EXISTING) of
        {ok, <<?SSH_FXP_HANDLE, ?UINT32(R), Handle/binary>>, _} ->
            R2 = next_reqid(),
            {ok, <<?SSH_FXP_DATA, ?UINT32(R2), ?UINT32(Len), Data:Len/binary>>, _} =
                read_file(Handle, 100, 0, Cm, Channel, R2),
            close_handle(Handle, Cm, Channel),
            Data;
        Other ->
            reply_status(Other)
    end.

%%--------------------------------------------------------------------
%% follow_symlinks_outside_root: a symlink to a non-directory outside
%% root may only be the last path component.
follow_outside_root_files(Config) when is_list(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    PrivDir = proplists:get_value(priv_dir, Config),
    Root = filename:join(PrivDir, follow_outside_root_files),
    Outside = filename:join(PrivDir, follow_files_outside),
    OutFile = filename:join(Outside, "file"),
    Sibling = filename:join(Outside, "sibling"),
    Dangling = filename:join(Outside, "new"),
    ok = filelib:ensure_path(Outside),
    ok = file:write_file(OutFile, <<"outside_file">>),
    ok = file:write_file(Sibling, <<"sibling">>),
    ok = file:write_file(filename:join(Root, "file"), <<"root_file">>),
    ok = file:make_symlink(OutFile, filename:join(Root, "flink")),
    ok = file:make_symlink(filename:join(Root, "file"), filename:join(Root, "inlink")),
    ok = file:make_symlink(Dangling, filename:join(Root, "dlink")),
    %% A symlink to a file within the tree another symlink leads to
    ok = file:make_symlink(Outside, filename:join(Root, "out")),
    ok = file:make_symlink(OutFile, filename:join(Outside, "tflink")),
    try
        ?assertEqual(<<"outside_file">>, sftp_read("/flink", Cm, Channel)),
        ?assertEqual(<<"outside_file">>, sftp_read("/out/tflink", Cm, Channel)),
        #ssh_xfer_attr{type = regular, size = 12} =
            expect_attrs(fun(R) -> retrive_attributes_file(
                                     "/flink", ?SSH_FILEXFER_ATTR_SIZE,
                                     Cm, Channel, R) end),
        Fail = ?SSH_FX_FAILURE,
        check_path_ops(
          [{"/flink/x",               [Fail, Fail, Fail, Fail]},
           {"/flink/..",              [Fail, Fail, Fail, Fail]},
           {"/flink/../sibling",      [Fail, Fail, Fail, Fail]},
           {"/out/tflink/x",          [Fail, Fail, Fail, Fail]},
           {"/out/tflink/..",         [Fail, Fail, Fail, Fail]},
           {"/out/tflink/../sibling", [Fail, Fail, Fail, Fail]},
           {"/inlink/..",             [Fail, Fail, Fail, Fail]},
           {"/inlink/../file",        [Fail, Fail, Fail, Fail]}], Cm, Channel),
        expect_status(?SSH_FX_NO_SUCH_FILE,
                      fun(R) -> open_file("/dlink/x", Cm, Channel, R, ?ACE4_WRITE_DATA,
                                          ?SSH_FXF_OPEN_OR_CREATE) end),
        ?assertEqual({error, enoent}, file:read_link_info(Dangling)),
        %% Dangling symlink as last component creates its target, as open(O_CREAT)
        close_handle(
          expect_handle(
            fun(R) -> open_file("/dlink", Cm, Channel, R, ?ACE4_WRITE_DATA,
                                ?SSH_FXF_OPEN_OR_CREATE) end),
          Cm, Channel),
        ?assert(filelib:is_regular(Dangling)),

        ?assertEqual({ok, <<"outside_file">>}, file:read_file(OutFile)),
        ?assertEqual({ok, <<"sibling">>}, file:read_file(Sibling)),
        ok
    after
        file:del_dir_r(Outside),
        file:del_dir_r(Root)
    end.

%%--------------------------------------------------------------------
%% A dangling symlink as the last path component may be followed to
%% create its target (as POSIX open(O_CREAT) does). A dangling symlink
%% in the middle of a path must not resolve, even when the last
%% component is allowed to be missing.
dangling_links_root(Config) when is_list(Config) ->
    case os:type() of
        {win32, _} ->
            {skip, "Links are not fully supported by windows"};
        _ ->
            do_dangling_links_root(Config)
    end.

do_dangling_links_root(Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    Root = filename:join(PrivDir, dangling_links_root),
    {Cm, Channel} = proplists:get_value(sftp, Config),
    LastLink = filename:join(Root, "last_link"),
    DirLink = filename:join(Root, "dir_link"),
    OutLink = filename:join(Root, "out_link"),
    NewFile = filename:join(Root, "new_file"),
    File = filename:join(Root, "file"),
    OutFile = filename:join(PrivDir, "dangling_out_file"),
    ok = file:make_symlink("new_file", LastLink),
    ok = file:make_symlink("missing_dir", DirLink),
    ok = file:make_symlink(OutFile, OutLink),
    Open = fun(Path) ->
                   fun(R) -> open_file(Path, Cm, Channel, R,
                                       ?ACE4_WRITE_DATA, ?SSH_FXF_OPEN_OR_CREATE) end
           end,
    try
        close_handle(expect_handle(Open("/last_link")), Cm, Channel),
        ?assert(filelib:is_regular(NewFile)),

        expect_status(?SSH_FX_NO_SUCH_FILE, Open("/dir_link/../file")),
        ?assertNot(filelib:is_regular(File)),

        expect_status(?SSH_FX_NO_SUCH_FILE, Open("/out_link")),
        ?assertNot(filelib:is_regular(OutFile))
    after
        [file:delete(F) || F <- [LastLink, DirLink, OutLink, NewFile, File, OutFile]]
    end.

%%--------------------------------------------------------------------
%% Symlink loops created over SFTP must fail with error.
symlink_loop_root(Config) when is_list(Config) ->
    case os:type() of
        {win32, _} ->
            {skip, "Links are not fully supported by windows"};
        _ ->
            do_symlink_loop_root(Config)
    end.

do_symlink_loop_root(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    Links = [{"/a", "/b"}, {"/b", "/a"}, {"/self", "/self"}],
    try
        [expect_status(?SSH_FX_OK,
                       fun(R) -> create_link(Link, Target, Cm, Channel, R) end)
         || {Link, Target} <- Links],
        [expect_status(?SSH_FX_FAILURE, Request)
         || Path <- ["/a", "/self"],
            Request <-
                [fun(R) -> open_file(Path, Cm, Channel, R, ?ACE4_READ_DATA,
                                     ?SSH_FXF_OPEN_EXISTING) end,
                 fun(R) -> retrive_attributes_file(
                             Path, ?SSH_FILEXFER_ATTR_SIZE, Cm, Channel, R) end]],
        ok
    after
        delete_symlink_loop(Config)
    end.

%% Also called from end_per_testcase/2, since a timetrap skips 'after'
delete_symlink_loop(Config) ->
    Root = filename:join(proplists:get_value(priv_dir, Config), symlink_loop_root),
    [file:delete(filename:join(Root, Name)) || Name <- ["a", "b", "self"]].

%%--------------------------------------------------------------------
%% At most 32 symlinks are followed per path.
link_count_root(Config) when is_list(Config) ->
    case os:type() of
        {win32, _} ->
            {skip, "Links are not fully supported by windows"};
        _ ->
            do_link_count_root(Config)
    end.

do_link_count_root(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    Root = filename:join(proplists:get_value(priv_dir, Config), link_count_root),
    Dir = filename:join(Root, "dir"),
    ok = file:make_dir(Dir),
    ok = file:write_file(filename:join(Root, "file"), <<"file">>),
    ok = file:write_file(filename:join(Dir, "file"), <<"file">>),
    try
        link_chain(Root, "a", 32, "file"),
        link_chain(Root, "b", 33, "file"),
        link_chain(Root, "d", 16, "dir"),
        link_chain(Dir, "e", 16, "file"),
        link_chain(Dir, "f", 17, "file"),
        ok = file:make_symlink("d1/e1", filename:join(Root, "x")),
        ok = file:make_symlink("dir/e1", filename:join(Root, "y")),
        ok = file:make_symlink("d1/e2", filename:join(Root, "z")),
        [begin
             Stat = fun(R) -> retrive_attributes_file(
                                Path, ?SSH_FILEXFER_ATTR_SIZE, Cm, Channel, R) end,
             ?CT_LOG("Path: ~p, links: ~p~n", [Path, Links]),
             case Links =< 32 of
                 true -> expect_attrs(Stat);
                 false -> expect_status(?SSH_FX_FAILURE, Stat)
             end
         end
         || {Path, Links} <- [{"/a1", 32},
                              {"/b1", 33},
                              {"/dir/f1", 17},
                              {"/d1/e1", 16 + 16},
                              {"/d1/f1", 16 + 17},
                              {"/x", 1 + 16 + 16},
                              {"/y", 1 + 16},
                              {"/z", 1 + 16 + 15}]],
        ok
    after
        file:del_dir_r(Root)
    end.

%%--------------------------------------------------------------------
%% A symlink below root pointing outside root (placed there by the
%% administrator, clients can not create one) must not let a client probe
%% the file system outside root. Client supplied path components after
%% such a link must give the same reply whether or not they exist outside
%% root, also when the path leads back into root.
outward_link_root(Config) when is_list(Config) ->
    case os:type() of
        {win32, _} ->
            {skip, "Links are not fully supported by windows"};
        _ ->
            do_outward_link_root(Config)
    end.

do_outward_link_root(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    PrivDir = proplists:get_value(priv_dir, Config),
    Root = filename:join(PrivDir, outward_link_root),
    Outside = filename:join(PrivDir, outward_link_outside),
    Locked = filename:join(Outside, "locked"),
    ok = file:make_dir(filename:join(Root, "dir")),
    ok = file:make_dir(filename:join([Root, "dir", "sub"])),
    [ok = file:write_file(filename:join([Root, "dir", F]), <<>>)
     || F <- ["file", "rm_file", "mv_file", "src_file"]],
    ok = filelib:ensure_path(filename:join(Outside, "dir")),
    ok = file:write_file(filename:join(Outside, "file"), <<>>),
    ok = filelib:ensure_path(Locked),
    ok = file:make_symlink(Outside, filename:join(Root, "out")),
    ok = file:make_symlink("/", filename:join(Root, "fsroot")),
    ok = file:change_mode(Locked, 8#000),
    try
        %% Back into root via an outward link, through an existing and a
        %% non-existing directory outside root
        BackDirs = ["/out/dir/../../outward_link_root/dir",
                    "/out/missing/../../outward_link_root/dir",
                    "/fsroot" ++ filename:join([PrivDir, "outward_link_root", "dir"]),
                    "/fsroot" ++ filename:join([PrivDir, "missing", "..",
                                                "outward_link_root", "dir"])],
        %% Existing file, existing dir, non-existing and unreadable dir
        ErrorProbes = ["/out/file/x", "/out/dir/x", "/out/missing/x",
                       "/out/locked/x"],
        Flags = ?SSH_FILEXFER_ATTR_PERMISSIONS,
        Open = fun(P, R) -> open_file(P, Cm, Channel, R,
                                      ?ACE4_READ_DATA bor ?ACE4_READ_ATTRIBUTES,
                                      ?SSH_FXF_OPEN_EXISTING) end,
        DirOps = [{realpath, fun(P, R) -> real_path(P, Cm, Channel, R) end},
                  {stat, fun(P, R) -> retrive_attributes_file(
                                        P, Flags, Cm, Channel, R) end},
                  {lstat, fun(P, R) -> retrive_attributes_file_or_link(
                                         P, Flags, Cm, Channel, R) end},
                  {opendir, fun(P, R) -> open_dir(P, Cm, Channel, R) end}],
        Probes = [{Op, P, F} || {Op, F} <- DirOps, P <- BackDirs ++ ErrorProbes] ++
            [{open, P ++ "/file", Open} || P <- BackDirs] ++
            [{open, P, Open} || P <- ErrorProbes] ++
            %% Operations not following the last component (resolve_parent/2)
            lists:append(
              [[{mkdir, B ++ "/new_dir", fun(P, R) -> mkdir(P, Cm, Channel, R) end},
                {create, B ++ "/new_file",
                 fun(P, R) -> open_file(P, Cm, Channel, R, ?ACE4_WRITE_DATA,
                                        ?SSH_FXF_OPEN_OR_CREATE) end},
                {symlink, B ++ "/new_link",
                 fun(P, R) -> create_link(P, "dir", Cm, Channel, R) end},
                {remove, B ++ "/dir/rm_file", fun(P, R) -> remove(P, Cm, Channel, R) end},
                {rmdir, B ++ "/dir/sub", fun(P, R) -> rmdir(P, Cm, Channel, R) end},
                {rename_from, B ++ "/dir/mv_file",
                 fun(P, R) -> rename(P, "/renamed_from", Cm, Channel, R, 5, 0) end},
                {rename_to, B ++ "/renamed_to",
                 fun(P, R) -> rename("/dir/src_file", P, Cm, Channel, R, 5, 0) end}]
               || B <- [filename:dirname(D) || D <- BackDirs]]),
        Results = [{Op, P, reply_status(F(P, R))}
                   || {Op, P, F} <- Probes, R <- [next_reqid()]],
        ?CT_LOG("Results: ~p~n", [Results]),
        case [Res || {_, _, Status} = Res <- Results,
                     Status =/= ?SSH_FX_NO_SUCH_FILE] of
            [] ->
                ok;
            Leaks ->
                ?CT_FAIL("Reply depends on files outside root~n"
                         "Expected: ~p (SSH_FX_NO_SUCH_FILE) for all~n"
                         "Actual: ~p~n", [?SSH_FX_NO_SUCH_FILE, Leaks])
        end,
        %% Nothing was changed below root
        [?assert(filelib:is_regular(filename:join([Root, "dir", F])))
         || F <- ["file", "rm_file", "mv_file", "src_file"]],
        ?assert(filelib:is_dir(filename:join([Root, "dir", "sub"]))),
        [?assertEqual({error, enoent}, file:read_link_info(filename:join(Root, N)))
         || N <- ["new_dir", "new_file", "new_link", "renamed_from", "renamed_to"]],
        ok
    after
        file:change_mode(Locked, 8#755),
        file:del_dir_r(Outside),
        file:del_dir_r(Root)
    end.

%%--------------------------------------------------------------------
%% Root (configured as Base/x/../late) does not exist when the session
%% starts, so it can not be resolved in ssh_sftpd:init/1. Once root is
%% created, .. above root must still not let a client probe the file
%% system outside root, e.g. via enotdir for an existing file.
unresolved_root(Config) when is_list(Config) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    Base = filename:join(proplists:get_value(priv_dir, Config), unresolved_root),
    try
        ok = file:make_dir(filename:join(Base, "late")),
        Probes = ["/../file/x", "/../missing/x", "/../../unresolved_root/file/x"],
        Ops = [{realpath, fun(P, R) -> real_path(P, Cm, Channel, R) end},
               {stat, fun(P, R) -> retrive_attributes_file(
                                     P, ?SSH_FILEXFER_ATTR_PERMISSIONS,
                                     Cm, Channel, R) end},
               {opendir, fun(P, R) -> open_dir(P, Cm, Channel, R) end},
               {open, fun(P, R) -> open_file(P, Cm, Channel, R, ?ACE4_READ_DATA,
                                             ?SSH_FXF_OPEN_EXISTING) end}],
        Results = [{Op, P, reply_status(F(P, R))}
                   || {Op, F} <- Ops, P <- Probes, R <- [next_reqid()]],
        ?CT_LOG("Results: ~p~n", [Results]),
        case [Res || {_, _, Status} = Res <- Results,
                     Status =/= ?SSH_FX_NO_SUCH_FILE] of
            [] ->
                ok;
            Leaks ->
                ?CT_FAIL("Reply depends on files outside root~n"
                         "Expected: ~p (SSH_FX_NO_SUCH_FILE) for all~n"
                         "Actual: ~p~n", [?SSH_FX_NO_SUCH_FILE, Leaks])
        end
    after
        file:del_dir_r(Base)
    end.

%% Status code of a reply, or the reply type if it is not a status
reply_status({ok, <<?SSH_FXP_STATUS, ?UINT32(_ReqId), ?UINT32(Code), _/binary>>, _}) ->
    Code;
reply_status({ok, <<Type, _/binary>>, _}) ->
    {reply, Type};
reply_status(Other) ->
    Other.

%% Prefix1 -> Prefix2 -> ... -> PrefixN -> Target, all in Dir
link_chain(Dir, Prefix, N, Target) ->
    Name = fun(I) -> Prefix ++ integer_to_list(I) end,
    [ok = file:make_symlink(Name(I + 1), filename:join(Dir, Name(I)))
     || I <- lists:seq(1, N - 1)],
    ok = file:make_symlink(Target, filename:join(Dir, Name(N))).

run_ops(Config, Root, FollowAllowed) ->
    {Cm, Channel} = proplists:get_value(sftp, Config),
    PrivDir = proplists:get_value(priv_dir, Config),
    Link = filename:join(Root, link),
    [try ops_test(Op, PrivDir, Relative, Link, op_fun(Op, Root, Cm, Channel, FollowAllowed)) of
         _ -> ok
     catch Class : Reason : ST ->
             ?CT_FAIL("Op: ~p, Relative: ~p failed ~p:~p~n~p~n", [Op, Relative, Class, Reason, ST])
     end || Relative <- [false, true], Op <- [open, %% ?SSH_FXP_OPEN with ?SSH_FXF_OPEN_EXISTING
                                              create, %% ?SSH_FXP_OPEN with ?SSH_FXF_CREATE_NEW
                                              stat, %% ?SSH_FXP_STAT
                                              setstat, %% ?SSH_FXP_SETSTAT
                                              lstat, %% ?SSH_FXP_LSTAT
                                              readlink, %% ?SSH_FXP_READLINK through link
                                              remove_link, %% SSH_FXP_REMOVE with link target
                                              opendir, %% ?SSH_FXP_OPENDIR
                                              mkdir, %% ?SSH_FXP_MKDIR
                                              rmdir, %% ?SSH_FXP_RMDIR
                                              remove, %% ?SSH_FXP_REMOVE with file target
                                              rename, %% ?SSH_FXP_RENAME both paths outside
                                              rename_out, %% ?SSH_FXP_RENAME new path outside
                                              rename_in, %% ?SSH_FXP_RENAME old path outside
                                              symlink, %% ?SSH_FXP_SYMLINK link path outside
                                              symlink_out_target]], %% ?SSH_FXP_SYMLINK target outside
    ok.

ops_test(Op, PrivDir, Relative, Link, Fun) ->
    Target = filename:join(PrivDir, Op),
    try
        ok = prep_op_target(op_target_type(Op), Op, Target),
        LinkTarget = case Relative of
                         true -> filename:join("..", Op);
                         false -> Target
                     end,
        ok = file:make_symlink(LinkTarget, Link),
        ?CT_LOG("Checking Op: ~p~nPrivDir: ~p~nRelative: ~p~nLink: ~p -> ~p~n",
                [Op, PrivDir, Relative, Link, LinkTarget]),
        Fun("./link", Target)
    after
        file:del_dir_r(Target),
        file:delete(Link),
        %% Entries created inside root by rename_* and symlink_* ops
        Root = filename:dirname(Link),
        [file:delete(filename:join(Root, Name)) || Name <- ["in_file", "moved", "out"]]
    end.

op_target_type(Op) when Op =:= open;
                        Op =:= stat;
                        Op =:= setstat;
                        Op =:= lstat;
                        Op =:= remove_link ->
    file;
op_target_type(_) ->
    dir.

prep_op_target(Type, Op, Target) ->
    file:del_dir_r(Target),
    case Type of
        file ->
            ok = file:write_file(Target, atom_to_binary(Op)),
            ok = file:change_mode(Target, 8#644);
        dir ->
            ok = file:make_dir(Target),
            ok = file:write_file(filename:join(Target, "file"), <<"file">>),
            ok = file:make_dir(filename:join(Target, "sub"))
    end.

op_fun(Op, Root, Cm, Channel, FollowAllowed) ->
    fun(Path, Target) ->
            ?CT_LOG("Op: ~p, Path: ~p, Target: ~p, Root: ~p, FollowAllowed: ~p~n",
                    [Op, Path, Target, Root, FollowAllowed]),
            do_op(Op, FollowAllowed, Path, Target, Root, Cm, Channel)
    end.

do_op(open, true, Path, _Target, _Root, Cm, Channel) ->
    Handle = expect_handle(
               fun(R) -> open_file(Path, Cm, Channel, R, ?ACE4_READ_DATA,
                                   ?SSH_FXF_OPEN_EXISTING) end),
    R = next_reqid(),
    {ok, <<?SSH_FXP_DATA, ?UINT32(R), ?UINT32(Len), Data:Len/binary>>, _} =
        read_file(Handle, 100, 0, Cm, Channel, R),
    ?assertEqual(<<"open">>, Data),
    #ssh_xfer_attr{type = regular, size = 4} =
        expect_attrs(fun(ReqId) -> retrive_attributes_open_file(
                                 Handle, ?SSH_FILEXFER_ATTR_SIZE, Cm, Channel, ReqId) end),
    close_handle(Handle, Cm, Channel);
do_op(open, false, Path, _Target, _Root, Cm, Channel) ->
    expect_status(?SSH_FX_NO_SUCH_FILE,
                  fun(R) -> open_file(Path, Cm, Channel, R, ?ACE4_READ_DATA,
                                      ?SSH_FXF_OPEN_EXISTING) end);
do_op(create, FollowAllowed, Path, Target, _Root, Cm, Channel) ->
    NewFile = Path ++ "/new_file",
    Open = fun(R) -> open_file(NewFile, Cm, Channel, R, ?ACE4_WRITE_DATA,
                               ?SSH_FXF_CREATE_NEW) end,
    case FollowAllowed of
        true ->
            close_handle(expect_handle(Open), Cm, Channel);
        false ->
            expect_status(?SSH_FX_NO_SUCH_FILE, Open)
    end,
    ?assertEqual(FollowAllowed, filelib:is_regular(filename:join(Target, "new_file")));
do_op(stat, true, Path, _Target, _Root, Cm, Channel) ->
    #ssh_xfer_attr{type = regular, size = 4} =
        expect_attrs(fun(R) -> retrive_attributes_file(
                                 Path, ?SSH_FILEXFER_ATTR_SIZE, Cm, Channel, R) end);
do_op(stat, false, Path, _Target, _Root, Cm, Channel) ->
    expect_status(?SSH_FX_NO_SUCH_FILE,
                  fun(R) -> retrive_attributes_file(
                              Path, ?SSH_FILEXFER_ATTR_SIZE, Cm, Channel, R) end);
do_op(setstat, FollowAllowed, Path, Target, _Root, Cm, Channel) ->
    Attrs = [?uint32(?SSH_FILEXFER_ATTR_PERMISSIONS),
             ?byte(?SSH_FILEXFER_TYPE_REGULAR),
             ?uint32(not_default_permissions())],
    SetStat = fun(R) -> set_attributes_file(Path, Attrs, Cm, Channel, R) end,
    {Status, ExpectedMode} =
        case FollowAllowed of
            true -> {?SSH_FX_OK, not_default_permissions()};
            false -> {?SSH_FX_NO_SUCH_FILE, 8#644}
        end,
    expect_status(Status, SetStat),
    {ok, #file_info{mode = Mode}} = file:read_file_info(Target),
    ?assertEqual(ExpectedMode, Mode band 8#777);
do_op(lstat, _FollowAllowed, Path, _Target, _Root, Cm, Channel) ->
    #ssh_xfer_attr{type = symlink} =
        expect_attrs(fun(R) -> retrive_attributes_file_or_link(
                                 Path, ?SSH_FILEXFER_ATTR_SIZE, Cm, Channel, R) end);
do_op(readlink, FollowAllowed, Path, _Target, _Root, Cm, Channel) ->
    Status = case FollowAllowed of
                 true -> ?SSH_FX_FAILURE;
                 false -> ?SSH_FX_NO_SUCH_FILE
             end,
    expect_status(Status, fun(R) -> read_link(Path ++ "/file", Cm, Channel, R) end);
do_op(remove_link, _FollowAllowed, Path, Target, _Root, Cm, Channel) ->
    expect_status(?SSH_FX_OK, fun(R) -> remove(Path, Cm, Channel, R) end),
    ?assertEqual({ok, <<"remove_link">>}, file:read_file(Target));
do_op(opendir, true, Path, _Target, _Root, Cm, Channel) ->
    Handle = expect_handle(fun(R) -> open_dir(Path, Cm, Channel, R) end),
    ok = read_dir(Handle, Cm, Channel, next_reqid()),
    close_handle(Handle, Cm, Channel);
do_op(opendir, false, Path, _Target, _Root, Cm, Channel) ->
    expect_status(?SSH_FX_NO_SUCH_FILE,
                  fun(R) -> open_dir(Path, Cm, Channel, R) end);
do_op(mkdir, FollowAllowed, Path, Target, _Root, Cm, Channel) ->
    expect_status(op_status(FollowAllowed),
                  fun(R) -> mkdir(Path ++ "/new_dir", Cm, Channel, R) end),
    ?assertEqual(FollowAllowed, filelib:is_dir(filename:join(Target, "new_dir")));
do_op(rmdir, FollowAllowed, Path, Target, _Root, Cm, Channel) ->
    expect_status(op_status(FollowAllowed),
                  fun(R) -> rmdir(Path ++ "/sub", Cm, Channel, R) end),
    ?assertEqual(not FollowAllowed, filelib:is_dir(filename:join(Target, "sub")));
do_op(remove, FollowAllowed, Path, Target, _Root, Cm, Channel) ->
    expect_status(op_status(FollowAllowed),
                  fun(R) -> remove(Path ++ "/file", Cm, Channel, R) end),
    ?assertEqual(not FollowAllowed, filelib:is_regular(filename:join(Target, "file")));
do_op(rename, FollowAllowed, Path, Target, _Root, Cm, Channel) ->
    expect_status(op_status(FollowAllowed),
                  fun(R) -> rename(Path ++ "/file", Path ++ "/renamed",
                                   Cm, Channel, R, 5, 0) end),
    ?assertEqual(not FollowAllowed, filelib:is_regular(filename:join(Target, "file"))),
    ?assertEqual(FollowAllowed, filelib:is_regular(filename:join(Target, "renamed")));
do_op(rename_out, FollowAllowed, Path, Target, Root, Cm, Channel) ->
    InFile = filename:join(Root, "in_file"),
    ok = file:write_file(InFile, <<"in_file">>),
    expect_status(op_status(FollowAllowed),
                  fun(R) -> rename("./in_file", Path ++ "/moved",
                                   Cm, Channel, R, 5, 0) end),
    ?assertEqual(not FollowAllowed, filelib:is_regular(InFile)),
    ?assertEqual(FollowAllowed, filelib:is_regular(filename:join(Target, "moved")));
do_op(rename_in, FollowAllowed, Path, Target, Root, Cm, Channel) ->
    expect_status(op_status(FollowAllowed),
                  fun(R) -> rename(Path ++ "/file", "./moved",
                                   Cm, Channel, R, 5, 0) end),
    ?assertEqual(not FollowAllowed, filelib:is_regular(filename:join(Target, "file"))),
    ?assertEqual(FollowAllowed, filelib:is_regular(filename:join(Root, "moved")));
do_op(symlink, FollowAllowed, Path, Target, _Root, Cm, Channel) ->
    expect_status(op_status(FollowAllowed),
                  fun(R) -> create_link(Path ++ "/new_link", "file", Cm, Channel, R) end),
    ?assertEqual(FollowAllowed,
                 element(1, file:read_link_info(filename:join(Target, "new_link"))) =:= ok);
do_op(symlink_out_target, FollowAllowed, Path, _Target, Root, Cm, Channel) ->
    expect_status(?SSH_FX_OK,
                  fun(R) -> create_link("./out", Path ++ "/file", Cm, Channel, R) end),
    {ok, #file_info{type = symlink}} = file:read_link_info(filename:join(Root, "out")),
    Open = fun(R) -> open_file("./out", Cm, Channel, R, ?ACE4_READ_DATA,
                               ?SSH_FXF_OPEN_EXISTING) end,
    case FollowAllowed of
        true ->
            Handle = expect_handle(Open),
            R = next_reqid(),
            {ok, <<?SSH_FXP_DATA, ?UINT32(R), ?UINT32(Len), Data:Len/binary>>, _} =
                read_file(Handle, 100, 0, Cm, Channel, R),
            ?assertEqual(<<"file">>, Data),
            close_handle(Handle, Cm, Channel);
        false ->
            expect_status(?SSH_FX_NO_SUCH_FILE, Open)
    end.

op_status(true) -> ?SSH_FX_OK;
op_status(false) -> ?SSH_FX_NO_SUCH_FILE.

expect_status(Code, Request) ->
    ReqId = next_reqid(),
    case Request(ReqId) of
        {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId), ?UINT32(Code), _/binary>>, _} ->
            ok;
        Other ->
            ?CT_FAIL("Expected status: ~p~nActual: ~p~n", [Code, Other])
    end.

expect_handle(Request) ->
    ReqId = next_reqid(),
    case Request(ReqId) of
        {ok, <<?SSH_FXP_HANDLE, ?UINT32(ReqId), Handle/binary>>, _} ->
            Handle;
        Other ->
            ?CT_FAIL("Expected handle~nActual: ~p~n", [Other])
    end.

expect_attrs(Request) ->
    ReqId = next_reqid(),
    case Request(ReqId) of
        {ok, <<?SSH_FXP_ATTRS, ?UINT32(ReqId), EncAttrs/binary>>, _} ->
            {Attrs, _} = ssh_xfer:decode_ATTR(5, EncAttrs),
            Attrs;
        Other ->
            ?CT_FAIL("Expected attrs~nActual: ~p~n", [Other])
    end.

close_handle(Handle, Cm, Channel) ->
    expect_status(?SSH_FX_OK, fun(R) -> close(Handle, R, Cm, Channel) end).

next_reqid() ->
    Old = case get(request_id) of
              undefined -> 0;
              O -> O
          end,
    New = Old + 1,
    put(request_id, New),
    New.

%%--------------------------------------------------------------------
%% Internal functions ------------------------------------------------
%%--------------------------------------------------------------------
prep(Config) ->
    PrivDir =  proplists:get_value(priv_dir, Config),
    TestFile = filename:join(PrivDir, "test.txt"),
    TestFile1 = filename:join(PrivDir, "test1.txt"),

    file:delete(TestFile),
    file:delete(TestFile1),

    %% Initial config
    DataDir = proplists:get_value(data_dir, Config),
    FileName = filename:join(DataDir, "test.txt"),
    {ok, Data0} = file:read_file(FileName),
    Data = ssh_test_lib:remove_comment(Data0),
    ok = file:write_file(TestFile, string:chomp(Data)),
    Mode = 8#00400 bor 8#00200 bor 8#00040, % read & write owner, read group
    {ok, FileInfo} = file:read_file_info(TestFile),
    ok = file:write_file_info(TestFile,
			      FileInfo#file_info{mode = Mode}).

prep_sftpd(ver6_basic, Config) ->
    {ssh_sftpd:subsystem_spec([{sftpd_vsn, 6}]), Config};
prep_sftpd(access_outside_root, Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    %% Build RootDir/access_outside_root/a/b and set Root and CWD
    BaseDir = filename:join(PrivDir, access_outside_root),
    RootDir = filename:join(BaseDir, a),
    CWD     = filename:join(RootDir, b),
    %% Make the directory chain:
    ok = filelib:ensure_dir(filename:join(CWD, tmp)),
    {ssh_sftpd:subsystem_spec([{root, RootDir}, {cwd, CWD}]), Config};
prep_sftpd(access_attributes_outside_root, Config) ->
    case os:type() of
        {win32, _} ->
            {skip, "Not implemented on windows"};
        _ ->
            Rand = integer_to_list(rand:uniform(1000000)),
            RootDir = filename:join("/tmp", Rand),
            ok = file:make_dir(RootDir),
            {ssh_sftpd:subsystem_spec([{root, RootDir}]), Config}
    end;
prep_sftpd(root_with_cwd, Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    RootDir = filename:join(PrivDir, root_with_cwd),
    CWD     = filename:join(RootDir, home),
    {ssh_sftpd:subsystem_spec([{root, RootDir}, {cwd, CWD}]), Config};
prep_sftpd(TestCase, Config) when TestCase =:= relative_path;
                                  TestCase =:= open_file_dir_v5;
                                  TestCase =:= links ->
    PrivDir = proplists:get_value(priv_dir, Config),
    {ssh_sftpd:subsystem_spec([{cwd, PrivDir}]), Config};
prep_sftpd(open_file_dir_v6, Config) ->
    PrivDir = proplists:get_value(priv_dir, Config),
    {ssh_sftpd:subsystem_spec([{cwd, PrivDir}, {sftpd_vsn, 6}]), Config};
prep_sftpd(TestCase, Config) when TestCase =:= ops ->
    PrivDir = proplists:get_value(priv_dir, Config),
    RootDir = filename:join(PrivDir, TestCase),
    {ssh_sftpd:subsystem_spec([{cwd, RootDir}]), Config};
prep_sftpd(TestCase, Config) when TestCase =:= links_root;
                                  TestCase =:= ops_root;
                                  TestCase =:= dangling_links_root;
                                  TestCase =:= symlink_loop_root;
                                  TestCase =:= link_count_root;
                                  TestCase =:= outward_link_root ->
    PrivDir = proplists:get_value(priv_dir, Config),
    RootDir = filename:join(PrivDir, TestCase),
    ok = file:make_dir(RootDir),
    {ssh_sftpd:subsystem_spec([{root, RootDir}, {cwd, RootDir}]), Config};
prep_sftpd(real_path_root, Config0) ->
    case os:type() of
        {win32, _} ->
            {skip, "Not a relevant test on windows"};
        _ ->
            PrivDir = proplists:get_value(priv_dir, Config0),
            RootDir = filename:join(PrivDir, real_path_root),
            ok = file:make_dir(RootDir),
            BelowRootFile = filename:join(RootDir, below_root),
            ok = file:write_file(BelowRootFile, <<>>),
            AboveRootFile = filename:join(PrivDir, above_root),
            ok = file:write_file(AboveRootFile, <<>>),
            ok = file:make_dir(filename:join(RootDir, below_root_dir)),
            ok = filelib:ensure_path(filename:join(PrivDir, above_root_dir)),
            Config = [{root, RootDir}, {below_root, BelowRootFile}, {above_root, AboveRootFile} | Config0],
            {ssh_sftpd:subsystem_spec([{root, RootDir}, {cwd, PrivDir}]), Config}
    end;
prep_sftpd(real_path_links_root = TestCase, Config0) ->
    case os:type() of
        {win32, _} ->
            {skip, "Not a relevant test on windows"};
        _ ->
            PrivDir = proplists:get_value(priv_dir, Config0),
            RootDir = filename:join(PrivDir, TestCase),

            ok = file:make_dir(RootDir),
            TargetAboveRoot = filename:join(PrivDir, target),
            ok = file:write_file(TargetAboveRoot, <<>>),
            TargetBelowRoot = filename:join(RootDir, target),
            ok = file:write_file(TargetBelowRoot, <<>>),

            LinkTests =
                [#link_test{name = abs_to_parent_of_root,
                            link1 = #link{target = [RootDir, ".."]},
                            expected = no_such_file},
                 #link_test{name = rel_to_parent_of_root,
                            link1 = #link{target = [".."]},
                            expected = no_such_file},
                 #link_test{name = abs_to_fs_root,
                            link1 = #link{target = ["/"]},
                            expected = no_such_file},
                 #link_test{name = abs_return_to_below_root,
                            link1 = #link{target = [TargetBelowRoot],
                                          location = [PrivDir, abs_return_to_below_root]},
                            link2 = #link{target = [PrivDir, abs_return_to_below_root]},
                            expected = <<"/target">>},
                 #link_test{name = rel_return_to_below_root,
                            link1 = #link{target = [".", TestCase, target],
                                          location = [PrivDir, rel_return_to_below_root]},
                            link2 = #link{target = ["..", rel_return_to_below_root]},
                            expected = <<"/target">>},
                 #link_test{name = abs_return_to_above_root,
                            link1 = #link{target = [TargetAboveRoot],
                                          location = [PrivDir, abs_return_to_above_root]},
                            link2 = #link{target = [PrivDir, abs_return_to_above_root]},
                            expected = no_such_file},
                 #link_test{name = rel_return_to_above_root,
                            link1 = #link{target = [".", target],
                                          location = [PrivDir, rel_return_to_above_root]},
                            link2 = #link{target = ["..", rel_return_to_above_root]},
                            expected = no_such_file},
                 #link_test{name = abs_escape_above_root,
                            link1 = #link{target = [RootDir, "..", target],
                                          location = [PrivDir, abs_escape_above_root]},
                            link2 = #link{target = [PrivDir, abs_escape_above_root]},
                            expected = no_such_file},
                 #link_test{name = rel_escape_above_root,
                            link1 = #link{target = [".", TestCase, "..", target],
                                          location = [PrivDir, rel_escape_above_root]},
                            link2 = #link{target = ["..", rel_escape_above_root]},
                            expected = no_such_file},
                 #link_test{name = abs_escape_above_root_and_back,
                            link1 = #link{target = [RootDir, "..", TestCase, target],
                                          location = [PrivDir, abs_escape_above_root_and_back]},
                            link2 = #link{target = [PrivDir, abs_escape_above_root_and_back]},
                            expected = <<"/target">>},
                 #link_test{name = rel_escape_above_root_and_back,
                            link1 = #link{target = [".", TestCase, "..", TestCase, target],
                                          location = [PrivDir, rel_escape_above_root_and_back]},
                            link2 = #link{target = ["..", rel_escape_above_root_and_back]},
                            expected = <<"/target">>}],
            Config = [{root, RootDir}, {link_tests, LinkTests} | Config0],
            {ssh_sftpd:subsystem_spec([{root, RootDir}, {cwd, PrivDir}]), Config}
    end;
prep_sftpd(unresolved_root = TestCase, Config) ->
    case os:type() of
        {win32, _} ->
            {skip, "Not a relevant test on windows"};
        _ ->
            Base = filename:join(proplists:get_value(priv_dir, Config), TestCase),
            ok = filelib:ensure_path(filename:join(Base, "x")),
            ok = file:write_file(filename:join(Base, "file"), <<>>),
            %% Base/late is created by the test case, after ssh_sftpd:init/1
            Root = filename:join([Base, "x", "..", "late"]),
            {ssh_sftpd:subsystem_spec([{root, Root}]), Config}
    end;
prep_sftpd(TestCase, Config) when TestCase =:= ops_root_follow;
                                  TestCase =:= follow_outside_root_confined;
                                  TestCase =:= follow_outside_root_files;
                                  TestCase =:= follow_outside_root_realpath;
                                  TestCase =:= follow_outside_root_readlink;
                                  TestCase =:= follow_outside_root_chains;
                                  TestCase =:= follow_outside_root_swapped_root;
                                  TestCase =:= outward_link_root_unchanged;
                                  TestCase =:= dot_after_file_root ->
    case os:type() of
        {win32, _} ->
            {skip, "Links are not fully supported by windows"};
        _ ->
            %% follow_outside_root_swapped_root replaces Base/swap of root
            %% Base/swap/root with a symlink after the session is started
            Base = filename:join(proplists:get_value(priv_dir, Config), TestCase),
            RootDir = case TestCase of
                          follow_outside_root_swapped_root ->
                              filename:join([Base, "swap", "root"]);
                          _ ->
                              Base
                      end,
            ok = filelib:ensure_path(RootDir),
            Follow = not lists:member(TestCase, [outward_link_root_unchanged,
                                                 dot_after_file_root]),
            {ssh_sftpd:subsystem_spec([{root, RootDir}, {cwd, RootDir},
                                       {follow_symlinks_outside_root, Follow}]),
             [{swap_base, Base} | Config]}
    end;
prep_sftpd(follow_outside_root_bad_value, Config) ->
    Config;
prep_sftpd(_TestCase, Config) ->
    {ssh_sftpd:subsystem_spec([{max_handles, ?MAX_HANDLES}, {max_path, ?MAX_PATH}]), Config}.

prep_link_test(#link_test{name = Name, link1 = Link1, link2 = Link2}, Config) ->
    ok = prep_link(Link1, Name, Config),
    ok = prep_link(Link2, Name, Config).

prep_link(undefined, _Name, _Config) ->
    ok;
prep_link(#link{location = undefined, target = Target}, Name, Config) ->
    RootDir = proplists:get_value(root, Config),
    ok = file:make_symlink(filename:join(Target), filename:join(RootDir, Name));
prep_link(#link{location = Location, target = Target}, _Name, _Config) ->
    ok = file:make_symlink(filename:join(Target), filename:join(Location)).

delete_link_test(#link_test{name = Name, link1 = Link1, link2 = Link2}, Config) ->
    delete_link(Link1, Name, Config),
    delete_link(Link2, Name, Config).

delete_link(undefined, _Name, _Config) ->
    ok;
delete_link(#link{location = undefined}, Name, Config) ->
    RootDir = proplists:get_value(root, Config),
    file:delete(filename:join(RootDir, Name));
delete_link(#link{location = Location}, _Name, _Config) ->
    file:delete(filename:join(Location)).

reply(Cm, Channel) ->
    reply(Cm, Channel,<<>>).

reply(Cm, Channel, RBuf) ->
    receive
	{ssh_cm, Cm, {data, Channel, 0, Data}} ->
	    case <<RBuf/binary, Data/binary>> of
		<<?UINT32(Len),Reply:Len/binary,Rest/binary>> ->
		    {ok, Reply, Rest};
		RBuf2 ->
		    reply(Cm, Channel, RBuf2)
	    end;
	{ssh_cm, Cm, {eof, Channel}} ->
	    eof;
	{ssh_cm, Cm, {closed, Channel}} ->
	    closed;
	{ssh_cm, Cm, Msg} ->
	    ct:fail(Msg)
    after 
	90000 -> ct:fail("timeout ~p:~p",[?MODULE,?LINE])
    end.

open_file(File, Cm, Channel, ReqId, Access, Flags) ->
    Data = list_to_binary([?uint32(ReqId),
			   ?binary(list_to_binary(File)),
			   ?uint32(Access),
			   ?uint32(Flags),
			   ?REG_ATTERS]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
				      ?SSH_FXP_OPEN, Data/binary>>),
    reply(Cm, Channel).

open_file_v3(File, Cm, Channel, ReqId, Flags) ->

    Data = list_to_binary([?uint32(ReqId),
			   ?binary(list_to_binary(File)),
			   ?uint32(Flags),
			   ?REG_ATTERS]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
				      ?SSH_FXP_OPEN, Data/binary>>),
    reply(Cm, Channel).


close(Handle, ReqId, Cm , Channel) ->
    Data = list_to_binary([?uint32(ReqId), Handle]),

    Size = 1 + size(Data),

    ssh_connection:send(Cm, Channel, <<?UINT32(Size), ?SSH_FXP_CLOSE,
			      Data/binary>>),

    reply(Cm, Channel).



open_dir(Dir, Cm, Channel, ReqId) ->
    Data = list_to_binary([?uint32(ReqId),
			   ?binary(list_to_binary(Dir))]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
				      ?SSH_FXP_OPENDIR, Data/binary>>),
    reply(Cm, Channel).


rename(OldName, NewName, Cm, Channel, ReqId, Version, Flags) ->
    Data =
	case Version of
	    3 ->
		list_to_binary([?uint32(ReqId),
				?binary(list_to_binary(OldName)),
				?binary(list_to_binary(NewName))]);
	    _ ->
		list_to_binary([?uint32(ReqId),
				?binary(list_to_binary(OldName)),
				?binary(list_to_binary(NewName)),
				?uint32(Flags)])
	end,
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
				      ?SSH_FXP_RENAME, Data/binary>>),
    reply(Cm, Channel).


mkdir(Dir, Cm, Channel, ReqId)->
    Data = list_to_binary([?uint32(ReqId),
			   ?binary(list_to_binary(Dir)),
			   ?REG_ATTERS]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
				      ?SSH_FXP_MKDIR, Data/binary>>),
    reply(Cm, Channel).


rmdir(Dir, Cm, Channel, ReqId) ->
    Data = list_to_binary([?uint32(ReqId),
			   ?binary(list_to_binary(Dir))]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
			      ?SSH_FXP_RMDIR, Data/binary>>),
    reply(Cm, Channel).

remove(File, Cm, Channel, ReqId) ->
    Data = list_to_binary([?uint32(ReqId),
			   ?binary(list_to_binary(File))]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
			      ?SSH_FXP_REMOVE, Data/binary>>),
    reply(Cm, Channel).


read_dir_reply(Handle, Cm, Channel, ReqId) ->
    Data = list_to_binary([?uint32(ReqId), Handle]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
                                       ?SSH_FXP_READDIR, Data/binary>>),
    reply(Cm, Channel).

read_dir(Handle, Cm, Channel, ReqId) ->

    Data = list_to_binary([?uint32(ReqId), Handle]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
			      ?SSH_FXP_READDIR, Data/binary>>),
    case reply(Cm, Channel) of
	{ok, <<?SSH_FXP_NAME, ?UINT32(ReqId), ?UINT32(Count),
	       ?UINT32(Len), Listing:Len/binary, _/binary>>, _} ->
	    ct:log("Count: ~p Listing: ~p~n",
			       [Count, binary_to_list(Listing)]),
	    read_dir(Handle, Cm, Channel, ReqId);
	{ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId),
	      ?UINT32(?SSH_FX_EOF), _/binary>>, _}  ->
	    ok
    end.

read_file(Handle, MaxLength, OffSet, Cm, Channel, ReqId) ->
    Data = list_to_binary([?uint32(ReqId), Handle,
			   ?uint64(OffSet),
			   ?uint32(MaxLength)]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
			      ?SSH_FXP_READ, Data/binary>>),
    reply(Cm, Channel).


write_file(Handle, FileData, OffSet, Cm, Channel, ReqId) ->
    Data = list_to_binary([?uint32(ReqId), Handle,
			   ?uint64(OffSet),
			   ?binary(FileData)]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
			      ?SSH_FXP_WRITE, Data/binary>>),
    reply(Cm, Channel).


real_path(OrigPath, Cm, Channel, ReqId) ->
    Data = list_to_binary([?uint32(ReqId),
			   ?binary(list_to_binary(OrigPath))]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
			      ?SSH_FXP_REALPATH, Data/binary>>),
    reply(Cm, Channel).

create_link(LinkPath, Path, Cm, Channel, ReqId) ->
     Data = list_to_binary([?uint32(ReqId),
			   ?binary(list_to_binary(LinkPath)),
			   ?binary(list_to_binary(Path))]),
     Size = 1 + size(Data),
     ssh_connection:send(Cm, Channel, <<?UINT32(Size),
			      ?SSH_FXP_SYMLINK, Data/binary>>),
     reply(Cm, Channel).


read_link(Link, Cm, Channel, ReqId) ->
    Data = list_to_binary([?uint32(ReqId),
			   ?binary(list_to_binary(Link))]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
			      ?SSH_FXP_READLINK, Data/binary>>),
    reply(Cm, Channel).

retrive_attributes_file(FilePath, Flags, Cm, Channel, ReqId) ->
    Data = list_to_binary([?uint32(ReqId),
			   ?binary(list_to_binary(FilePath)),
			   ?uint32(Flags)]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
			      ?SSH_FXP_STAT, Data/binary>>),
    reply(Cm, Channel).

retrive_attributes_file_or_link(FilePath, Flags, Cm, Channel, ReqId) ->
    Data = list_to_binary([?uint32(ReqId),
			   ?binary(list_to_binary(FilePath)),
			   ?uint32(Flags)]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
			      ?SSH_FXP_LSTAT, Data/binary>>),
    reply(Cm, Channel).

retrive_attributes_open_file(Handle, Flags, Cm, Channel, ReqId) ->

    Data = list_to_binary([?uint32(ReqId),
			   Handle,
			   ?uint32(Flags)]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
			      ?SSH_FXP_FSTAT, Data/binary>>),
    reply(Cm, Channel).

retrive_attributes(FileName, Cm, Channel, ReqId) ->

    Attr =  ?SSH_FILEXFER_ATTR_SIZE,

    {ok, <<?SSH_FXP_ATTRS, ?UINT32(ReqId), Value/binary>>, _}
	= retrive_attributes_file(FileName, Attr,
				  Cm, Channel, ReqId),

    NewReqId = ReqId + 1,
    {ok, <<?SSH_FXP_ATTRS, ?UINT32(NewReqId), Value1/binary>>, _}
	= retrive_attributes_file_or_link(FileName,
					  Attr, Cm, Channel, NewReqId),

    NewReqId1 = NewReqId + 1,
    {ok, <<?SSH_FXP_HANDLE, ?UINT32(NewReqId1), Handle/binary>>, _} =
	open_file(FileName, Cm, Channel, NewReqId1,
		  ?ACE4_READ_DATA  bor ?ACE4_READ_ATTRIBUTES,
		  ?SSH_FXF_OPEN_EXISTING),

    NewReqId2 = NewReqId1 + 1,
    {ok, <<?SSH_FXP_ATTRS, ?UINT32(NewReqId2), Value2/binary>>, _}
	= retrive_attributes_open_file(Handle, Attr, Cm, Channel, NewReqId2),

    [Value, Value1, Value2].

set_attributes_file(FilePath, Atters, Cm, Channel, ReqId) ->
    Data = list_to_binary([?uint32(ReqId),
			   ?binary(list_to_binary(FilePath)),
			   Atters]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
			      ?SSH_FXP_SETSTAT, Data/binary>>),
    reply(Cm, Channel).


set_attributes_open_file(Handle, Atters, Cm, Channel, ReqId) ->

    Data = list_to_binary([?uint32(ReqId),
			   Handle,
			   Atters]),
    Size = 1 + size(Data),
    ssh_connection:send(Cm, Channel, <<?UINT32(Size),
			      ?SSH_FXP_FSETSTAT, Data/binary>>),
    reply(Cm, Channel).


encode_file_type(Type) ->
    case Type of
	regular -> ?SSH_FILEXFER_TYPE_REGULAR;
	directory -> ?SSH_FILEXFER_TYPE_DIRECTORY;
	symlink -> ?SSH_FILEXFER_TYPE_SYMLINK;
	special -> ?SSH_FILEXFER_TYPE_SPECIAL;
	unknown -> ?SSH_FILEXFER_TYPE_UNKNOWN;
	other -> ?SSH_FILEXFER_TYPE_UNKNOWN;
	socket -> ?SSH_FILEXFER_TYPE_SOCKET;
	char_device -> ?SSH_FILEXFER_TYPE_CHAR_DEVICE;
	block_device -> ?SSH_FILEXFER_TYPE_BLOCK_DEVICE;
	fifo -> ?SSH_FILEXFER_TYPE_FIFO;
	undefined -> ?SSH_FILEXFER_TYPE_UNKNOWN
    end.

not_default_permissions() ->
    8#600. %% User read-write-only

req_id() ->
    ReqId =
        case get(req_id) of
            undefined -> 0;
            I -> I
        end,
    put(req_id, ReqId + 1),
    ReqId.

verify_realpath(Cm, Channel, ReqId, Path, no_such_file) ->
    case real_path(Path, Cm, Channel, ReqId) of
        {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId), ?UINT32(?SSH_FX_NO_SUCH_FILE), _/binary>>, _} ->
            ok;
        {ok, <<?SSH_FXP_NAME, ?UINT32(ReqId), ?UINT32(_), ?UINT32(Len),
               ActualPath:Len/binary, _/binary>>, _} ->
            ?CT_FAIL("Escape from root detected!~nPath: ~p~nExpected: SSH_FX_NO_SUCH_FILE~nActual: ~p~n",
                     [Path, ActualPath]);
        Other ->
            ?CT_FAIL("Unexpected response for path: ~p~nExpected: SSH_FX_NO_SUCH_FILE~nActual: ~p~n",
                     [Path, Other])
    end;
verify_realpath(Cm, Channel, ReqId, Path, Expected) ->
    ExpBin = iolist_to_binary(Expected),
    case real_path(Path, Cm, Channel, ReqId) of
        {ok, <<?SSH_FXP_NAME, ?UINT32(ReqId), ?UINT32(_), ?UINT32(Len),
               ExpBin:Len/binary, _/binary>>, _} ->
            ok;
        {ok, <<?SSH_FXP_STATUS, ?UINT32(ReqId), ?UINT32(Status), _/binary>>, _} ->
            ?CT_FAIL("Unexpected status for path: ~p~nExpected: ~p~nActual: ~p~n",
                     [Path, Expected, Status]);
        Other ->
            ?CT_FAIL("Unexpected response for path: ~p~nExpected: ~p~nActual: ~p~n",
                     [Path, Expected, Other])
    end.
