%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 2005-2026. All Rights Reserved.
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

%%% Description: SFTP server daemon

-module(ssh_sftpd).
-moduledoc """
Specifies the channel process to handle an SFTP subsystem.

Specifies a channel process to handle an SFTP subsystem.
""".

-behaviour(ssh_server_channel).

-include_lib("kernel/include/file.hrl").
-include_lib("kernel/include/logger.hrl").
-include("ssh.hrl").
-include("ssh_xfer.hrl").
-include("ssh_connect.hrl"). %% For ?DEFAULT_PACKET_SIZE and ?DEFAULT_WINDOW_SIZE

-define(ROOT_BASE(Root), {Root, "/", undefined}).

%%--------------------------------------------------------------------
%% External exports
-export([subsystem_spec/1]).

-export([init/1, handle_ssh_msg/2, handle_msg/2, terminate/2]).

-behaviour(ssh_dbg).
-export([ssh_dbg_trace_points/0, ssh_dbg_flags/1, ssh_dbg_on/1, ssh_dbg_off/1, ssh_dbg_format/2]).


-record(state, {
                xf,                           % [{channel,ssh_xfer states}...]
                cwd,                          % current dir (on first connect)
                root,                         % root dir
                root_resolved,                % flag whether root was successfully resolved in init
                follow_symlinks_outside_root, % allow to exit root via symlink
                pending,                      % binary()
                file_handler,                 % atom() - callback module
                file_state,                   % state for the file callback module
                max_files,                    % integer >= 0 max no files sent during READDIR
                max_handles,                  % integer > 0  - max number of file handles
                max_path,                     % integer > 0 - max length of path
                options,                      % from the subsystem declaration
                handles                       % list of open handles
                %% handle is either {<int>, directory, {AbsPath, unread|eof}} or
                %% {<int>, file, {AbsPath, IoDevice}}
               }).

%%====================================================================
%% API
%%====================================================================
-doc """
Is to be used together with `ssh:daemon/[1,2,3]`

The `Name` is `"sftp"` and `CbMod` is the name of the Erlang module implementing
the subsystem using the `m:ssh_server_channel` (replaces ssh_daemon_channel)
behaviour.

Options:

- **`cwd`** - Sets the initial current working directory for the server.

- **`file_handler`** - Determines which module to call for accessing the file
  server. The default value is `ssh_sftpd_file`, which uses the `m:file` and
  `m:filelib` APIs to access the standard OTP file server. This option can be
  used to plug in other file servers.

  When `root` is set, every path is resolved component by component with
  `read_link/2` of the file handler, to keep symbolic links within root.
  `read_link/2` must then return `{error, einval}` for a path that exists but
  is not a symbolic link, also if the file server has no symbolic links. Any
  other error fails the request.

- **`max_files`** - The default value is `0`, which means that there is no upper
  limit. If supplied, the number of filenames returned to the SFTP client per
  `READDIR` request is limited to at most the given value.

- **`max_handles`** - The default value is `1000`. Positive integer
  value represents the maximum number of file handles allowed for a
  connection.

  (Note: separate limitation might be also enforced by underlying
  operating system)

- **`max_path`** - The default value is `4096`. Positive integer value
    represents the maximum path length which cannot be exceeded in
    data provided by the SFTP client. (Note: limitations might be also
    enforced by underlying operating system)

- **`root`** - Sets the SFTP root directory. Must be an absolute path (e.g., `/tmp`).
  Then the user cannot see any files above this root. If, for example, the root
  directory is set to `/tmp`, then the user sees this directory as `/`. If the
  user then writes `cd /etc`, the user moves to `/tmp/etc`.

  Note: This provides application-level isolation. For additional security,
  consider using OS-level chroot or similar mechanisms. See the
  [SFTP subsystem](hardening.md#sftp-subsystem) section in the Hardening guide
  for deployment recommendations.

- **`follow_symlinks_outside_root`** - Only used together with `root`. The
  default value is `false`: a symlink inside the root that points outside it
  is not followed, and the operation fails as if the path did not exist. The
  option is temporary and will be removed in a future release.

  If set to `true`, such symlinks are followed. The client can then access the
  file or directory tree the symlink points to, including further symlinks in
  that tree. In a client supplied path, `..` never goes above the root. At the
  target of a symlink that leads out of the root, or out of the directory tree
  reached through such a symlink, `..` goes back to the directory holding the
  symlink; elsewhere it goes to the parent directory. A symlink to a file
  outside the root can only be the last component of a path.
  `SSH_FXP_REALPATH` returns the path as seen by the client, for example
  `/link/dir`. `SSH_FXP_READLINK` returns the target in the same form, or fails
  with `SSH_FX_PERMISSION_DENIED` if the client cannot see the target.

  Warning: with `true`, the root only protects files that no symlink leads to.
  Whoever can create, replace or move symlinks inside the root, or inside a
  directory tree a symlink points to, can give SFTP clients access to any file
  the OS process running the Erlang emulator can access. See
  [SFTP symlink risks](hardening.md#sftp-symlink-risks) in the Hardening guide.

- **`sftpd_vsn`** - Sets the SFTP version to use. Defaults to 5. Version 6 is
  under development and limited.
""".
-spec subsystem_spec(Options) -> Spec when
      Options :: [ {cwd, string()} |
                   {file_handler, CbMod | {CbMod, FileState}} |
                   {max_files, integer()} |
                   {max_handles, integer()} |
                   {max_path, integer()} |
                   {root, string()} |
                   {follow_symlinks_outside_root, boolean()} |
                   {sftpd_vsn, integer()}
                 ],
      Spec :: {Name, {CbMod,Options}},
      Name :: string(),
      CbMod :: atom(),
      FileState :: term().


subsystem_spec(Options) ->
    {"sftp", {?MODULE, Options}}.


%%====================================================================
%% subsystem callbacks
%%====================================================================

%%--------------------------------------------------------------------
%% Function: init(Args) -> {ok, State}
%% Description: Initiates the server
%%--------------------------------------------------------------------
-doc false.
init(Options) ->
    {FileMod, FS0} =
        case proplists:get_value(file_handler, Options,
                                 {ssh_sftpd_file,[]}) of
            {F, S} ->
                {F, S};
            F ->
                {F, []}
        end,
    {{ok, Default}, FS1} = FileMod:get_cwd(FS0),
    CWD = proplists:get_value(cwd, Options, Default),
    
    Root0 = proplists:get_value(root, Options, ""),
    
    %% Get the root of the file system (symlinks must be followed,
    %% otherwise the realpath call won't work). But since symbolic links
    %% isn't supported on all platforms we have to use the root property
    %% supplied by the user.
    {Root, State} =
        case get_abs_path(resolve_symlinks(Root0,
                                           false,
                                           false,
                                           #state{root = Root0,
                                                  file_handler = FileMod,
                                                  file_state = FS1})) of
            {{ok, Root1}, State0} ->
                {Root1, State0#state{root_resolved = true}};
            {{error, _}, State0} ->
                {Root0, State0#state{root_resolved = false}}
        end,
    FollowSymlinksOutsideRoot = proplists:get_value(follow_symlinks_outside_root, Options, false),
    MaxLength = proplists:get_value(max_files, Options, 0),
    MaxHandles = proplists:get_value(max_handles, Options, 1000),
    MaxPath = proplists:get_value(max_path, Options, 4096),
    Vsn = proplists:get_value(sftpd_vsn, Options, 5),
    {ok,  State#state{cwd = CWD,
                      root = Root,
                      follow_symlinks_outside_root = FollowSymlinksOutsideRoot,
                      max_files = MaxLength,
                      max_handles = MaxHandles,
                      max_path = MaxPath,
		      options = Options,
		      handles = [], pending = <<>>,
		      xf = #ssh_xfer{vsn = Vsn, ext = []}}}.


%%--------------------------------------------------------------------
%% Function: handle_ssh_msg(Args) -> {ok, State} | {stop, ChannelId, State}
%%                        
%% Description: Handles channel messages
%%--------------------------------------------------------------------
-doc false.
handle_ssh_msg({ssh_cm, _ConnectionManager,
		{data, ChannelId, Type, Data}}, State) ->
    handle_data(Type, ChannelId, Data, State);

handle_ssh_msg({ssh_cm, _, {eof, ChannelId}}, State) ->
    {stop, ChannelId, State};

handle_ssh_msg({ssh_cm, _, {signal, _, _}}, State) ->
    %% Ignore signals according to RFC 4254 section 6.9.
    {ok, State};

handle_ssh_msg({ssh_cm, _, {exit_signal, ChannelId, Signal, Error, _}}, State) ->
    Report = io_lib:format("Connection closed by peer signal ~p~n Error ~p~n",
			   [Signal,Error]),
    error_logger:error_report(Report),
    {stop, ChannelId,  State};

handle_ssh_msg({ssh_cm, _, {exit_status, ChannelId, 0}}, State) ->
    {stop, ChannelId, State};

handle_ssh_msg({ssh_cm, _, {exit_status, ChannelId, Status}}, State) ->
    
    Report = io_lib:format("Connection closed by peer ~n Status ~p~n",
			   [Status]),
    error_logger:error_report(Report),
    {stop, ChannelId, State}.

%%--------------------------------------------------------------------
%% Function: handle_msg(Args) -> {ok, State} | {stop, ChannelId, State}
%%                        
%% Description: Handles other messages
%%--------------------------------------------------------------------
-doc false.
handle_msg({ssh_channel_up, ChannelId,  ConnectionManager}, 
	   #state{xf = Xf,
		 options = Options} = State) ->
    maybe_increase_recv_window(ConnectionManager,  ChannelId, Options),
    {ok,  State#state{xf = Xf#ssh_xfer{cm = ConnectionManager,
				       channel = ChannelId}}}.

%%--------------------------------------------------------------------
%% Function: terminate(Reason, State) -> void()
%% Description: This function is called by a gen_server when it is about to
%% terminate. It should be the opposite of Module:init/1 and do any necessary
%% cleaning up. When it returns, the gen_server terminates with Reason.
%% The return value is ignored.
%%--------------------------------------------------------------------
-doc false.
terminate(_, #state{handles=Handles, file_handler=FileMod, file_state=FS}) ->
    CloseFun = fun({_, file, {_, Fd}}, FS0) ->
		       {_Res, FS1} = FileMod:close(Fd, FS0),
		       FS1;
		  (_, FS0) ->
		       FS0
	       end,
    lists:foldl(CloseFun, FS, Handles),
    ok.

%%--------------------------------------------------------------------
%%% Internal functions
%%--------------------------------------------------------------------
handle_data(0, ChannelId, <<?UINT32(Len), Msg:Len/binary, Rest/binary>>,
	    State = #state{pending = <<>>}) ->
    <<Op, ?UINT32(ReqId), Data/binary>> = Msg,
    NewState = handle_op(Op, ReqId, Data, State),
    case Rest of
	<<>> ->
	    {ok, NewState};
	_ ->
	    handle_data(0, ChannelId, Rest, NewState)
    end;
handle_data(0, _ChannelId, Data, State = #state{pending = <<>>}) ->
    {ok, State#state{pending = Data}};
handle_data(0, ChannelId, Data0, State = #state{pending = Pending}) ->
    Data = <<Pending/binary, Data0/binary>>,
    Size = byte_size(Data),
    case Size > ?SSH_MAX_PACKET_SIZE of
        true ->
            ReportFun =
                fun([S]) ->
                        Report =
                            #{label => {error_logger, error_report},
                              report =>
                                  io_lib:format("SFTP packet size (~B) exceeds the limit!",
                                                [S])},
                        Meta =
                            #{error_logger =>
                                  #{tag => error_report,type => std_error},
                             report_cb => fun(#{report := Msg}) -> {Msg, []} end},
                        {Report, Meta}
                end,
            ?LOG_ERROR(ReportFun, [Size]),
            {stop, ChannelId, State};
        _ ->
            handle_data(0, ChannelId, Data, State#state{pending = <<>>})
    end;
handle_data(_Type, _ChannelId, _Data, State) ->
    %% Same as openssh sftpd, we ignore extended data
    {ok, State}.

%% From draft-ietf-secsh-filexfer-02 "The file handle strings MUST NOT be longer than 256 bytes."
handle_op(Request, ReqId, <<?UINT32(HLen), _/binary>>, State = #state{xf = XF})
  when (Request == ?SSH_FXP_CLOSE orelse
        Request == ?SSH_FXP_FSETSTAT orelse
        Request == ?SSH_FXP_FSTAT orelse
        Request == ?SSH_FXP_READ orelse
        Request == ?SSH_FXP_READDIR orelse
        Request == ?SSH_FXP_WRITE),
       HLen > 256 ->
    ssh_xfer:xf_send_status(XF, ReqId, ?SSH_FX_INVALID_HANDLE, "Invalid handle"),
    State;
handle_op(Request, ReqId, <<?UINT32(PLen), _/binary>>,
          State = #state{max_path = MaxPath, xf = XF})
  when (Request == ?SSH_FXP_LSTAT orelse
        Request == ?SSH_FXP_MKDIR orelse
        Request == ?SSH_FXP_OPEN orelse
        Request == ?SSH_FXP_OPENDIR orelse
        Request == ?SSH_FXP_READLINK orelse
        Request == ?SSH_FXP_REALPATH orelse
        Request == ?SSH_FXP_REMOVE orelse
        Request == ?SSH_FXP_RMDIR orelse
        Request == ?SSH_FXP_SETSTAT orelse
        Request == ?SSH_FXP_STAT),
       PLen > MaxPath ->
    ssh_xfer:xf_send_status(XF, ReqId, ?SSH_FX_NO_SUCH_PATH,
                            "No such path"),
    State;
handle_op(Request, ReqId, <<?UINT32(PLen), _:PLen/binary, ?UINT32(PLen2), _/binary>>,
          State = #state{max_path = MaxPath, xf = XF})
  when (Request == ?SSH_FXP_RENAME orelse
        Request == ?SSH_FXP_SYMLINK),
       (PLen > MaxPath orelse PLen2 > MaxPath) ->
    ssh_xfer:xf_send_status(XF, ReqId, ?SSH_FX_NO_SUCH_PATH,
                            "No such path"),
    State;
handle_op(?SSH_FXP_INIT, Version, B, State) when is_binary(B) ->
    XF = State#state.xf,
    Vsn = lists:min([XF#ssh_xfer.vsn, Version]),
    XF1 = XF#ssh_xfer{vsn = Vsn},
    ssh_xfer:xf_send_reply(XF1, ?SSH_FXP_VERSION, <<?UINT32(Vsn)>>),
    State#state{xf = XF1};
handle_op(?SSH_FXP_REALPATH, ReqId,
          <<?UINT32(RLen), RPath:RLen/binary>>,
          State0) ->
    Res = case State0#state.root of
              "" ->
                  get_abs_path(resolve_symlinks(relate_file_name(RPath, State0, false),
                                                false, false, State0));
              _ ->
                  get_vis_path(resolve_in_root(RPath, false, true, State0))
          end,
    case Res of
        {{ok, AbsPath}, State} ->
            XF = State#state.xf,
            Attr = #ssh_xfer_attr{type=directory},
            ssh_xfer:xf_send_name(XF, ReqId, AbsPath, Attr),
            State;
        {{error, _} = Error, State} ->
            send_status(Error, ReqId, State)
    end;
handle_op(?SSH_FXP_OPENDIR, ReqId,
	 <<?UINT32(RLen), RPath:RLen/binary>>,
	  State0 = #state{xf = #ssh_xfer{vsn = Vsn},
                          max_handles = MaxHandles}) ->
    
    case get_abs_path(resolve_in_root(RPath, false, true, State0)) of
        {{ok, AbsPath}, State1 = #state{file_handler = FileMod, file_state = FS0}} ->
            XF = State1#state.xf,
            {IsDir, FS1} = FileMod:is_dir(AbsPath, FS0),
            State = State1#state{file_state = FS1},
            HandlesCnt = length(State#state.handles),
            case IsDir of
                false when Vsn > 5 ->
                    ssh_xfer:xf_send_status(XF, ReqId, ?SSH_FX_NOT_A_DIRECTORY,
                                            "Not a directory"),
                    State;
                false ->
                    ssh_xfer:xf_send_status(XF, ReqId, ?SSH_FX_FAILURE,
                                            "Not a directory"),
                    State;
                true when HandlesCnt < MaxHandles ->
                    add_handle(State, XF, ReqId, directory, {AbsPath, unread});
                true ->
                    ssh_xfer:xf_send_status(XF, ReqId, ?SSH_FX_FAILURE,
                                            "max_handles limit reached"),
                    State
            end;
        {{error, _} = Error, State} ->
            send_status(Error, ReqId, State)
    end;
handle_op(?SSH_FXP_READDIR, ReqId,
	  <<?UINT32(HLen), BinHandle:HLen/binary>>,
	  State) ->
    XF = State#state.xf,
    case get_handle(State#state.handles, BinHandle) of
	{_Handle, directory, {_AbsPath, eof}} ->
	    ssh_xfer:xf_send_status(XF, ReqId, ?SSH_FX_EOF),
	    State;
	{Handle, directory, {AbsPath, Status}} ->
	    read_dir(State, XF, ReqId, Handle, AbsPath, Status);
	_ ->
	    ssh_xfer:xf_send_status(XF, ReqId, ?SSH_FX_INVALID_HANDLE),
	    State
    end;
handle_op(?SSH_FXP_CLOSE,  ReqId,
	  <<?UINT32(HLen), BinHandle:HLen/binary>>,
	  State = #state{handles = Handles, xf = XF,
			 file_handler = FileMod, file_state = FS0}) ->
    case get_handle(Handles, BinHandle) of
	{Handle, Type, T} ->
	    FS1 = case Type of
			     file ->
				 close_our_file(T, FileMod, FS0);
			     _ ->
				 FS0
			 end,
	    ssh_xfer:xf_send_status(XF, ReqId, ?SSH_FX_OK),
	    State#state{handles = lists:keydelete(Handle, 1, Handles),
			file_state = FS1};
	_ ->
	    ssh_xfer:xf_send_status(XF, ReqId, ?SSH_FX_INVALID_HANDLE),
	    State
    end;
handle_op(?SSH_FXP_LSTAT, ReqId, Data, State) ->
    stat((State#state.xf)#ssh_xfer.vsn, ReqId, Data, State, read_link_info);
handle_op(?SSH_FXP_STAT, ReqId, Data, State) ->
    stat((State#state.xf)#ssh_xfer.vsn, ReqId, Data, State, read_file_info);
handle_op(?SSH_FXP_FSTAT, ReqId, Data, State) ->
    fstat((State#state.xf)#ssh_xfer.vsn, ReqId, Data, State);
handle_op(?SSH_FXP_OPEN, ReqId, Data, State) ->
    open((State#state.xf)#ssh_xfer.vsn, ReqId, Data, State);
handle_op(?SSH_FXP_READ, ReqId, <<?UINT32(HLen), BinHandle:HLen/binary,
				 ?UINT64(Offset), ?UINT32(Len0)>>,
	  State) ->
    case get_handle(State#state.handles, BinHandle) of
	{_Handle, file, {_AbsPath, IoDevice}} ->
        Len = min(?SFTP_MAX_READ_SIZE, Len0),
	    read_file(ReqId, IoDevice, Offset, Len, State);
	_ ->
	    ssh_xfer:xf_send_status(State#state.xf, ReqId, 
				    ?SSH_FX_INVALID_HANDLE),
	    State
    end;
handle_op(?SSH_FXP_WRITE, ReqId,
	  <<?UINT32(HLen), BinHandle:HLen/binary, ?UINT64(Offset),
	   ?UINT32(Len), Data:Len/binary>>, State) ->
    case get_handle(State#state.handles, BinHandle) of
	{_Handle, file, {_AbsPath, IoDevice}} ->
	    write_file(ReqId, IoDevice, Offset, Data, State);
	_ ->
	    ssh_xfer:xf_send_status(State#state.xf, ReqId,
				    ?SSH_FX_INVALID_HANDLE),
	    State
    end;
handle_op(?SSH_FXP_READLINK, ReqId, <<?UINT32(PLen), RelPath:PLen/binary>>, State0) ->
    case resolve_in_root(RelPath, false, false, State0) of
        {{ok, AbsPath, _VisPath, Base}, State1 = #state{file_handler = FileMod, file_state = FS0}} ->
            {Res1, FS1} = FileMod:read_link(AbsPath, FS0),
            case Res1 of
                {ok, NewPath} ->
                    State2 = State1#state{file_state = FS1},
                    case readlink_name(AbsPath, NewPath, Base, State2) of
                        {{ok, ChrootedPath}, State} ->
                            ssh_xfer:xf_send_name(State#state.xf, ReqId, ChrootedPath,
                                                  #ssh_xfer_attr{type=regular}),
                            State;
                        {{error, Error}, State} ->
                            ssh_xfer:xf_send_status(State#state.xf, ReqId,
                                                    ssh_xfer:encode_erlang_status(Error)),
                            State
                    end;
                {error, Error} ->
                    ssh_xfer:xf_send_status(State1#state.xf, ReqId,
                                            ssh_xfer:encode_erlang_status(Error)),
                    State1#state{file_state = FS1}
            end;
        {{error, _} = Error, State} ->
            send_status(Error, ReqId, State)
    end;
handle_op(?SSH_FXP_SETSTAT, ReqId, <<?UINT32(PLen), BPath:PLen/binary,
				    Attr/binary>>, State0) ->
    case get_abs_path(resolve_in_root(BPath, false, true, State0)) of
        {{ok, Path}, State1} ->
            {Status, State} = set_stat(Attr, Path, State1),
            send_status(Status, ReqId, State);
        {{error, _} = Error, State} ->
            send_status(Error, ReqId, State)
    end;
handle_op(?SSH_FXP_MKDIR, ReqId, <<?UINT32(PLen), BPath:PLen/binary,
                                  Attr/binary>>, State0) ->
    case get_abs_path(resolve_in_root(BPath, true, false, State0)) of
        {{ok, Path}, State1 = #state{file_handler = FileMod, file_state = FS0}} ->
            {Res, FS1} = FileMod:make_dir(Path, FS0),
            State2 = State1#state{file_state = FS1},
            case Res of
                ok ->
                    {_, State} = set_stat(Attr, Path, State2),
                    send_status(ok, ReqId, State);
                {error, Error} ->
                    send_status({error, Error}, ReqId, State2)
            end;
        {{error, _} = Error, State} ->
            send_status(Error, ReqId, State)
    end;
handle_op(?SSH_FXP_FSETSTAT, ReqId, <<?UINT32(HLen), BinHandle:HLen/binary, 
				     Attr/binary>>, 
	  State0 = #state{handles = Handles}) ->

    case get_handle(Handles, BinHandle) of
	{_Handle, _Type, {AbsPath,_}} ->
	    {Status, State1} = set_stat(Attr, AbsPath, State0),
	    send_status(Status, ReqId, State1);
	_ ->
	    ssh_xfer:xf_send_status(State0#state.xf, ReqId,
				    ?SSH_FX_INVALID_HANDLE),
	    State0
    end;
handle_op(?SSH_FXP_REMOVE, ReqId, <<?UINT32(PLen), BPath:PLen/binary>>, 
          State0 = #state{xf = #ssh_xfer{vsn = Vsn}}) ->
    case get_abs_path(resolve_in_root(BPath, false, false, State0)) of
        {{ok, Path}, State1 = #state{file_handler = FileMod, file_state = FS0}} ->
            {IsDir, FS1} = FileMod:is_dir(Path, FS0),
            State2 = State1#state{file_state = FS1},
            case IsDir of %% This version 6 we still have ver 5
                true when Vsn > 5 ->
                    ssh_xfer:xf_send_status(State2#state.xf, ReqId,
                                            ?SSH_FX_FILE_IS_A_DIRECTORY, "File is a directory"),
                    State2;
                true ->
                    ssh_xfer:xf_send_status(State2#state.xf, ReqId,
                                            ?SSH_FX_FAILURE, "File is a directory"),
                    State2;
                false ->
                    {Status, FS2} = FileMod:delete(Path, FS1),
                    State = State2#state{file_state = FS2},
                    send_status(Status, ReqId, State)
            end;
        {{error, _} = Error, State} ->
            send_status(Error, ReqId, State)
    end;
handle_op(?SSH_FXP_RMDIR, ReqId, <<?UINT32(PLen), BPath:PLen/binary>>, State0) ->
    case get_abs_path(resolve_in_root(BPath, false, false, State0)) of
        {{ok, Path}, State1 = #state{file_handler = FileMod, file_state = FS0}} ->
            {Status, FS1} = FileMod:del_dir(Path, FS0),
            State = State1#state{file_state = FS1},
            send_status(Status, ReqId, State);
        {{error, _} = Error, State} ->
            send_status(Error, ReqId, State)
    end;

handle_op(?SSH_FXP_RENAME, ReqId,
  	  Bin = <<?UINT32(PLen), _:PLen/binary, ?UINT32(PLen2), _:PLen2/binary>>,
  	  State = #state{xf = #ssh_xfer{vsn = Vsn}}) when Vsn==3; Vsn==4  ->
    handle_op(?SSH_FXP_RENAME, ReqId, <<Bin/binary, 0:32>>, State);

handle_op(?SSH_FXP_RENAME, ReqId,
	  <<?UINT32(PLen), BPath:PLen/binary, ?UINT32(PLen2), BPath2:PLen2/binary, ?UINT32(Flags)>>,
          State0) ->
    case resolve_rename_paths(BPath, BPath2, State0) of
        {ok, Path, Path2, State1 = #state{file_handler = FileMod, file_state = FS0}} ->
            case Flags band ?SSH_FXP_RENAME_ATOMIC of
                0 ->
                    case Flags band ?SSH_FXP_RENAME_OVERWRITE of
                        0 ->
                            {Res, FS1} = FileMod:read_link_info(Path2, FS0),
                            State = State1#state{file_state = FS1},
                            case Res of
                                {ok, _Info} ->
                                    ssh_xfer:xf_send_status(
                                      State#state.xf,
                                      ReqId,
                                      ?SSH_FX_FILE_ALREADY_EXISTS),
                                    State;
                                _ ->
                                    rename(Path, Path2, ReqId, State)
                            end;
                        _ ->
                            rename(Path, Path2, ReqId, State1)
                    end;
                _ ->
                    ssh_xfer:xf_send_status(State1#state.xf, ReqId,
                                            ?SSH_FX_OP_UNSUPPORTED),
                    State1
            end;
        {{error, _} = Error, State} ->
            send_status(Error, ReqId, State)
    end;
handle_op(?SSH_FXP_SYMLINK, ReqId,
	  <<?UINT32(PLen), Link:PLen/binary, ?UINT32(PLen2),
	    Target:PLen2/binary>>, 
          State0) ->
    case get_abs_path(resolve_in_root(Link, true, false, State0)) of
        {{ok, LinkPath}, State1 = #state{file_handler = FileMod, file_state = FS0}} ->
            TargetPath = relate_file_name(Target, State1),
            {Status, FS1} = FileMod:make_symlink(TargetPath, LinkPath, FS0),
            State = State1#state{file_state = FS1},
            send_status(Status, ReqId, State);
        {{error, _} = Error, State} ->
            send_status(Error, ReqId, State)
    end.

readlink_name(AbsPath, NewPath, Base, #state{follow_symlinks_outside_root = false} = State) ->
    RawTarget = filename:absname(NewPath, filename:dirname(AbsPath)),
    {chroot_filename(canonicalize_filename(RawTarget), Base, State), State};
readlink_name(AbsPath, NewPath, Base, #state{root = Root} = State0) ->
    RawTarget = filename:absname(NewPath, filename:dirname(AbsPath)),
    Comps = filename:split(RawTarget),
    Fallback = case lists:member(".", Comps) orelse lists:member("..", Comps) of
                   true -> {error, enoent};
                   false -> chroot_filename(canonicalize_filename(RawTarget), Base, State0)
               end,
    ContBase = case is_within_root(Root, RawTarget) of
                   true -> ?ROOT_BASE(Root);
                   false -> get_containing_base(RawTarget, Base)
               end,
    case ContBase =/= none andalso not lists:member("..", Comps) of
        true ->
            ClientPath = visible_path(ContBase, RawTarget),
            case resolve_in_root(ClientPath, true, false, State0) of
                {{ok, _AbsTarget, VisPath, _}, State} ->
                    {{ok, VisPath}, State};
                {{error, _}, State} ->
                    {Fallback, State}
            end;
        false ->
            case resolve_parent(RawTarget, false, State0) of
                {{ok, Target, _}, State} ->
                    {chroot_filename(Target, Base, State), State};
                {{error, _}, State} ->
                    {Fallback, State}
            end
    end.

new_handle_id([]) -> 0;
new_handle_id([{_, _, _} | _] = Handles) ->
    {HandleIds, _, _} = lists:unzip3(Handles),
    new_handle_id(lists:sort(HandleIds));
new_handle_id(HandleIds) ->
    find_gap(HandleIds).

find_gap([Id]) -> % no gap found
    Id + 1;
find_gap([Id1, Id2 | _]) when Id2 - Id1 > 1 -> % gap found
    Id1 + 1;
find_gap([_, Id | Rest]) ->
    find_gap([Id | Rest]).

add_handle(State, XF, ReqId, Type, DirFileTuple) ->
    Handles = State#state.handles,
    HandleId = new_handle_id(Handles),
    ssh_xfer:xf_send_handle(XF, ReqId, integer_to_list(HandleId)),
    %% OBS: If you change handles-tuple also change new_handle_id!
    State#state{handles = [{HandleId, Type, DirFileTuple} | Handles]}.
    
get_handle(Handles, BinHandle) ->
    case (catch binary_to_integer(BinHandle)) of
	I when is_integer(I) ->
	    case lists:keysearch(I, 1, Handles) of
		{value, T} -> T;
		false -> error
	    end;
	_ ->
	    error
    end.

%%% read_dir/5: read directory, send names, and return new state
read_dir(State0 = #state{file_handler = FileMod, max_files = MaxLength, file_state = FS0},
	 XF = #ssh_xfer{cm = _CM, channel = _Channel, vsn = Vsn}, ReqId, Handle, AbsPath, {cache, Files}) ->
    if
	length(Files) > MaxLength ->
	    {ToSend, NewCache} = lists:split(MaxLength, Files),
	    {NamesAndAttrs, FS1} = get_attrs(AbsPath, ToSend, FileMod, FS0, Vsn),
	    ssh_xfer:xf_send_names(XF, ReqId, NamesAndAttrs),
	    Handles = lists:keyreplace(Handle, 1,
				       State0#state.handles,
				       {Handle, directory, {AbsPath,{cache, NewCache}}}),
	    State0#state{handles = Handles, file_state = FS1};
	true ->
	    {NamesAndAttrs, FS1} = get_attrs(AbsPath, Files, FileMod, FS0, Vsn),
	    ssh_xfer:xf_send_names(XF, ReqId, NamesAndAttrs),
	    Handles = lists:keyreplace(Handle, 1,
				       State0#state.handles,
				       {Handle, directory, {AbsPath,eof}}),
	    State0#state{handles = Handles, file_state = FS1}
    end;
read_dir(State0 = #state{file_handler = FileMod, max_files = MaxLength, file_state = FS0},
	 XF = #ssh_xfer{cm = _CM, channel = _Channel, vsn = Vsn}, ReqId, Handle, AbsPath, _Status) ->
    {Res, FS1} = FileMod:list_dir(AbsPath, FS0),
    case Res of
	{ok, Files} when MaxLength == 0 orelse MaxLength > length(Files) ->
	    {NamesAndAttrs, FS2} = get_attrs(AbsPath, Files, FileMod, FS1, Vsn),
	    ssh_xfer:xf_send_names(XF, ReqId, NamesAndAttrs),
	    Handles = lists:keyreplace(Handle, 1,
				       State0#state.handles,
				       {Handle, directory, {AbsPath,eof}}),
	    State0#state{handles = Handles, file_state = FS2};
	{ok, Files} ->
	    {ToSend, Cache} = lists:split(MaxLength, Files),
	    {NamesAndAttrs, FS2} = get_attrs(AbsPath, ToSend, FileMod, FS1, Vsn),
	    ssh_xfer:xf_send_names(XF, ReqId, NamesAndAttrs),
	    Handles = lists:keyreplace(Handle, 1,
				       State0#state.handles,
				       {Handle, directory, {AbsPath,{cache, Cache}}}),
	    State0#state{handles = Handles, file_state = FS2};
	{error, Error} ->
	    State1 = State0#state{file_state = FS1},
	    send_status({error, Error}, ReqId, State1)
    end.

type_to_string(regular)   -> "-";
type_to_string(directory) -> "d";
type_to_string(symlink)   -> "s";
type_to_string(device)   -> "?";
type_to_string(undefined)   -> "?";
type_to_string(other)   -> "?".

%% Converts a numeric mode to its human-readable representation
mode_to_string(Mode) ->
    mode_to_string(Mode, "xwrxwrxwr", []).
mode_to_string(Mode, [C|T], Acc) when Mode band 1 =:= 1 ->
    mode_to_string(Mode bsr 1, T, [C|Acc]);
mode_to_string(Mode, [_|T], Acc) ->
    mode_to_string(Mode bsr 1, T, [$-|Acc]);
mode_to_string(_, [], Acc) ->
    Acc.

%% Converts a POSIX time to a readable string
time_to_string({{Y, Mon, Day}, {H, Min, _}}) ->
    io_lib:format("~s ~2w ~s:~s ~w", [month(Mon), Day, two_d(H), two_d(Min), Y]).

two_d(N) ->
    tl(integer_to_list(N + 100)).

month(1) -> "Jan";
month(2) -> "Feb";
month(3) -> "Mar";
month(4) -> "Apr";
month(5) -> "May";
month(6) -> "Jun";
month(7) -> "Jul";
month(8) -> "Aug";
month(9) -> "Sep";
month(10) -> "Oct";
month(11) -> "Nov";
month(12) -> "Dec".

longame({Name, Type, Size, Mtime, Mode, Uid, Gid}) ->
	io_lib:format("~s~s ~4w/~-4w ~7w ~s ~s\n", 
           [type_to_string(Type), mode_to_string(Mode),
           Uid, Gid, Size, time_to_string(Mtime), Name]).

%%% get_long_name: get file longname (version 3)
%%% format output : -rwxr-xr-x   1 uid/gid    348911 Mar 25 14:29 t-filexfer
get_long_name(FileName, I) when is_record(I, file_info) ->
    longame({FileName, I#file_info.type, I#file_info.size, I#file_info.mtime, 
        I#file_info.mode, I#file_info.uid, I#file_info.gid}).

%%% get_attrs: get stat of each file and return
get_attrs(AbsBase, Files, FileMod, FS, Vsn) ->
    get_attrs(AbsBase, Files, FileMod, FS, Vsn, []).

get_attrs(_AbsBase, [], _FileMod, FS, _Vsn, Acc) ->
    {lists:reverse(Acc), FS};
get_attrs(AbsBase, [F | Rest], FileMod, FS0, Vsn, Acc) ->
    Path = filename:absname(F, AbsBase),
    case FileMod:read_link_info(Path, FS0) of
	{{ok, Info}, FS1} ->
		Name = if Vsn =< 3 ->
			 LongName = get_long_name(F, Info),
		     {F, LongName};
		 true ->
			 F
	     end,
	    Attrs = ssh_sftp:info_to_attr(Info),
	    get_attrs(AbsBase, Rest, FileMod, FS1, Vsn, [{Name, Attrs} | Acc]);
	{{error, Msg}, FS1} when 
              Msg == enoent ;   % The item has disappeared after reading the list of items to check
              Msg == eacces ->  % You are not allowed to read this
            %% Skip this F and check the remaining Rest
	    get_attrs(AbsBase, Rest, FileMod, FS1, Vsn, Acc);
	{Error, FS1} ->
	    {Error, FS1}
    end.

close_our_file({_,Fd}, FileMod, FS0) ->
    {_Res, FS1} = FileMod:close(Fd, FS0),
    FS1.

%%% stat: do the stat
stat(_Vsn, ReqId, Data, State, F) ->
    <<?UINT32(BLen), BPath:BLen/binary, _/binary>> = Data,
    stat(ReqId, BPath, State, F).

fstat(Vsn, ReqId, Data, State) when Vsn =< 3->
    <<?UINT32(HLen), Handle:HLen/binary>> = Data,
    fstat(ReqId, Handle, State);
fstat(Vsn, ReqId, Data, State) when Vsn >= 4->
    <<?UINT32(HLen), Handle:HLen/binary, ?UINT32(_Flags)>> = Data,
    fstat(ReqId, Handle, State).

fstat(ReqId, BinHandle, State) ->
    case get_handle(State#state.handles, BinHandle) of
	{_Handle, _Type, {AbsPath, _}} ->
	    do_stat(ReqId, AbsPath, State, read_file_info);
	_ ->
	    ssh_xfer:xf_send_status(State#state.xf, ReqId, 
				    ?SSH_FX_INVALID_HANDLE),
	    State
    end.

stat(ReqId, RelPath, State0, F) ->
    case resolve_in_root(RelPath, false, F =:= read_file_info, State0) of
        {{ok, AbsPath, _VisPath, _Base}, State} ->
            do_stat(ReqId, AbsPath, State, F);
        {{error, _} = Error, State} ->
            send_status(Error, ReqId, State)
    end.

do_stat(ReqId, AbsPath, State0=#state{file_handler=FileMod, file_state=FS0}, F) ->
    XF = State0#state.xf,
    {Res, FS1} = FileMod:F(AbsPath, FS0),
    State1 = State0#state{file_state = FS1},
    case Res of
	{ok, FileInfo} ->
	    ssh_xfer:xf_send_attr(XF, ReqId,
				  ssh_sftp:info_to_attr(FileInfo)),
	    State1;
	{error, E} ->
	    send_status({error, E}, ReqId, State1)
    end.

sftp_to_erlang_flag(read, Vsn) when Vsn == 3;
				    Vsn == 4 ->
    read;
sftp_to_erlang_flag(write, Vsn) when Vsn == 3;
				     Vsn == 4 ->
    write;
sftp_to_erlang_flag(append, Vsn) when Vsn == 3;
				      Vsn == 4 ->
    append;
sftp_to_erlang_flag(creat, Vsn) when Vsn == 3;
				     Vsn == 4 ->
    write;
sftp_to_erlang_flag(trunc, Vsn) when Vsn == 3;
				     Vsn == 4 ->
    write;
sftp_to_erlang_flag(excl, Vsn) when Vsn == 3;
				    Vsn == 4 ->
    read;
sftp_to_erlang_flag(create_new, Vsn)  when Vsn > 4 ->
    write;
sftp_to_erlang_flag(create_truncate, Vsn) when Vsn > 4 ->
    write;
sftp_to_erlang_flag(open_existing, Vsn)  when Vsn > 4 ->
    read;
sftp_to_erlang_flag(open_or_create, Vsn) when Vsn > 4 ->
    write;
sftp_to_erlang_flag(truncate_existing, Vsn) when Vsn > 4 ->
    write;
sftp_to_erlang_flag(append_data, Vsn)  when Vsn > 4 ->
    append;
sftp_to_erlang_flag(append_data_atomic, Vsn) when Vsn > 4  ->
    append;
sftp_to_erlang_flag(_, _) ->
    read.

sftp_to_erlang_flags(Flags, Vsn) ->
    lists:map(fun(Flag) -> 
		      sftp_to_erlang_flag(Flag, Vsn) 
	      end, Flags).

sftp_to_erlang_access_flag(read_data, _) ->
    read;
sftp_to_erlang_access_flag(list_directory, _) ->
    read;
sftp_to_erlang_access_flag(write_data, _) ->
    write;
sftp_to_erlang_access_flag(append_data, _) ->
    append;
sftp_to_erlang_access_flag(add_subdirectory, _) ->
    read;
sftp_to_erlang_access_flag(add_file, _) ->
    write;
sftp_to_erlang_access_flag(write_attributes, _) ->
    write;
sftp_to_erlang_access_flag(_, _) ->
    read.
sftp_to_erlang_access_flags(Flags, Vsn) ->
    lists:map(fun(Flag) -> 
		      sftp_to_erlang_access_flag(Flag, Vsn)
	      end, Flags).

open(Vsn, ReqId, Data, State) when Vsn =< 3 ->
    <<?UINT32(BLen), BPath:BLen/binary, ?UINT32(PFlags),
     _Attrs/binary>> = Data,
    FlagBits = ssh_xfer:decode_open_flags(Vsn, PFlags),
    Flags = lists:usort(sftp_to_erlang_flags(FlagBits, Vsn)),
    do_open(ReqId, State, BPath, Flags);
open(Vsn, ReqId, Data, State) when Vsn >= 4 ->
    <<?UINT32(BLen), BPath:BLen/binary, ?UINT32(Access),
     ?UINT32(PFlags), _Attrs/binary>> = Data,
    FlagBits = ssh_xfer:decode_open_flags(Vsn, PFlags),
    AcessBits = ssh_xfer:decode_ace_mask(Access),
    %% TODO: There are still flags that are not
    %% fully handled as SSH_FXF_ACCESS_TEXT_MODE and
    %% a lot a ACE flags, the later we may not need 
    %% to understand as they are NFS flags
    AcessFlags = sftp_to_erlang_access_flags(AcessBits, Vsn),
    Flags = lists:usort(sftp_to_erlang_flags(FlagBits, Vsn) ++ AcessFlags),
    do_open(ReqId, State, BPath, Flags).

do_open(ReqId, State0, Path, Flags) ->
    #state{xf = #ssh_xfer{vsn = Vsn}, max_handles = MaxHandles} = State0,
    HandlesCnt = length(State0#state.handles),
    %% TODO: It seems we don't handle open flags properly, and create non-existing file when we
    %% shouldn't. Resolve this separately.
    case resolve_in_root(Path, true, true, State0) of
        {{ok, AbsPath, _VisPath, _Base}, State1 = #state{file_handler = FileMod, file_state = FS0}} ->
            {IsDir, FS1} = FileMod:is_dir(AbsPath, FS0),
            State2 = State1#state{file_state = FS1},
            case IsDir of
                true when Vsn > 5 ->
                    ssh_xfer:xf_send_status(State2#state.xf, ReqId,
                                            ?SSH_FX_FILE_IS_A_DIRECTORY, "File is a directory"),
                    State2;
                true ->
                    ssh_xfer:xf_send_status(State2#state.xf, ReqId,
                                            ?SSH_FX_FAILURE, "File is a directory"),
                    State2;
                false when HandlesCnt < MaxHandles ->
                    OpenFlags = [binary | Flags],
                    {Res, FS2} = FileMod:open(AbsPath, OpenFlags, FS1),
                    State = State2#state{file_state = FS2},
                    case Res of
                        {ok, IoDevice} ->
                            add_handle(State, State0#state.xf, ReqId, file, {AbsPath,IoDevice});
                        {error, Error} ->
                            ssh_xfer:xf_send_status(State#state.xf, ReqId,
                                                    ssh_xfer:encode_erlang_status(Error)),
                            State
                    end;
                false ->
                    ssh_xfer:xf_send_status(State2#state.xf, ReqId,
                                            ?SSH_FX_FAILURE, "max_handles limit reached"),
                    State2
            end;
        {{error, _} = Error, State} ->
            send_status(Error, ReqId, State)
    end.

%% resolve all symlinks in a path
resolve_symlinks(Path, AllowLastMissing, Clamp, #state{root = Root} = State0) ->
    case resolve_symlinks_1(Path, AllowLastMissing, 32, Clamp, State0, ?ROOT_BASE(Root)) of
        {{ok, AccPath, Base}, _LinkCnt, State} ->
            {{ok, AccPath, Base}, State};
        {Error, State} ->
            {Error, State}
    end.

resolve_symlinks_1(Path, AllowLastMissing, LinkCnt, Clamp, State, Base) ->
    resolve_symlinks_2(filename:split(Path), AllowLastMissing, LinkCnt, Clamp, State, Base, []).

resolve_symlinks_2(["." | RestPath], AllowLastMissing, LinkCnt, Clamp, State0, Base, AccPath) ->
    case is_dir(AccPath, State0) of
        {true, State} ->
            resolve_symlinks_2(RestPath, AllowLastMissing, LinkCnt, Clamp, State, Base, AccPath);
        {false, State} ->
            %% Path cannot continue if last element is not directory
            %% "ls file/."
            %% "ls: cannot access 'file/.: Not a directory"
            {{error, enotdir}, State}
    end;
resolve_symlinks_2([".." | RestPath], AllowLastMissing, LinkCnt, Clamp,
                   #state{root = Root} = State, {AccPath, _, Up} = Base, AccPath) when Clamp, Root =/= "" ->
    %% If root directory is set, make .. a noop so client gets clamped at root directory
    %% instead of getting an error. If we're outside root directory via symlink, going to ..
    %% leaves the symlink and goes back to previous directory in client visible path.
    %% Only applied to client supplied path components (Clamp == true),
    %% symlink targets are resolved with Clamp = false.
    case Up of
        undefined ->
            resolve_symlinks_2(RestPath, AllowLastMissing, LinkCnt, Clamp, State, Base, AccPath);
        {LinkDir, UpBase} ->
            resolve_symlinks_2(RestPath, AllowLastMissing, LinkCnt, Clamp, State, UpBase, LinkDir)
    end;
resolve_symlinks_2([".." | RestPath], AllowLastMissing, LinkCnt, Clamp, State0, Base, AccPath) ->
    case is_dir(AccPath, State0) of
        {true, State} ->
            Path = drop_last_path_component(AccPath),
            resolve_symlinks_2(RestPath, AllowLastMissing, LinkCnt, Clamp, State, Base, Path);
        {false, State} ->
            %% Path cannot continue if last element is not directory
            %% "ls file/.."
            %% "ls: cannot access 'file/..: Not a directory"
            {{error, enotdir}, State}
    end;
resolve_symlinks_2([PathComp | RestPath], AllowLastMissing, LinkCnt0, Clamp, State0, Base0, AccPath0) ->
    #state{file_handler = FileMod, file_state = FS0} = State0,
    AccPath = filename:join(AccPath0, PathComp),
    {Res, FS1} = FileMod:read_link(AccPath, FS0),
    State1 = State0#state{file_state = FS1},
    case Res of
        {ok, _Target0} when LinkCnt0 =:= 0 ->
            %% Too many links (there might be a symlink loop)
            {{error, emlink}, State1};
        {ok, Target0} -> % path is a symlink
            %% The target may be a relative or an absolute path and
            %% may contain symlinks
            Target1 = filename:absname(Target0, AccPath0),
            AllowMissing = AllowLastMissing andalso RestPath =:= [],
            %% Set Clamp = false, so symlink targets don't get clamped to root, they should return
            %% error for such cases instead
            case resolve_symlinks_1(Target1, AllowMissing, LinkCnt0-1, false, State1, Base0) of
                {{ok, Target, Base0}, LinkCnt, #state{root = Root} = State2} when Clamp, Root =/= "" ->
                    %% Clamp == true, user supplied path, check if it's within configured root, or
                    %% current base, get next base if target points to directory or to a file
                    %% as last component
                    %% resolve_symlinks_1 couldn't change the base, because it was executed with
                    %% Clamp = false
                    case next_base(Target, AccPath0, PathComp, Base0, State2) of
                        {ok, Base, State3} ->
                            case is_dir_or_last(Target, RestPath, State3) of
                                {true, State} ->
                                    resolve_symlinks_2(RestPath, AllowLastMissing, LinkCnt, Clamp,
                                                       State, Base, Target);
                                {false, State} ->
                                    {{error, enotdir}, State}
                            end;
                        Other ->
                            Other
                    end;
                {{ok, Target, Base0}, LinkCnt, State} ->
                    %% Clamp == false, we process such symlink targets even if they go outside configured
                    %% root. They will be rejected if final path ends outside root, otherwise we allow
                    %% to escape root temporarily if the final path goes back into root.
                    resolve_symlinks_2(RestPath, AllowLastMissing, LinkCnt, Clamp, State, Base0, Target);
                {Error, State} ->
                    {Error, State}
            end;
        {error, einval} -> % path exists, but is not a symlink
            resolve_symlinks_2(RestPath, AllowLastMissing, LinkCnt0, Clamp, State1, Base0, AccPath);
        {error, enoent} when AllowLastMissing, RestPath =:= [] ->
            {{ok, AccPath, Base0}, LinkCnt0, State1};
        {error, _} = Error ->
            {Error, State1}
    end;
resolve_symlinks_2([], _AllowLastMissing, LinkCnt, _Clamp, State, Base, AccPath) ->
    {{ok, AccPath, Base}, LinkCnt, State}.


next_base(Target, LinkDir, PathComp, {BaseDir, _, _} = Base,
          #state{root = Root, follow_symlinks_outside_root = Follow} = State) ->
    case {is_within_root(Root, Target), is_within_root(BaseDir, Target)} of
        {true, _} ->
            %% Link target is within root, reset base to root
            {ok, ?ROOT_BASE(Root), State};
        {false, true} when Follow ->
            %% Link target is within base, but not within root (base is not under root)
            %% keep this base
            {ok, Base, State};
        {false, false} when Follow ->
            %% Link target is outside base and root, figure out the new base
            case is_within_root(BaseDir, LinkDir) of
                true ->
                    LinkVis = filename:join(visible_path(Base, LinkDir), PathComp),
                    NewBase = {Target, LinkVis, {LinkDir, Base}},
                    {ok, NewBase, State};
                false ->
                    {{error, enoent}, State}
            end;
        _ ->
            {{error, enoent}, State}
    end.

is_dir_or_last(_Target, [], State) ->
    {true, State};
is_dir_or_last(Target, _RestPath, State) ->
    is_dir(Target, State).

%% The File argument is always in a user visible file system, i.e.
%% is under Root and is relative to CWD or Root, if starts with "/".
%% The result of the function is always an absolute path in a
%% "backend" file system.
relate_file_name(File, State) ->
    relate_file_name(File, State, _Canonicalize=true).

relate_file_name(File, State, Canonicalize) when is_binary(File) ->
    relate_file_name(unicode:characters_to_list(File), State, Canonicalize);
relate_file_name(File, #state{cwd = CWD, root = ""}, Canonicalize) ->
    relate_filename_to_path(File, CWD, Canonicalize);
relate_file_name(File, #state{cwd = CWD, root = Root}, Canonicalize) ->
    CWD1 = case is_within_root(Root, CWD) of
	       true  -> CWD;
	       false -> Root
	   end,
    AbsFile = case make_relative_filename(File) of
		  File ->
		       relate_filename_to_path(File, CWD1, Canonicalize);
		  RelFile ->
		       relate_filename_to_path(RelFile, Root, Canonicalize)
	      end,
    case is_within_root(Root, AbsFile) of
	true  -> AbsFile;
	false -> Root
    end.

is_within_root(Root, File) ->
    RootParts = filename:split(Root),
    FileParts = filename:split(File),
    is_prefix_components(RootParts, FileParts).

%% Verify if request file path is within configured root directory
is_prefix_components([], _) ->
    true;
is_prefix_components([H|T1], [H|T2]) ->
    is_prefix_components(T1, T2);
is_prefix_components(_, _) ->
    false.

%% Remove leading slash (/), if any, in order to make the filename
%% relative (to the root)
make_relative_filename("/")       -> "./"; % Make it relative and preserve /
make_relative_filename("/"++File) -> File;
make_relative_filename(File)      -> File.

relate_filename_to_path(File0, Path, Canonicalize) ->
    File1 = filename:absname(File0, Path),
    File2 = if Canonicalize -> canonicalize_filename(File1);
	       true         -> File1
	    end,
    ensure_trailing_slash_is_preserved(File0, File2).

%% It seems as if the openssh client (observed with the
%% openssh-4.2p1-18.30 package on SLED 10), and possibly other clients
%% as well (Maverick?), rely on the fact that a trailing slash (/) is
%% preserved.  If trailing slashes aren't preserved, symlinks which
%% point at directories won't be properly identified as directories.
%%
%% A failing example: 
%%
%%    1) assume the following directory structure:
%%       $ mkdir /tmp/symlink-target
%%       $ touch /tmp/symlink-target/foo
%%       $ ln -s /tmp/symlink-target /tmp/symlink
%%
%%    2) login using the sftp client in openssh
%%       sftp> cd /tmp/
%%       sftp> ls symlink-target
%%       symlink-target/foo   
%%       sftp> ls symlink
%%       symlink/                 <===== foo should have been visible here
%%       sftp> cd symlink-target
%%       sftp> ls
%%       foo  
%%       sftp> cd ..
%%       sftp> cd symlink
%%       sftp> ls
%%                                <===== foo should have been visible here
%%
%% The symlinks are resolved by file:read_link_info/1 only if the path
%% has a trailing slash, which seems to something that some of the
%% sftp clients utilize:
%%
%%    1> file:read_link_info(".../symlink").
%%    {ok,{file_info,4,symlink,read_write,
%%                   {{2008,10,20},{10,25,26}},
%%                   {{2008,10,17},{16,22,33}},
%%                   {{2008,10,17},{16,22,33}},
%%                   41471,1,2053,0,570447,20996,9935}}
%%    
%%    2> file:read_link_info(".../symlink/").
%%    {ok,{file_info,8192,directory,read_write,
%%                   {{2008,10,20},{10,36,2}},
%%                   {{2008,10,20},{10,44,35}},
%%                   {{2008,10,20},{10,44,35}},
%%                   17407,29,2053,0,521224,0,0}}
ensure_trailing_slash_is_preserved(File0, File1) ->
    case {lists:suffix("/", File0), lists:suffix("/", File1)} of
	{true, false} -> File1 ++ "/";
	_Other        -> File1
    end.
	    
    

%%% fix file just a little: a/b/.. -> a and a/. -> a
canonicalize_filename(File0) ->
    File = filename:join(canonicalize_filename_2(filename:split(File0), [])),
    ensure_trailing_slash_is_preserved(File0, File).

canonicalize_filename_2([".." | Rest], ["/"] = Acc) ->
    canonicalize_filename_2(Rest, Acc);
canonicalize_filename_2([".." | Rest], [_Dir | Paths]) ->
    canonicalize_filename_2(Rest, Paths);
canonicalize_filename_2(["." | Rest], Acc) ->
    canonicalize_filename_2(Rest, Acc);
canonicalize_filename_2([A | Rest], Acc) ->
    canonicalize_filename_2(Rest, [A | Acc]);
canonicalize_filename_2([], Acc) ->
    lists:reverse(Acc).

%% Return a filename which is relative to root, base or any parent base of current base
chroot_filename(FileName, Base0, #state{root = Root, follow_symlinks_outside_root = Follow}) ->
    case is_within_root(Root, FileName) of
        true ->
            {ok, visible_path(?ROOT_BASE(Root), FileName)};
        false when Follow ->
            case get_containing_base(FileName, Base0) of
                none ->
                    {error, eacces};
                Base ->
                    {ok, visible_path(Base, FileName)}
            end;
        false ->
            {ok, "/"}
    end.

chroot_filename_2([PathComp | FilenameRest], [PathComp | RootRest]) ->
    chroot_filename_2(FilenameRest, RootRest);
chroot_filename_2(FilenameComps, []) when length(FilenameComps) > 0 ->
    %% Ensure there's a leading / (filename:join above will take care
    %% of any duplicates)
    ["/" | FilenameComps];
chroot_filename_2(_FilenameComps, _RootComps) ->
    %% The filename is either outside the root or at the root.  In
    %% both cases we want to force the filename to the root.
    ["/"].

%% Return client visible path within BaseDir
visible_path({BaseDir, Visible, _UpBase}, Path) ->
    %% Examples:
    %% BaseDir: "/srv/root", Visible: "/", Path: "/srv/root/dir/file", Result: "/dir/file"
    %% BaseDir: "/srv/root", Visible: "/", Path: "/srv/root", Result: "/"
    %% BaseDir: "/data/outside", Visible: "/out", Path: "/data/outside", Result: "/out"
    %% BaseDir: "/data/other", Visible: "/out/nested", Path: "/data/other/file", Result: "/out/nested/file"
    ["/" | ChrootedToBase] = chroot_filename_2(filename:split(Path), filename:split(BaseDir)),
    filename:join([Visible | ChrootedToBase]).

%% Get base that contains the target
%% walking up the chain of bases
get_containing_base(Target, {BaseDir, _Visible, Up} = Base) ->
    case is_within_root(BaseDir, Target) of
        true ->
            Base;
        false ->
            case Up of
                undefined ->
                    none;
                {_LinkDir, UpBase} ->
                    get_containing_base(Target, UpBase)
            end
    end.

read_file(ReqId, IoDevice, Offset, Len,	
	  State0 = #state{file_handler = FileMod, file_state = FS0}) ->
    {Res1, FS1} = FileMod:position(IoDevice, {bof, Offset}, FS0),
    case Res1 of
	{ok, _NewPos} ->
	    {Res2, FS2} = FileMod:read(IoDevice, Len, FS1),
	    State1 = State0#state{file_state = FS2},
	    case Res2 of
		{ok, Data} ->
		    ssh_xfer:xf_send_data(State1#state.xf, ReqId, Data),
		    State1;
		{error, Error} ->
		    send_status({error, Error}, ReqId, State1);
		eof ->
		    send_status(eof, ReqId, State1)
	    end;
	{error, Error} ->
    	    State1 = State0#state{file_state = FS1},
	    send_status({error, Error}, ReqId, State1)
    end.

write_file(ReqId, IoDevice, Offset, Data, 
	   State0 = #state{file_handler = FileMod, file_state = FS0}) ->
    {Res, FS1} = FileMod:position(IoDevice, {bof, Offset}, FS0),
    case Res of
	{ok, _NewPos} ->
	    {Status, FS2} = FileMod:write(IoDevice, Data, FS1),
	    State1 = State0#state{file_state = FS2},
	    send_status(Status, ReqId, State1);
	{error, Error} ->
	    State1 = State0#state{file_state = FS1},
	    send_status({error, Error}, ReqId, State1)
    end.

get_status(ok) ->
    ?SSH_FX_OK;
get_status(eof) ->
    ?SSH_FX_EOF;
get_status({error,Error}) ->
    ssh_xfer:encode_erlang_status(Error).

send_status(Status, ReqId, State) ->
    ssh_xfer:xf_send_status(State#state.xf, ReqId, get_status(Status)),
    State.

set_stat(<<>>, _Path, State) ->
    {ok, State};
set_stat(Attr, Path, 
	 State0 = #state{file_handler=FileMod, file_state=FS0}) ->
    {DecodedAttr, _Rest} = 
	ssh_xfer:decode_ATTR((State0#state.xf)#ssh_xfer.vsn, Attr),
    Info = ssh_sftp:attr_to_info(DecodedAttr),
    {Res1, FS1} = FileMod:read_link_info(Path, FS0),
    case Res1 of
	{ok, OldInfo} ->
	    NewInfo = set_file_info(Info, OldInfo),
	    {Res2, FS2} = FileMod:write_file_info(Path, NewInfo, FS1),
	    State1 = State0#state{file_state = FS2},
	    {Res2, State1};
	{error, Error} ->
	    State1 = State0#state{file_state = FS1},
	    {{error, Error}, State1}
    end.


set_file_info_sel(undefined, F) ->
    F;
set_file_info_sel(F, _) ->
    F.

set_file_info(#file_info{atime = Dst_atime, mtime = Dst_mtime, 
			 ctime = Dst_ctime,
			 mode = Dst_mode, uid = Dst_uid, gid = Dst_gid},
	      #file_info{atime = Src_atime, mtime = Src_mtime, 
			 ctime = Src_ctime,
			 mode = Src_mode, uid = Src_uid, gid = Src_gid}) ->  
    #file_info{atime = set_file_info_sel(Dst_atime, Src_atime),
	       mtime = set_file_info_sel(Dst_mtime, Src_mtime),
	       ctime = set_file_info_sel(Dst_ctime, Src_ctime),
	       mode = set_file_info_sel(Dst_mode, Src_mode),
	       uid = set_file_info_sel(Dst_uid, Src_uid),
	       gid = set_file_info_sel(Dst_gid, Src_gid)}.

rename(Path, Path2, ReqId, State0) ->
    #state{file_handler = FileMod, file_state = FS0} = State0,
    {Status, FS1} = FileMod:rename(Path, Path2, FS0),
    State1 = State0#state{file_state = FS1},
    send_status(Status, ReqId, State1).


maybe_increase_recv_window(ConnectionManager, ChannelId, Options) ->
    WantedRecvWindowSize = 
	proplists:get_value(recv_window_size, Options, 1000000),
    NumPkts = WantedRecvWindowSize div ?DEFAULT_PACKET_SIZE,
    Increment = NumPkts*?DEFAULT_PACKET_SIZE - ?DEFAULT_WINDOW_SIZE,

    if
	Increment > 0 ->
	    ssh_connection:adjust_window(ConnectionManager, ChannelId, 
					 Increment);
	Increment =< 0 ->
	    do_nothing
    end.

%% Resolve client path to filesystem path if it's within configured root.
%% Otherwise return enoent. If root is not configured, behave like relate_file_name/2
%% AllowLastMissing controls whether last element of path can be non-existant
%% ResolveLast parameter controls whether last element of path is resolved or not.
%% This is needed because some operations act on symlink itself instead of what it points to.
resolve_in_root(ClientPath, _AllowLastMissing, _ResolveLast, #state{root = ""} = State) ->
    AbsPath = relate_file_name(ClientPath, State),
    {{ok, AbsPath, AbsPath, ?ROOT_BASE("")}, State};
resolve_in_root(ClientPath, AllowLastMissing, ResolveLast,
                #state{root = Root0, root_resolved = false} = State0) ->
    %% Root couldn't be resolved at init, try to resolve it again if it's set
    case get_abs_path(resolve_symlinks(Root0, false, false, State0)) of
        {{ok, Root}, State1} ->
            State = State1#state{root = Root, root_resolved = true},
            resolve_in_root(ClientPath, AllowLastMissing, ResolveLast, State);
        {{error, _}, State} ->
            %% If root cannot be resolved, return enoent for all paths to avoid path
            %% existance oracle outside root
            {{error, enoent}, State}
    end;
resolve_in_root(ClientPath, AllowLastMissing, ResolveLast, State0) ->
    RelPath = relate_file_name(ClientPath, State0, false),
    {Res, State} =
        case ResolveLast of
            true ->
                resolve_symlinks(RelPath, AllowLastMissing, true, State0);
            false ->
                resolve_parent(RelPath, true, State0)
        end,
    case Res of
        {ok, AbsPath, {BaseDir, _, _} = Base} ->
            case is_within_root(BaseDir, AbsPath) of
                true ->
                    {{ok, AbsPath, visible_path(Base, AbsPath), Base}, State};
                false ->
                    {{error, enoent}, State}
            end;
        {error, _} = Error ->
            {Error, State}
    end.

%% Resolve all symlinks except last component.
resolve_parent(Path, Clamp, State0) ->
    %% Split is used because filename:basename("/a/b/c/") returns "c"
    %% but filename:dirname("/a/b/c/") returns "/a/b/c" (only trailing slash removed)
    case lists:reverse(filename:split(Path)) of
        [Base | Rest] when Base =/= ".", Base =/= "..", Rest =/= [] ->
            case resolve_symlinks(filename:join(lists:reverse(Rest)), false, Clamp, State0) of
                {{ok, Dir, DirBase}, State} ->
                    {{ok, filename:join(Dir, Base), DirBase}, State};
                Error ->
                    Error
            end;
        _ ->
            resolve_symlinks(Path, false, Clamp, State0)
    end.

resolve_rename_paths(BPath1, BPath2, State0) ->
    case get_abs_path(resolve_in_root(BPath1, false, false, State0)) of
        {{ok, Path1}, State1} ->
            case get_abs_path(resolve_in_root(BPath2, true, false, State1)) of
                {{ok, Path2}, State} ->
                    {ok, Path1, Path2, State};
                {Error, State} ->
                    {Error, State}
            end;
        {Error, State} ->
            {Error, State}
    end.

%% Extract paths from results
get_abs_path({{ok, AbsPath, _Base}, State}) ->
    {{ok, AbsPath}, State};
get_abs_path({{ok, AbsPath, _VisPath, _Base}, State}) ->
    {{ok, AbsPath}, State};
get_abs_path(Other) ->
    Other.

get_vis_path({{ok, _AbsPath, VisPath, _Base}, State}) ->
    {{ok, VisPath}, State};
get_vis_path(Other) ->
    Other.

%% is directory
is_dir(Target, #state{file_handler = FileMod, file_state = FS0} = State) ->
    {IsDir, FS} = FileMod:is_dir(Target, FS0),
    {IsDir, State#state{file_state = FS}}.

%% Drop last path component
drop_last_path_component(Path) ->
    case filename:split(Path) of
        [_FsRoot] when Path =/= [] ->
            case filename:pathtype(Path) of
                relative ->
                    %% Only one component in relative path, parent of "a" is ""
                    "";
                _ ->
                    %% ".." of the file system root is the root itself (POSIX)
                    Path
            end;
        [] ->
            "";
        PathComps ->
            filename:join(lists:droplast(PathComps))
    end.

%%%################################################################
%%%#
%%%# Tracing
%%%#

-doc false.
ssh_dbg_trace_points() -> [terminate].

-doc false.
ssh_dbg_flags(terminate) -> [c].

-doc false.
ssh_dbg_on(terminate) -> dbg:tp(?MODULE,  terminate, 2, x).

-doc false.
ssh_dbg_off(terminate) -> dbg:ctpg(?MODULE, terminate, 2).

-doc false.
ssh_dbg_format(terminate, {call, {?MODULE,terminate, [Reason, State]}}) ->
    ["SftpD Terminating:\n",
     io_lib:format("Reason: ~p,~nState:~n~s", [Reason, wr_record(State)])
    ];
ssh_dbg_format(terminate, {return_from, {?MODULE,terminate,2}, _Ret}) ->
    skip.

?wr_record(state).
