%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 2026. All Rights Reserved.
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

%%% Description: File handler for ssh_sftpd that delegates to
%%% ssh_sftpd_file, except that read_link/2 returns the error given as
%%% handler state (e.g. enotsup) instead of einval for a path that is
%%% not a symlink.

-module(ssh_sftpd_file_no_read_link).

-behaviour(ssh_sftpd_file_api).

-export([close/2, delete/2, del_dir/2, get_cwd/1, is_dir/2, list_dir/2,
         make_dir/2, make_symlink/3, open/3, position/3, read/3,
         read_file_info/2, read_link/2, read_link_info/2, rename/3,
         write/3, write_file_info/3]).

read_link(Path, Reason) ->
    case file:read_link(Path) of
        {error, einval} -> {{error, Reason}, Reason};
        Other -> {Other, Reason}
    end.

close(IoDevice, S) -> ssh_sftpd_file:close(IoDevice, S).
delete(Path, S) -> ssh_sftpd_file:delete(Path, S).
del_dir(Path, S) -> ssh_sftpd_file:del_dir(Path, S).
get_cwd(S) -> ssh_sftpd_file:get_cwd(S).
is_dir(Path, S) -> ssh_sftpd_file:is_dir(Path, S).
list_dir(Path, S) -> ssh_sftpd_file:list_dir(Path, S).
make_dir(Dir, S) -> ssh_sftpd_file:make_dir(Dir, S).
make_symlink(Path2, Path, S) -> ssh_sftpd_file:make_symlink(Path2, Path, S).
open(Path, Flags, S) -> ssh_sftpd_file:open(Path, Flags, S).
position(IoDevice, Offs, S) -> ssh_sftpd_file:position(IoDevice, Offs, S).
read(IoDevice, Len, S) -> ssh_sftpd_file:read(IoDevice, Len, S).
read_file_info(Path, S) -> ssh_sftpd_file:read_file_info(Path, S).
read_link_info(Path, S) -> ssh_sftpd_file:read_link_info(Path, S).
rename(Path, Path2, S) -> ssh_sftpd_file:rename(Path, Path2, S).
write(IoDevice, Data, S) -> ssh_sftpd_file:write(IoDevice, Data, S).
write_file_info(Path, Info, S) -> ssh_sftpd_file:write_file_info(Path, Info, S).
