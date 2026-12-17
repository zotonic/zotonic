%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2021-2024 Marc Worrell
%% @doc Process buffering uploaded files till they are complete.
%% @end

%% Copyright 2021-2024 Marc Worrell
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

-module(z_fileuploader).
-behaviour(gen_server).

%% ------------------------------------------------------------------
%% API Function Exports
%% ------------------------------------------------------------------

-export([
    start_link/3,
    start_link/4,
    stop/1,
    stop/2,
    status/1,
    status/2,
    take/2,
    take/3,
    exists/1,
    upload/3,
    upload/4
]).

%% ------------------------------------------------------------------
%% gen_server Function Exports
%% ------------------------------------------------------------------

-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).


-include_lib("zotonic_core/include/zotonic.hrl").


-type block() :: { Start :: non_neg_integer(), End :: non_neg_integer() }.

-record(state, {
    name :: binary(),
    user_id :: m_rsc:resource_id() | undefined,
    owner :: term(),
    start_msec :: non_neg_integer(),

    filename :: binary(),
    size :: non_neg_integer(),

    file :: file:filename_all(),
    fd :: file:io_device(),

    received :: non_neg_integer(),
    blocks :: [ block() ]
}).

% Timeout after an hour of inactivity.
-define(TIMEOUT, 3600000).

%% ------------------------------------------------------------------
%% API Function Definitions
%% ------------------------------------------------------------------

%% @doc Create a new process managing a file upload.
-spec start_link(Filename, Size, Context) -> {ok, Uploader} | {error, Reason} when
    Filename :: file:filename_all(),
    Size :: non_neg_integer(),
    Context :: z:context(),
    Uploader :: pid(),
    Reason :: term().
start_link(Filename, Size, Context) ->
    start_link(z_ids:id(), Filename, Size, Context).

%% @doc Create a new process managing a file upload.
-spec start_link(Name, Filename, Size, Context) -> {ok, Uploader} | {error, Reason} when
    Name :: binary(),
    Filename :: file:filename_all(),
    Size :: non_neg_integer(),
    Context :: z:context(),
    Uploader :: pid(),
    Reason :: term().
start_link(_Name, _Filename, Size, _Context) when Size =< 0 ->
    {error, empty};
start_link(Name, Filename, Size, Context) ->
    case gen_server:start_link(?MODULE, [Name, Filename, Size, Context], []) of
        {ok, Pid} ->
            case gen_server:call(Pid, pre_alloc, ?TIMEOUT) of
                ok ->
                    ?LOG_INFO(#{
                        in => zotonic_mod_fileuploader,
                        text => <<"Fileuploader started">>,
                        result => ok,
                        filename => Filename,
                        size => Size,
                        name => Name
                    }),
                    {ok, Pid};
                {error, Reason} = Error ->
                    ?LOG_ERROR(#{
                        in => zotonic_mod_fileuploader,
                        text => <<"Fileuploader error pre-allocating file">>,
                        result => error,
                        reason => Reason,
                        filename => Filename,
                        size => Size,
                        name => Name
                    }),
                    gen_server:cast(Pid, stop),
                    Error
            end;
        {error, Reason} = Error ->
            ?LOG_ERROR(#{
                in => zotonic_mod_fileuploader,
                text => <<"Fileuploader error starting process">>,
                result => error,
                reason => Reason,
                filename => Filename,
                size => Size,
                name => Name
            }),
            Error
    end.


%% @doc Return the topics and status for the file upload.
-spec status( pid() | binary() ) -> {ok, map()} | {error, enoent}.
status(Pid) when is_pid(Pid) ->
    gen_server:call(Pid, status);
status(Name) when is_binary(Name) ->
    case gproc:lookup_local_name({?MODULE, Name}) of
        undefined -> {error, enoent};
        Pid -> status(Pid)
    end.

%% @doc Check if an uploader exists
-spec exists( binary() | undefined ) -> boolean().
exists(Name) when is_binary(Name) ->
    is_pid(gproc:lookup_local_name({?MODULE, Name}));
exists(undefined) ->
    false.


%% @doc Stop an uploader.
-spec stop( pid() | binary() ) -> ok | {error, enoent}.
stop(Pid) when is_pid(Pid) ->
    gen_server:cast(Pid, stop);
stop(Name) when is_binary(Name) ->
    case gproc:lookup_local_name({?MODULE, Name}) of
        undefined -> {error, enoent};
        Pid -> stop(Pid)
    end.


-spec upload( pid() | binary(), non_neg_integer(), binary() ) -> {ok, map()} | {error, term()}.
upload(Pid, Offset, Data) when is_pid(Pid) ->
    gen_server:call(Pid, {upload, Offset, Data});
upload(Name, Offset, Data) when is_binary(Name) ->
    case gproc:lookup_local_name({?MODULE, Name}) of
        undefined -> {error, enoent};
        Pid -> upload(Pid, Offset, Data)
    end.


%% Context-free variants are for trusted server code only. Browser requests must
%% use these variants: knowing an upload name does not authorize access to it.
-spec status(Name, Context) -> {ok, map()} | {error, enoent} when
    Name :: binary(), Context :: z:context().
status(Name, Context) -> authorized_call(Name, status, Context).

%% The caller owns the destination monitor. Only the worker may close
%% and move the file, serialized with all writes and cancellation.
-spec take(binary(), z:context()) -> {ok, #upload{}} | {error, term()}.
take(Name, Context) ->
    case status(Name, Context) of
        {ok, #{pid := Pid, size := Size}} -> take(Name, {Pid, Size}, Context);
        Error -> Error
    end.

-spec take(binary(), {pid(), non_neg_integer()}, z:context()) -> {ok, #upload{}} | {error, term()}.
take(Name, {Pid, Size}, Context) ->
    {ok, {Monitor, File}} = z_upload:monitored_new(),
    case authorized_call(Name, {take, File, Pid, Size}, Context) of
        {ok, Filename} ->
            {ok, #upload{filename=Filename, tmpfile=File, tmpmonitor=Monitor}};
        Error ->
            z_tempfile:monitored_detach(Monitor),
            Error
    end.

-spec stop(Name, Context) -> ok | {error, enoent | eacces} when
    Name :: binary(), Context :: z:context().
stop(Name, Context) -> authorized_call(Name, stop, Context).

-spec upload(Name, Offset, Data, Context) -> {ok, map()} | {error, term()} when
    Name :: binary(), Offset :: non_neg_integer(), Data :: binary(), Context :: z:context().
upload(Name, Offset, Data, Context) when is_integer(Offset), Offset >= 0, is_binary(Data) ->
    authorized_call(Name, {upload, Offset, Data}, Context);
upload(_, _, _, _) -> {error, badarg}.

authorized_call(Name, Request, Context) when is_binary(Name) ->
    case Request =/= status andalso z_acl:is_read_only(Context) of
        true -> {error, eacces};
        false ->
            case gproc:lookup_local_name({?MODULE, Name}) of
                undefined -> {error, enoent};
                Pid ->
                    try gen_server:call(Pid, {authorized, owner(Context), Request})
                    catch exit:{Reason, _} when Reason =:= noproc; Reason =:= normal -> {error, enoent} end
            end
    end;
authorized_call(_, _, _) -> {error, enoent}.

owner(Context) ->
    Site = z_context:site(Context),
    case {Site, z_acl:user(Context), z_context:session_id(Context)} of
        {undefined, _, _} -> undefined;
        {_, User, _} when is_integer(User) -> {Site, {user, User}};
        {_, undefined, {ok, Session}} -> {Site, {session, Session}};
        _ -> undefined
    end.


%% ------------------------------------------------------------------
%% gen_server Function Definitions
%% ------------------------------------------------------------------

init([Name, Filename, Size, Context]) ->
    gproc:add_local_name({?MODULE, Name}),
    {ok, {_TmpPid, TmpFile}} = z_tempfile:monitored_new(),
    {ok, Fd} = file:open(TmpFile, [ write, binary ]),
    {ok, #state{
        name = Name,
        start_msec = os:system_time(millisecond),
        user_id = z_acl:user(Context),
        owner = owner(Context),
        filename = Filename,
        size = Size,
        file = TmpFile,
        fd = Fd,
        received = 0,
        blocks = []
    }, ?TIMEOUT}.


%% Check ownership in the worker, atomically with the operation.
handle_call({authorized, Owner, Request}, From, #state{owner=Owner} = State)
        when Owner =/= undefined ->
    case Request of
        {take, _, Pid, Size} when Pid =/= self(); Size =/= State#state.size ->
            {reply, {error, stale_upload}, State, ?TIMEOUT};
        {take, _, _, _} when State#state.received =/= State#state.size ->
            {reply, {error, file_incomplete}, State, ?TIMEOUT};
        {take, File, _, _} ->
            Result = case file:close(State#state.fd) of
                ok ->
                    case file:rename(State#state.file, File) of
                        ok -> {ok, State#state.filename};
                        Error -> Error
                    end;
                Error -> Error
            end,
            {stop, normal, Result, State};
        stop ->
            _ = file:close(State#state.fd),
            {stop, normal, ok, State};
        _ -> handle_call(Request, From, State)
    end;
handle_call({authorized, _, _}, _From, State) ->
    {reply, {error, enoent}, State, ?TIMEOUT};
handle_call(pre_alloc, _From, #state{ fd = Fd, size = Size } = State) ->
    case pre_alloc(Fd, Size) of
        ok ->
            {reply, ok, State, ?TIMEOUT};
        {error, _} = Error ->
            file:position(Fd, 0),
            file:truncate(Fd),
            {reply, Error, State, ?TIMEOUT}
    end;
handle_call(status, _From, State) ->
    {reply, {ok, state_status(State)}, State, ?TIMEOUT};
handle_call({upload, _, _}, _From, #state{size=N, received=N} = State) ->
    {reply, {error, complete}, State, ?TIMEOUT};
handle_call({upload, Offset, _Data}, _From, State) when Offset < 0 ->
    {reply, {error, offset}, State, ?TIMEOUT};
handle_call({upload, _Offset, Data}, _From, State) when size(Data) =:= 0 ->
    {reply, {error, size}, State, ?TIMEOUT};
handle_call({upload, Offset, Data}, _From, #state{ size = Size } = State)
    when Offset + size(Data) > Size ->
    {reply, {error, offset}, State, ?TIMEOUT};
handle_call({upload, Offset, Data}, _From, State) ->
    try
        {ok, Offset} = file:position(State#state.fd, Offset),
        ok = file:write(State#state.fd, Data),
        Blocks = [ {Offset, Offset + size(Data) - 1} | State#state.blocks ],
        Blocks1 = combine_blocks(Blocks),
        State1 = State#state{
            blocks = Blocks1,
            received = count_size(Blocks1, 0)
        },
        if
            State1#state.size =:= State1#state.received ->
                ?LOG_INFO(#{
                    in => zotonic_mod_fileuploader,
                    text => <<"Upload complete">>,
                    result => ok,
                    filename => State1#state.filename,
                    size => State1#state.size,
                    speed_kbs => speed_kbs(State1#state.start_msec, State1#state.size)
                });
            true ->
                ok
        end,
        {reply, {ok, state_status(State1)}, State1, ?TIMEOUT}
    catch Type:Error ->
        ?LOG_ERROR(#{
            in => zotonic_mod_fileuploader,
            text => <<"fileuploader: error uploading to file">>,
            bytes => size(Data),
            filename => State#state.filename,
            size => State#state.size,
            result => Type,
            reason => Error
        }),
        {reply, {error, fatal}, State, 0}
    end.

handle_cast(stop, State) ->
    self() ! timeout,
    {noreply, State}.

handle_info(timeout, State) ->
    _ = file:close(State#state.fd),
    {stop, normal, State}.


%% ------------------------------------------------------------------
%% Support functions
%% ------------------------------------------------------------------

speed_kbs(Start, Bytes) ->
    case os:system_time(millisecond) - Start of
        0 -> 0;
        Delta -> erlang:round((Bytes / Delta) / 1024 * 1000)
    end.

-define(PRE_ALLOC_CHUNK, 1024*1024).

%% @doc Fill the temporary file so that the needed space is allocated and we
%% are sure that the file system has enough space for the upload.
pre_alloc(_Fd, 0) ->
    ok;
pre_alloc(Fd, Size) when Size =< ?PRE_ALLOC_CHUNK ->
    Bytes = bytes(Size),
    file:write(Fd, Bytes);
pre_alloc(Fd, Size) ->
    Bytes = bytes(?PRE_ALLOC_CHUNK),
    case file:write(Fd, Bytes) of
        ok -> pre_alloc(Fd, Size - ?PRE_ALLOC_CHUNK);
        {error, _} = Error -> Error
    end.

bytes(Size) ->
    Bits = Size * 8,
    <<0:Bits/unsigned>>.


%% @doc Return the status of this uploader.
state_status(State) ->
    #{
        pid => self(),
        name => State#state.name,
        filename => State#state.filename,
        uploaded_file => State#state.file,
        is_complete => State#state.size =:= State#state.received,
        size => State#state.size,
        received => State#state.received,
        user_id => State#state.user_id,
        missing => lists:reverse( missing(State#state.blocks, 0, State#state.size-1, []) ),
        blocks => State#state.blocks
    }.

%% @doc Count the total number of bytes uploaded till now. Do not count
%% segments that are uploaded multiple times.
count_size([], Count) ->
    Count;
count_size([ {Start, End} | Bs ], Count) ->
    count_size(Bs, Count + End - Start + 1).

%% @doc Merge overlapping and adjoining blocks
combine_blocks(Blocks) ->
    Bs1 = lists:sort(Blocks),
    lists:reverse( combine(Bs1, []) ).

combine([], Acc) ->
    Acc;
combine([B], Acc) ->
    [ B | Acc ];
combine([ {A,B}, {C,D} | Bs ], Acc) when B+1 >= C ->
    combine([ {A, D} | Bs ], Acc);
combine([ B | Bs ], Acc) ->
    combine(Bs, [ B | Acc ]).

%% @doc Check which block are still missing. The blocks must be
%% sorted on ascending offset.
missing([], Offset, LastByte, Acc) when Offset > LastByte ->
    Acc;
missing([], Offset, LastByte, Acc) when Offset =< LastByte ->
    [ {Offset, LastByte} | Acc ];
missing([ {A,B} | Bs ], Offset, LastByte, Acc) when A =< Offset ->
    missing(Bs, B+1, LastByte, Acc);
missing([ {A,B} | Bs ], Offset, LastByte, Acc) when A > Offset ->
    Acc1 = [ {Offset, A-1} | Acc ],
    missing(Bs, B+1, LastByte, Acc1).
