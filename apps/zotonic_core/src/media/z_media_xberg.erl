%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Bounded plain-text extraction with the optional Xberg executable.
%% @end

%% Copyright 2026 Marc Worrell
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

-module(z_media_xberg).
-export([local/0, runtime_paths/0, extract/2, text/1]).

-moduledoc("Xberg capability advertisement and sandbox invocation. OCR, configuration\ndiscovery, layout models, images and result caching are disabled. The sandbox\nretains at most 128 KiB of stdout; text/1 collapses whitespace before limiting\ntext to 30 KiB, without a partial trailing UTF-8 character.\nThe binary and any adjacent shared libraries must be installed by an administrator.").

-spec local() -> map().
local() ->
    case os:find_executable("xberg") of
        false -> #{available => false};
        Path ->
            Command = unicode:characters_to_binary([z_filelib:os_filename(Path), " --version"]),
            case z_exec:run(Command, #{timeout => 5000, max_size => 1024}) of
                {ok, <<"xberg ", Version/binary>>} ->
                    #{available => true, text_version => 1, version => z_string:trim(Version)};
                _ -> #{available => false}
            end
    end.

-spec runtime_paths() -> [file:filename_all()].
runtime_paths() ->
    case os:find_executable("xberg") of
        false -> [];
        Path ->
            Dir = filename:dirname(resolve_executable(Path, 16)),
            filelib:wildcard(filename:join(Dir, "*.dylib"))
                ++ filelib:wildcard(filename:join(Dir, "*.so*"))
    end.

resolve_executable(Path, 0) -> Path;
resolve_executable(Path, Left) ->
    case file:read_link(Path) of
        {ok, Target} -> resolve_executable(filename:absname(Target, filename:dirname(Path)), Left - 1);
        {error, _} -> Path
    end.

-spec extract(File, Context) -> {ok, binary()} | {error, term()} when
    File :: file:filename_all(), Context :: z:context().
extract(File, Context) ->
    %% Layout is off by default. Do not pass --layout: lean builds omit that
    %% option altogether. Disabling config discovery preserves the default.
    Command = ["xberg extract --no-config-discovery --ocr false --no-cache true",
        " --extract-images false --quality false --max-threads 2",
        " --content-format plain --format text ", z_filelib:os_filename(filename:absname(File))],
    case z_exec:run(xberg, Command, #{read => [filename:absname(File)]}, Context) of
        {ok, Output} -> {ok, text(Output)};
        {error, _} = Error -> Error
    end.

%% Collapse ASCII/Unicode whitespace to spaces before counting UTF-8 bytes.
%% Do not retain invalid or partial text. The accumulator is bounded by the
%% normalized output size, even when the input contains long whitespace runs.
-spec text(Output) -> binary() when Output :: binary().
text(Output) ->
    text_prefix(Output, 30 * 1024, false, []).

text_prefix(<<C/utf8, Rest/binary>>, Left, WasSpace, Acc) ->
    IsSpace = is_whitespace(C),
    case IsSpace andalso WasSpace of
        true -> text_prefix(Rest, Left, true, Acc);
        false ->
            Char = case IsSpace of true -> <<" ">>; false -> <<C/utf8>> end,
            case byte_size(Char) =< Left of
                true -> text_prefix(Rest, Left - byte_size(Char), IsSpace, [Char | Acc]);
                false -> iolist_to_binary(lists:reverse(Acc))
            end
    end;
text_prefix(_, _, _, Acc) -> iolist_to_binary(lists:reverse(Acc)).

%% Unicode White_Space plus NUL, which extracted text already maps to a space.
%% Preserve zero-width joiners: they are meaningful within words and emoji.
is_whitespace(C) when C =:= 0; C >= 9, C =< 13; C =:= 32;
                      C =:= 16#85; C =:= 16#A0; C =:= 16#1680;
                      C >= 16#2000, C =< 16#200A;
                      C =:= 16#2028; C =:= 16#2029; C =:= 16#202F;
                      C =:= 16#205F; C =:= 16#3000 -> true;
is_whitespace(_) -> false.
