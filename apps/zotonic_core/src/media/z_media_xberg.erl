%% Copyright 2026 Marc Worrell. SPDX-License-Identifier: Apache-2.0
%% @doc Bounded plain-text extraction with the optional Xberg executable.
-module(z_media_xberg).
-export([local/0, runtime_paths/0, extract/2, text/1]).

-moduledoc("Xberg capability advertisement and sandbox invocation. OCR, configuration\ndiscovery, layout models, images and result caching are disabled. The sandbox\nretains at most 30 KiB of stdout; text/1 removes a partial trailing UTF-8 character.\nThe binary and any adjacent shared libraries must be installed by an administrator.").

-spec local() -> map().
local() ->
    case os:find_executable("xberg") of
        false -> #{available => false};
        Path ->
            case z_exec:run([z_filelib:os_filename(Path), " --version"],
                           #{timeout => 5000, max_size => 1024}) of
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

%% Limit by UTF-8 bytes, not characters; do not retain invalid or partial text.
-spec text(Output) -> binary() when Output :: binary().
text(Output) ->
    text_prefix(Output, 30 * 1024, []).

text_prefix(<<C/utf8, Rest/binary>>, Left, Acc) ->
    Char = case C of 0 -> <<" ">>; _ -> <<C/utf8>> end,
    case byte_size(Char) =< Left of
        true -> text_prefix(Rest, Left - byte_size(Char), [Char | Acc]);
        false -> iolist_to_binary(lists:reverse(Acc))
    end;
text_prefix(_, _, Acc) -> iolist_to_binary(lists:reverse(Acc)).
