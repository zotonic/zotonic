#!/usr/bin/env escript
%%! +S 2:2
%% Run from the umbrella root before Rebar3 discovers project applications.
%% Read only static deps. Never execute configuration scripts in downloaded repos.
%% Existing apps always win. Missing apps are cloned once, without pulls or locks.
%% Set ZOTONIC_ALLOW_FILE_DEPS=1 only for trusted local file:// fixtures.
%% ZOTONIC_SKIP_GIT_DEPS=1 bypasses automatic invocation from rebar.config.script.
-mode(compile).

main(Args) ->
    try
        case {os:getenv("ZOTONIC_APPS"), Args} of
            {"none", _} -> ok;
            {Extra, []} ->
                Dirs = ["apps_user/*", "apps_user/*/apps/*"],
                case lists:member(Extra, [false, "", "apps_user"]) of
                    true -> ensure_apps(Dirs);
                    false -> ensure_apps([filename:join(Extra, "*") | Dirs])
                end;
            {_, Dirs} -> ensure_apps(lists:delete("apps/*", Dirs))
        end
    catch
        throw:{error, Message} ->
            io:format(standard_error, "zotonic-deps: ~ts~n", [Message]),
            halt(1)
    end.

ensure_apps(Dirs) ->
    Apps = applications(lists:usort(lists:flatmap(fun filelib:wildcard/1, Dirs))),
    Core = applications(filelib:wildcard("apps/*")),
    Local = maps:from_list([{Name, local} || {Name, _} <- Apps ++ Core]),
    case requests(Apps, Local) of
        {_, []} -> ok;
        {Known, Pending} ->
            configure_git(),
            %% Keep incomplete repositories outside both project discovery patterns.
            Stage = filename:join("apps_user", ".zotonic-deps-" ++
                integer_to_list(rand:uniform(1 bsl 64), 16)),
            ok = filelib:ensure_dir(Stage),
            ok = file:make_dir(Stage),
            try
                Clones = resolve(Pending, Known, Stage, []),
                lists:foreach(fun install/1, Clones)
            after
                file:del_dir_r(Stage)
            end
    end.

applications(Dirs) ->
    [ {Name, Dir}
      || Dir <- Dirs,
         File <- filelib:wildcard("src/*.app.src", Dir),
         {application, Name, _} <- consult(filename:join(Dir, File)) ].

consult(File) ->
    case file:consult(File) of
        {ok, Terms} -> Terms;
        {error, enoent} -> [];
        {error, Reason} -> fail("~ts: ~ts", [File, file:format_error(Reason)])
    end.

%% Existing applications are explicit local overrides, including symlinks.
%% Track requests across the entire traversal so diamonds and cycles terminate.
requests(Apps, Known) ->
    lists:foldl(fun({_, Dir}, Acc) ->
        File = filename:join(Dir, "rebar.config"),
        Deps = proplists:get_value(deps, consult(File), []),
        lists:foldl(fun(Dep, State) -> request(Dep, File, State) end, Acc, Deps)
    end, {Known, []}, Apps).

request({Name, _Version, Source}, File, State) when is_tuple(Source) ->
    request({Name, Source}, File, State);
request({Name, {git, Url}}, File, State) ->
    request({Name, {git, Url, default}}, File, State);
request({Name, {git_subdir, Url, Ref, Subdir}}, File, State) when is_atom(Name) ->
    register_request(Name, {Url, revision(Ref), Subdir}, File, State);
request({Name, {git, Url, Ref}}, File, State) when is_atom(Name) ->
    register_request(Name, {Url, revision(Ref), undefined}, File, State);
request(_, _, State) ->
    State.

register_request(Name, {Url, Ref, Subdir} = Spec, File, {Known, Pending} = State) ->
    case Known of
        #{Name := local} -> State;
        #{Name := {Spec, _}} -> State;
        #{Name := {{OtherUrl, OtherRev, OtherDir}, Other}} ->
            %% URLs can contain credentials. Identify the conflicting files instead.
            Reason = if
                Url =/= OtherUrl -> "different repositories";
                Subdir =/= OtherDir -> "different subdirectories";
                true -> io_lib:format("~p vs ~p", [OtherRev, Ref])
            end,
            fail("Conflicting Git dependencies for ~p in ~ts and ~ts (~ts)",
                [Name, Other, File, Reason]);
        #{} ->
            validate_url(Url),
            {Known#{Name => {Spec, File}}, [Name | Pending]}
    end.

revision(default) -> default;
revision("") -> default;
revision(Ref) when is_list(Ref) -> revision({ref, Ref});
revision({Kind, Name}) when Kind =:= ref; Kind =:= tag; Kind =:= branch ->
    case valid_string(Name) andalso hd(Name) =/= $- of
        true -> {Kind, Name};
        false -> fail("Invalid Git revision", [])
    end;
revision(_) -> fail("Invalid Git revision", []).

valid_string([_ | _] = S) ->
    io_lib:printable_unicode_list(S) andalso
        lists:all(fun(C) -> C > 32 andalso C =/= 127 end, S);
valid_string(_) -> false.

%% Restrict both the spelling of the URL and Git's effective transport after
%% any url.*.insteadOf rewrites. Never include a rejected URL in diagnostics.
validate_url(Url) ->
    Host = "(?:[A-Za-z0-9][A-Za-z0-9._-]*|\\[[0-9a-fA-F:]+\\])",
    User = "[A-Za-z0-9_][A-Za-z0-9_.-]*@",
    Remote = "(?:(?:https://|ssh://(?:" ++ User ++ ")?)" ++ Host ++
        "(?::[0-9]+)?/|" ++ User ++ Host ++ ":)",
    case valid_string(Url) andalso
         (matches(Url, Remote ++ "[A-Za-z0-9_./~+%-]+") orelse
          (allow_file() andalso matches(Url, "file:///[^?#]+"))) of
        true -> ok;
        false -> fail("Invalid or disallowed Git URL", [])
    end.

matches(Text, Pattern) ->
    re:run(Text, "\\A(?:" ++ Pattern ++ ")\\z", [unicode, {capture, none}]) =:= match.

allow_file() ->
    os:getenv("ZOTONIC_ALLOW_FILE_DEPS") =:= "1".

%% GIT_ALLOW_PROTOCOL overrides protocol.*.allow. Retain stricter local
%% policies as well as constraints inherited from the parent process.
configure_git() ->
    Allowed = case allow_file() of
        true -> ["https", "ssh", "file"];
        false -> ["https", "ssh"]
    end,
    Inherited = case os:getenv("GIT_ALLOW_PROTOCOL") of
        false -> Allowed;
        List -> string:split(List, ":", all)
    end,
    Policy = protocol_policy(),
    Default = maps:get("protocol.allow", Policy, "always"),
    Protocols = [P || P <- Allowed, lists:member(P, Inherited),
        maps:get("protocol." ++ P ++ ".allow", Policy, Default) =:= "always"],
    case Protocols of
        [] -> fail("No allowed Git transports", []);
        _ ->
            true = os:putenv("GIT_ALLOW_PROTOCOL", string:join(Protocols, ":")),
            true = os:putenv("GIT_PROTOCOL_FROM_USER", "0")
    end.

protocol_policy() ->
    Pattern = "^protocol([.](file|ssh|https))?[.]allow$",
    case git_result(["config", "--get-regexp", Pattern]) of
        {0, Output} ->
            maps:from_list([{Key, string:lowercase(Value)}
                || Line <- string:split(Output, "\n", all),
                   [Key, Value] <- [string:split(Line, " ")]]);
        {1, _} -> #{};
        _ -> fail("Cannot read Git protocol policy", [])
    end.

%% Scan each new checkout once. The graph is complete when no requests remain.
resolve([], _, _, Clones) ->
    Clones;
resolve([Name | Rest], Known, Stage, Clones) ->
    {{_, Rev, _} = Spec, File} = maps:get(Name, Known),
    Base = atom_to_list(Name),
    case re:run(Base, "^[a-zA-Z0-9_][a-zA-Z0-9_.-]*$", [{capture, none}]) of
        match -> ok;
        nomatch -> fail("Invalid application name ~p in ~ts", [Name, File])
    end,
    Dest = filename:join("apps_user", Base),
    check_destination(Dest),
    Dir = filename:join(Stage, Base),
    io:format("Cloning ~p (~p) required by ~ts~n", [Name, Rev, File]),
    Apps = clone_apps(Dir, Base, Spec),
    case lists:keymember(Name, 1, Apps) of
        false -> fail("Repository requested by ~ts does not provide ~p", [File, Name]);
        true -> ok
    end,
    %% A single checkout can supply several sibling apps.
    Known1 = lists:foldl(fun({App, _}, Acc) ->
        case Acc of
            #{App := {Spec, _}} -> Acc;
            #{App := _} -> fail("Repository for ~p duplicates application ~p", [Name, App]);
            #{} -> Acc#{App => {Spec, File}}
        end
    end, Known, Apps),
    {Known2, More} = requests(Apps, Known1),
    Remaining = [N || N <- Rest, not lists:keymember(N, 1, Apps)],
    resolve(More ++ Remaining, Known2, Stage, [{Dir, Dest} | Clones]).

clone_apps(Dir, _, {Url, Rev, undefined}) ->
    clone(Dir, Url, Rev),
    SubDirs = [filename:join(Dir, D) || D <- filelib:wildcard("apps/*", Dir)],
    applications([Dir | SubDirs]);
clone_apps(Dir, Base, {Url, Rev, Subdir}) ->
    %% Expose only the declared application via apps_user/*/apps/*. Keep the
    %% repository intact and the link relative so the staged tree can be moved.
    Repo = filename:join(Dir, "repo"),
    Link = filename:join([Dir, "apps", Base]),
    ok = filelib:ensure_dir(Link),
    clone(Repo, Url, Rev),
    case filelib:safe_relative_path(Subdir, Repo) of
        unsafe -> fail("Unsafe Git subdirectory ~p for ~ts", [Subdir, Base]);
        Path ->
            Target = filename:join(["..", "repo", Path]),
            case file:make_symlink(Target, Link) of
                ok -> applications([Link]);
                {error, Reason} -> fail("Cannot link ~ts: ~ts", [Link, file:format_error(Reason)])
            end
    end.

check_destination(Dest) ->
    case file:read_link_info(Dest) of
        {error, enoent} -> ok;
        _ -> fail("Refusing to overwrite ~ts", [Dest])
    end.

install({Dir, Dest}) ->
    check_destination(Dest),
    case file:rename(Dir, Dest) of
        ok -> ok;
        {error, Reason} -> fail("Cannot install ~ts: ~ts", [Dest, file:format_error(Reason)])
    end.

clone(Dir, Url, Rev) ->
    Options = case Rev of
        default -> [];
        {branch, Branch} ->
            validate_name(Branch),
            ["--branch", Branch];
        {_, Name} ->
            validate_name(Name),
            []
    end,
    git(["clone", "--quiet", "--no-checkout", "--origin", "origin"] ++ Options ++ ["--", Url, Dir]),
    Commit = resolve_commit(Dir, Rev),
    %% Keep tracking branches attached. Only immutable IDs reach checkout
    %% as revisions, even for declarations naming branches or annotated tags.
    Checkout = case Rev of
        default -> [Commit, "--", "."];
        {branch, _} -> [Commit, "--", "."];
        _ -> ["--detach", Commit, "--"]
    end,
    git(["-C", Dir, "checkout", "--quiet"] ++ Checkout),
    case git(["-C", Dir, "rev-parse", "--verify", "HEAD"]) of
        Commit -> ok;
        _ -> fail("Git checkout did not match the requested commit", [])
    end.

validate_name(Name) ->
    case git_result(["check-ref-format", "refs/heads/" ++ Name]) of
        {0, _} -> ok;
        _ -> fail("Invalid Git revision", [])
    end.

resolve_commit(Dir, default) -> commit(Dir, "HEAD");
resolve_commit(Dir, {branch, Name}) -> named_commit(Dir, "refs/heads/" ++ Name);
resolve_commit(Dir, {tag, Name}) -> named_commit(Dir, "refs/tags/" ++ Name);
resolve_commit(Dir, {ref, "refs/heads/" ++ Name}) ->
    named_commit(Dir, "refs/remotes/origin/" ++ Name);
resolve_commit(Dir, {ref, "refs/tags/" ++ Name}) ->
    named_commit(Dir, "refs/tags/" ++ Name);
resolve_commit(Dir, {ref, Ref}) ->
    case matches(Ref, "[0-9a-fA-F]{40}|[0-9a-fA-F]{64}") of
        true ->
            %% Never let a branch of the same name shadow a pinned commit.
            Pin = string:lowercase(Ref),
            case commit(Dir, Pin) of
                Pin -> Pin;
                _ -> fail("Git commit does not match the requested ID", [])
            end;
        false ->
            Branch = exact_ref(Dir, "refs/remotes/origin/" ++ Ref),
            Tag = exact_ref(Dir, "refs/tags/" ++ Ref),
            case {Branch, Tag} of
                {undefined, undefined} -> fail("Unknown Git ref ~ts", [Ref]);
                {undefined, Id} -> commit(Dir, Id);
                {Id, undefined} -> commit(Dir, Id);
                _ -> fail("Ambiguous Git ref ~ts, specify branch or tag", [Ref])
            end
    end.

named_commit(Dir, Ref) ->
    case exact_ref(Dir, Ref) of
        undefined -> fail("Unknown Git ref ~ts", [Ref]);
        Id -> commit(Dir, Id)
    end.

exact_ref(Dir, Ref) ->
    Args = ["-C", Dir, "show-ref", "--verify"],
    case git_result(Args ++ ["--quiet", "--", Ref]) of
        {0, _} -> git(Args ++ ["--hash", "--", Ref]);
        {1, _} -> undefined;
        _ -> fail("Cannot verify Git ref ~ts", [Ref])
    end.

commit(Dir, Id) ->
    git(["-C", Dir, "rev-parse", "--verify", "--end-of-options", Id ++ "^{commit}"]).

git(Args) ->
    case git_result(Args) of
        {0, Output} -> Output;
        {Code, _} -> fail("git exited with status ~p", [Code])
    end.

git_result(Args) ->
    case os:find_executable("git") of
        false -> fail("Git executable not found", []);
        Git ->
            Port = open_port({spawn_executable, Git}, [
                {args, Args}, exit_status, binary
            ]),
            git_output(Port, [])
    end.

git_output(Port, Acc) ->
    receive
        {Port, {data, Data}} -> git_output(Port, [Data | Acc]);
        {Port, {exit_status, Code}} ->
            {Code, string:trim(binary_to_list(iolist_to_binary(lists:reverse(Acc))))}
    end.

fail(Format, Args) ->
    throw({error, io_lib:format(Format, Args)}).
