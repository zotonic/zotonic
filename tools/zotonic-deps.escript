#!/usr/bin/env escript
%%! +S 2:2
%% Run from the umbrella root before Rebar3 discovers project applications.
%% Read only static deps. Never execute configuration scripts in downloaded repos.
%% Existing apps always win. Missing apps are cloned once, without pulls or locks.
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
            {Known#{Name => {Spec, File}}, [Name | Pending]}
    end.

revision({ref, [$- | _] = Ref}) -> fail("Invalid Git ref ~p", [Ref]);
revision({ref, Ref}) -> {ref, Ref};
revision({branch, Branch}) -> {branch, Branch};
revision({tag, Tag}) -> {tag, Tag};
revision(default) -> default;
revision("") -> default;
revision(Ref) when is_list(Ref) -> revision({ref, Ref});
revision(Ref) -> fail("Unsupported Git revision ~p", [Ref]).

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
        {branch, Branch} -> ["--branch", Branch];
        _ -> ["--no-checkout"]
    end,
    git(["clone", "--quiet"] ++ Options ++ ["--", Url, Dir]),
    case Rev of
        default -> ok;
        {branch, Name} ->
            %% Git clone --branch also accepts tags.
            git(["-C", Dir, "show-ref", "--verify", "--quiet", "refs/heads/" ++ Name]);
        {tag, Tag} -> checkout(Dir, "refs/tags/" ++ Tag);
        {ref, Ref} ->
            %% A named ref may only exist as a remote tracking branch.
            Remote = "refs/remotes/origin/" ++ Ref,
            case git_status(["-C", Dir, "show-ref", "--verify", "--quiet", Remote]) of
                0 -> checkout(Dir, Remote);
                _ -> checkout(Dir, Ref)
            end
    end.

checkout(Dir, Ref) ->
    git(["-C", Dir, "checkout", "--quiet", "--detach", Ref, "--"]).

git(Args) ->
    case git_status(Args) of
        0 -> ok;
        Code -> fail("git exited with status ~p", [Code])
    end.

git_status(Args) ->
    case os:find_executable("git") of
        false -> fail("Git executable not found", []);
        Git ->
            Port = open_port({spawn_executable, Git}, [{args, Args}, exit_status, nouse_stdio]),
            receive
                {Port, {exit_status, Code}} -> Code
            end
    end.

fail(Format, Args) ->
    throw({error, io_lib:format(Format, Args)}).
