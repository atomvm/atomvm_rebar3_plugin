%% Copyright (c) 2025 Uncle Grumpy <winford@object.stream>
%% All rights reserved.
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
%%
%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%%
-module(atomvm_dialyzer_provider).

-behaviour(provider).

-export([init/1, do/1, format_error/1]).

-define(PROVIDER, dialyzer).
-define(DEPS, [{default, compile}, {default, app_discovery}]).
-define(OPTS, [
    %% TODO: implement incremental PLTs
    {base_plt_location, undefined, "base-plt-location", string,
        "The location of base PLT file, defaults to $HOME/.cache/rebar3"},
    {plt_location, undefined, "plt-location", string,
        "The location of the PLT file, defaults to the profile's base directory"},
    {plt_prefix, undefined, "plt-prefix", string,
        "The prefix to the PLT file, defaults to application name"},
    {atomvm_root, undefined, "atomvm_root", string,
        "Base path to AtomVM install directory (i.e. /opt/atomvm), only needed if the \"atomvm\" launcher script is not in PATH."},
    {libraries, undefined, "libraries", string,
        "Comma-separated AtomVM libraries to build the base PLT from, in order of precedence, defaults to all installed libraries"}
    %% TODO: implement statistics
    %{statistics, undefined, "statistics", boolean, "Print information about the progress of execution. Default: false" }]
]).

-include_lib("kernel/include/file.hrl").

%% ===================================================================
%% Public API
%% ===================================================================
%%
%% provider implementation
%%
-spec init(rebar_state:t()) -> {ok, rebar_state:t()}.
init(State) ->
    Provider = providers:create([
        % The atomvm namespace
        {namespace, atomvm},
        % The 'user friendly' name of the task
        {name, ?PROVIDER},
        % The module implementation of the task
        {module, ?MODULE},
        % The task can be run by the user, always true
        {bare, true},
        % The list of dependencies
        {deps, ?DEPS},
        % How to use the plugin
        {example, "rebar3 atomvm dialyzer"},
        % list of options understood by the plugin
        {opts, ?OPTS},
        {short_desc, "Dialyze an AtomVM application"},
        {desc,
            "~n"
            "Use this plugin to check an AtomVM application for type discrepancies.~n"
            "This plugin depends on an installed atomvm launcher in the users PATH.~n"}
    ]),
    {ok, rebar_state:add_provider(State, Provider)}.

-spec do(rebar_state:t()) -> {ok, rebar_state:t()} | {error, string()}.
do(State) ->
    try
        Config = get_opts(State),
        rebar_api:debug("Effective opts for ~p: ~p", [?PROVIDER, Config]),
        ok = do_dialize(Config, State),
        {ok, State}
    catch
        C:E:S ->
            rebar_api:error("An error (~p) occurred in the ~p task.", [E, ?PROVIDER]),
            rebar_api:debug("Class=~p Error=~p~nSTACKTRACE:~n~p~n", [C, E, S]),
            {error, E}
    end.

-spec format_error(any()) -> iolist().
format_error(Reason) ->
    io_lib:format("~p", [Reason]).

%% ===================================================================
%% Internal functions
%% ===================================================================

%% @private
-spec get_opts(State :: rebar_state:t()) -> map().
get_opts(State) ->
    {ParsedArgs, _} = rebar_state:command_parsed_args(State),
    RebarOpts = atomvm_rebar3_plugin:get_atomvm_rebar_provider_config(State, ?PROVIDER),
    ParsedOpts = atomvm_rebar3_plugin:proplist_to_map(ParsedArgs),
    maps:merge(RebarOpts, ParsedOpts).

%% @private
-spec print_warnings(Warnings :: [any(), ...]) -> ok.
print_warnings(Warnings) ->
    lists:foreach(
        fun(Warning) ->
            io:format("~s", [dialyzer:format_warning(Warning)])
        end,
        Warnings
    ),
    ok.

%% @private
do_dialize(Config, State) ->
    %% check base_plt exists and is up to date
    Version = atomvm_version(Config),
    BasePLT = base_plt_absname(Config, Version),
    case dialyzer:plt_info(BasePLT) of
        {ok, _} ->
            check_base_plt(Config, Version);
        _ ->
            do_build_base_plt(Config, Version)
    end,

    %% dialyze sources
    PLT = plt_absolute_name(State),
    case dialyzer:plt_info(PLT) of
        {ok, _} ->
            check_app_plt(State);
        _ ->
            do_build_plt(State)
    end,
    AppBEAMs = get_app_beam_abspath(State),
    rebar_api:info("Analyzing application with dialyzer...", []),
    try
        dialyzer:run([
            {analysis_type, succ_typings}, {files_rec, [AppBEAMs]}, {plts, [PLT, BasePLT]}
        ])
    of
        [] ->
            rebar_api:info("No problems found by dialyzer.~n", []),
            ok;
        Problems ->
            print_warnings(Problems)
    catch
        throw:{dialyzer_error, Reason} ->
            rebar_api:abort("Dialyzer failed! reason: ~p.~n", [Reason]);
        error:{dialyzer_error, Reason} ->
            rebar_api:abort("Dialyzer failed! reason: ~p.~n", [Reason])
    end,
    ok.

% @private
check_base_plt(Config, Version) ->
    rebar_api:info("Checking AtomVM base PLT...", []),
    PLT = base_plt_absname(Config, Version),
    try
        dialyzer:run([
            {analysis_type, plt_check}, {init_plt, PLT}, {output_plt, PLT}
        ])
    of
        [] ->
            ok;
        _ ->
            ok = do_build_base_plt(Config, Version)
    catch
        throw:{dialyzer_error, _} ->
            ok = do_build_base_plt(Config, Version);
        error:{dialyzer_error, _} ->
            ok = do_build_base_plt(Config, Version)
    end,
    ok.

% @private
base_plt_absname(Config, Version) ->
    Home =
        case os:getenv("HOME") of
            false ->
                rebar_api:abort("Unable to locate users home directory", []);
            Path ->
                string:trim(Path)
        end,
    Base = maps:get(base_plt_location, Config, filename:join(Home, ".cache/rebar3")),
    BasePLT = filename:absname_join(filename:absname(Base), "AtomVM-" ++ Version ++ ".plt"),
    rebar_api:debug("Base PLT file: ~p", [BasePLT]),
    string:trim(BasePLT).

% @private
do_build_base_plt(Config, Version) ->
    rebar_api:info("Building AtomVM base PLT...", []),
    %% build plt
    Beams = base_beams(Config, Version),
    PLT = base_plt_absname(Config, Version),
    try
        %% no init_plt, dialyzer ignores it for plt_build with an output_plt,
        %% and OTP 25 rejects an init_plt that does not exist yet
        dialyzer:run([
            {analysis_type, plt_build}, {output_plt, PLT}, {files, Beams}
        ])
    of
        [] ->
            ok;
        %% the libraries' own warnings say nothing about the application under
        %% analysis, which reports its own in the next step
        Warnings ->
            lists:foreach(
                fun(Warning) -> rebar_api:debug("~s", [dialyzer:format_warning(Warning)]) end,
                Warnings
            )
    catch
        throw:{dialyzer_error, Error} ->
            rebar_api:abort("Failed to create base plt, error:~p~n", [Error]);
        error:{dialyzer_error, Error} ->
            rebar_api:abort("Failed to create base plt, error:~p~n", [Error])
    end.

% @private
check_app_plt(State) ->
    rebar_api:info("Checking application PLT...", []),
    PLT = plt_absolute_name(State),
    try dialyzer:run([{analysis_type, plt_check}, {plts, [PLT]}]) of
        _ ->
            ok
    catch
        throw:{dialyzer_error, _} ->
            ok = do_build_plt(State);
        error:{dialyzer_error, _} ->
            ok = do_build_plt(State)
    end,
    ok.

% @private
do_build_plt(State) ->
    rebar_api:info("Building application PLT...", []),
    %% build plt
    BEAMdir = string:trim(get_app_beam_abspath(State)),
    PLT = string:trim(plt_absolute_name(State)),
    try
        dialyzer:run([
            {analysis_type, plt_build},
            {output_plt, PLT},
            {files_rec, [BEAMdir]}
        ])
    of
        _ ->
            ok
    catch
        throw:{dialyzer_error, Error} ->
            rebar_api:abort("Failed to create application plt, error: ~p~n", [Error]);
        error:{dialyzer_error, Error} ->
            rebar_api:abort("Failed to create application plt, error: ~p~n", [Error])
    end.

%% @private
plt_absolute_name(State) ->
    {App, Path} = app_profile_abs_dir(State),
    ProjectPLT = filename:absname_join(Path, App ++ ".plt"),
    rebar_api:debug("Project plt: ~p~n", [ProjectPLT]),
    string:trim(ProjectPLT).

%% @private
%% The beam files to build the base PLT from.  Every AtomVM library under the
%% AtomVM root contributes its beams, one per module name, so that neither
%% several installed versions of a library nor the platform variants of a
%% module, gpio for one, reach dialyzer as duplicates.
-spec base_beams(Config :: map(), Version :: string()) -> [file:filename()].
base_beams(Config, Version) ->
    Root = atomvm_root(Config),
    Libraries = find_libraries(Root, Version),
    Selected = select_libraries(Libraries, Config),
    Beams = library_beams(Selected),
    if
        Libraries =:= [] ->
            rebar_api:abort("Unable to locate AtomVM libraries in ~s", [Root]);
        Selected =:= [] ->
            rebar_api:abort("Unable to locate the AtomVM libraries ~p in ~s", [
                configured_libraries(Config), Root
            ]);
        Beams =:= [] ->
            rebar_api:abort(
                "None of the AtomVM beams in ~s has debug information dialyzer can read", [
                    Root
                ]
            );
        true ->
            Beams
    end.

%% @private
%% The beam directory of each AtomVM library under Root, sorted by library
%% name.  Root may be an installation prefix, the lib/atomvm directory of an
%% installation, or a build directory, which covers the libraries of every
%% AtomVM release.
-spec find_libraries(Root :: file:filename(), Version :: string()) -> [{atom(), string()}].
find_libraries(Root, Version) ->
    ByName = lists:foldl(
        fun(Dir, Acc) ->
            {Name, LibVersion} = library(Dir),
            maps:update_with(
                Name,
                fun(Keep) -> newest(Keep, {LibVersion, Dir}, Version) end,
                {LibVersion, Dir},
                Acc
            )
        end,
        #{},
        library_dirs(Root)
    ),
    [{Name, Dir} || {Name, {_, Dir}} <- lists:keysort(1, maps:to_list(ByName))].

%% @private
%% An installation prefix keeps its libraries under lib/atomvm, the directory
%% of the installed libraries and a build tree keep them directly
library_dirs(Root) ->
    case filelib:wildcard(Root ++ "/lib/atomvm/{lib,libs}/*/{ebin,beams}") of
        [] ->
            filelib:wildcard(Root ++ "/{lib,libs}/*/{ebin,beams}") ++
                %% Compatibility with AtomVM v0.6.x and older
                filelib:wildcard(Root ++ "/{lib,libs}/*/src/{ebin,beams}");
        Dirs ->
            Dirs
    end.

%% @private
%% estdlib-0.7.0/ebin and estdlib/src/beams both name the library estdlib
library(Dir) ->
    Parent = filename:dirname(Dir),
    LibDir =
        case filename:basename(Parent) of
            %% Compatibility with AtomVM v0.6.x and older
            "src" ->
                filename:dirname(Parent);
            _ ->
                Parent
        end,
    {Name, Version} = split_version(filename:basename(LibDir)),
    {list_to_atom(Name), Version}.

%% @private
%% The name of a library from its directory, estdlib-0.7.0 naming estdlib of
%% version 0.7.0
split_version(String) ->
    split_version(String, []).

%% @private
split_version([$-, Digit | Rest], Acc) when Digit >= $0, Digit =< $9 ->
    {lists:reverse(Acc), [Digit | Rest]};
split_version([Char | Rest], Acc) ->
    split_version(Rest, [Char | Acc]);
split_version([], Acc) ->
    {lists:reverse(Acc), []}.

%% @private
%% Of several installed versions of a library, the one of the running AtomVM
%% version is kept, else the most recently installed one
newest(Keep, Candidate, VmVersion) ->
    case rank(Keep, VmVersion) < rank(Candidate, VmVersion) of
        true ->
            Candidate;
        false ->
            Keep
    end.

%% @private
rank({LibVersion, Dir}, VmVersion) ->
    {vm_match(LibVersion, VmVersion), mtime(Dir), Dir}.

%% @private
%% How much of the AtomVM version a library version starts, 0.7.0-beta.1
%% matching 0.7.0-beta.1+git.0123abcd, 0 if it does not
vm_match([], _VmVersion) ->
    0;
vm_match(LibVersion, VmVersion) ->
    case lists:prefix(LibVersion, VmVersion) of
        true ->
            case lists:nthtail(length(LibVersion), VmVersion) of
                [] -> length(LibVersion);
                [$+ | _] -> length(LibVersion);
                [$- | _] -> length(LibVersion);
                [$. | _] -> length(LibVersion);
                _ -> 0
            end;
        false ->
            0
    end.

%% @private
mtime(Dir) ->
    case file:read_file_info(Dir) of
        {ok, #file_info{mtime = Mtime}} ->
            Mtime;
        _ ->
            0
    end.

%% @private
%% The beam directories of the libraries to use, which take precedence in the
%% order they are listed; by default all of them, by name
select_libraries(Libraries, Config) ->
    case configured_libraries(Config) of
        [] ->
            [Dir || {_, Dir} <- Libraries];
        Wanted ->
            ByName = maps:from_list(Libraries),
            [Dir || Name <- Wanted, {ok, Dir} <- [maps:find(Name, ByName)]]
    end.

%% @private
configured_libraries(Config) ->
    case maps:get(libraries, Config, undefined) of
        undefined ->
            [];
        [] ->
            [];
        Library when is_atom(Library) ->
            [Library];
        Libraries when is_binary(Libraries) ->
            split_libraries(binary_to_list(Libraries));
        [First | _] = Libraries when is_integer(First) ->
            split_libraries(Libraries);
        Libraries when is_list(Libraries) ->
            [to_atom(Lib) || Lib <- Libraries]
    end.

%% @private
split_libraries(String) ->
    [
        list_to_atom(Name)
     || Lib <- string:split(String, ",", all), Name <- [string:trim(Lib)], Name =/= ""
    ].

%% @private
%% The first library providing a module wins
library_beams(Dirs) ->
    ByModule = lists:foldl(fun add_library/2, #{}, Dirs),
    lists:sort(maps:values(ByModule)).

%% @private
add_library(Dir, Acc) ->
    lists:foldl(fun add_beam/2, Acc, lists:sort(filelib:wildcard(Dir ++ "/*.beam"))).

%% @private
%% Dialyzer stops the whole analysis on a beam it cannot read, so the beams
%% it cannot use are left out; a beam this Erlang release cannot read at all
%% is reported, as leaving it out too would leave modules out of the PLT
%% without a word
add_beam(Beam, Acc) ->
    Module = filename:rootname(filename:basename(Beam)),
    case maps:is_key(Module, Acc) orelse not dialyzable(Beam) of
        true ->
            Acc;
        false ->
            maps:put(Module, Beam, Acc)
    end.

%% @private
dialyzable(Beam) ->
    try beam_lib:chunks(Beam, [abstract_code]) of
        {ok, {_Module, [{abstract_code, {raw_abstract_v1, _}}]}} ->
            true;
        %% compiled without debug information
        {ok, {_Module, [{abstract_code, no_abstract_code}]}} ->
            false;
        %% debug information of a language whose decoder is not available
        {error, beam_lib, {missing_backend, _File, _Module}} ->
            false;
        {error, beam_lib, Reason} ->
            rebar_api:abort("Unable to read the AtomVM beam ~s: ~p", [Beam, Reason])
    catch
        _:_ ->
            rebar_api:abort(
                "Unable to read the AtomVM beam ~s; it may have been compiled by a newer Erlang release than the one running rebar3",
                [Beam]
            )
    end.

%% @private
get_app_beam_abspath(State) ->
    {App, WorkDir} = app_profile_abs_dir(State),
    BEAMdir = filename:absname_join(WorkDir, "lib/" ++ App ++ "/ebin"),
    rebar_api:debug("App beam path for plt: ~p", [BEAMdir]),
    BEAMdir.

%% @private
atomvm_install_path() ->
    BinPath =
        case os:find_executable("atomvm") of
            false ->
                rebar_api:abort("Path to AtomVM installation not found!", []);
            AtomVM ->
                AtomVM
        end,
    [Base, _] = string:split(BinPath, "bin"),
    filename:join(filename:absname(Base), "lib/atomvm").

%% @private
atomvm_root(Config) ->
    case maps:get(atomvm_root, Config, undefined) of
        Root when Root =:= undefined; Root =:= [] ->
            atomvm_install_path();
        Root ->
            path(Root)
    end.

%% @private
path(Path) when is_binary(Path) ->
    path(binary_to_list(Path));
path(Path) ->
    string:trim(Path).

%% @private
to_atom(Atom) when is_atom(Atom) ->
    Atom;
to_atom(Binary) when is_binary(Binary) ->
    binary_to_atom(Binary, utf8);
to_atom(String) ->
    list_to_atom(String).

%% @private
atomvm_version(Config) ->
    Base = filename:absname(atomvm_root(Config)),
    Version =
        case filename:basename(Base) of
            "build" ->
                string:trim(os:cmd(filename:absname_join(Base, "src/AtomVM") ++ " -v"));
            _ ->
                string:trim(os:cmd("atomvm -v"))
        end,
    rebar_api:debug("AtomVM version = ~p", [Version]),
    Version.

% @private
app_profile_abs_dir(State) ->
    Profile =
        case rebar_state:current_profiles(State) of
            [Prof0 | _] ->
                Prof0;
            Prof1 when is_atom(Prof1) ->
                Prof1;
            Arg ->
                rebar_api:abort("Unable to determine rebar3 profile, got badarg ~p", [Arg])
        end,
    WorkDir = filename:absname(filename:join("_build", Profile)),
    ok = filelib:ensure_path(WorkDir),
    [App | _] =
        case rebar_state:current_app(State) of
            undefined ->
                rebar_state:project_apps(State);
            AppInfo ->
                [AppInfo]
        end,
    {binary_to_list(rebar_app_info:name(App)), WorkDir}.
