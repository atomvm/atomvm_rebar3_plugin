%%
%% Copyright (c) 2026 Uncle Grumpy <winford@object.stream>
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
%
% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
%
-module(dialyzer_tests).

-export([run/1]).

-include_lib("kernel/include/file.hrl").

%% What the task must never end with, whatever the AtomVM installation looks
%% like
-define(FAILURES, [
    "Failed to", "rebar_abort", "Uncaught error", "Duplicate modules", "Could not scan"
]).

-define(OBSOLETE_FAKE,
    "-module(fake).\n"
    "-export([obsolete/0]).\n"
    "-spec obsolete() -> ok.\n"
    "obsolete() -> ok.\n"
).

-define(CURRENT_FAKE,
    "-module(fake).\n"
    "-export([current/0]).\n"
    "-spec current() -> ok.\n"
    "current() -> ok.\n"
).

%% twin:value/0 returns an atom for the library aaa and an integer for zzz,
%% so that the analysis tells which of the two libraries was used
-define(AAA_TWIN,
    "-module(twin).\n"
    "-export([value/0]).\n"
    "-spec value() -> atom().\n"
    "value() -> some_atom.\n"
).

-define(ZZZ_TWIN,
    "-module(twin).\n"
    "-export([value/0]).\n"
    "-spec value() -> integer().\n"
    "value() -> 42.\n"
).

-define(NO_DEBUG_INFO,
    "-module(nodebug).\n"
    "-export([f/0]).\n"
    "f() -> ok.\n"
).

run(Opts) ->
    ok = test_default(Opts),
    ok = test_cached(Opts),
    ok = test_installation(Opts),
    ok = test_build_tree(Opts),
    ok = test_libraries(Opts),
    ok = test_unreadable(Opts),
    ok.

%% @private
%% Against the installed AtomVM: the base PLT is built from the libraries,
%% the platform ones included, and the application is analyzed with it
test_default(Opts) ->
    Output = dialyze(Opts, dialyzable, [], "dialyzer"),

    ok = expect_success(Output),
    ok = test:expect_contains("Building AtomVM base PLT...", Output),
    ok = test:expect_contains("Building application PLT...", Output),
    ok = test:expect_contains("Analyzing application with dialyzer...", Output),
    %% the type discrepancy in the application, and nothing else
    ok = test:expect_contains("dialyzable.erl:", Output),
    ok = test:expect_contains("can never match the type", Output),
    ok = expect_not_contains("missing or unexported", Output),
    ok = expect_not_contains("Unknown function", Output),

    %% one beam per module, from the standard and the platform libraries alike
    BasePLT = base_plt(Opts, dialyzable, "dialyzer"),
    {ok, Info} = dialyzer:plt_info(BasePLT),
    {files, Files} = lists:keyfind(files, 1, Info),
    ok = expect_count(1, "lists.beam", Files),
    ok = expect_count(1, "gpio.beam", Files),

    test:tick().

%% @private
%% A second run finds both PLTs and only checks them
test_cached(Opts) ->
    Output = dialyze(Opts, dialyzable, [], "dialyzer"),

    ok = expect_success(Output),
    ok = test:expect_contains("Checking AtomVM base PLT...", Output),
    ok = test:expect_contains("Checking application PLT...", Output),
    ok = test:expect_contains("Analyzing application with dialyzer...", Output),
    ok = test:expect_contains("can never match the type", Output),
    ok = expect_not_contains("Building", Output),

    test:tick().

%% @private
%% An installation given by its prefix, with two versions of a library, a
%% module provided by two libraries and a beam without debug information
test_installation(Opts) ->
    ok = fake_installation(Opts),
    Output = dialyze(Opts, dialyzer_libs, [{"--atomvm_root", "_build/fake/prefix"}], "prefix"),

    ok = expect_success(Output),
    ok = test:expect_contains("Building AtomVM base PLT...", Output),
    ok = test:expect_contains("Analyzing application with dialyzer...", Output),
    %% the version of the running AtomVM, not the later installed one, is used
    ok = test:expect_contains("fake:obsolete/0", Output),
    ok = expect_not_contains("fake:current/0", Output),
    %% of the two libraries providing twin, the first by name is used
    ok = expect_not_contains("will never return", Output),

    test:tick().

%% @private
%% Compatibility with AtomVM v0.6.x and older
%% The build directory of an AtomVM release that installs no beams
test_build_tree(Opts) ->
    ok = fake_build(Opts),
    Output = dialyze(Opts, dialyzer_libs, [{"--atomvm_root", "_build/fake/build"}], "build"),

    ok = expect_success(Output),
    ok = test:expect_contains("Building AtomVM base PLT...", Output),
    ok = test:expect_contains("Analyzing application with dialyzer...", Output),
    ok = test:expect_contains("fake:obsolete/0", Output),
    ok = expect_not_contains("fake:current/0", Output),
    %% of the two libraries providing twin, the first by name is used
    ok = expect_not_contains("will never return", Output),

    test:tick().

%% @private
%% The libraries listed take precedence in the order they are listed
test_libraries(Opts) ->
    ok = fake_installation(Opts),
    Output = dialyze(
        Opts,
        dialyzer_libs,
        [
            {"--atomvm_root", "_build/fake/prefix"},
            {"--libraries", "zzz,fake"}
        ],
        "libraries"
    ),

    ok = expect_success(Output),
    ok = test:expect_contains("Building AtomVM base PLT...", Output),
    ok = test:expect_contains("Analyzing application with dialyzer...", Output),
    ok = test:expect_contains("fake:obsolete/0", Output),
    ok = expect_not_contains("fake:current/0", Output),
    ok = test:expect_contains("will never return", Output),

    test:tick().

%% @private
%% A beam the running Erlang release cannot read is reported, not left out
%% of the base PLT without a word
test_unreadable(Opts) ->
    Libs = test:make_path([
        maps:get(apps_dir, Opts), "dialyzer_libs", "_build/fake/broken/lib/atomvm/lib"
    ]),
    Broken = test:make_path([Libs, "broken-1.0.0", "ebin", "broken.beam"]),
    ok = filelib:ensure_dir(Broken),
    ok = file:write_file(Broken, <<"not a beam file">>),
    Output = dialyze(Opts, dialyzer_libs, [{"--atomvm_root", "_build/fake/broken"}], "broken"),

    ok = test:expect_contains("Building AtomVM base PLT...", Output),
    ok = test:expect_contains("Unable to read the AtomVM beam", Output),
    ok = test:expect_contains("broken.beam", Output),
    ok = test:expect_contains("EXIT=1", Output),
    ok = expect_not_contains("Analyzing application with dialyzer...", Output),

    test:tick().

%% @private
%% Runs the task in an application, keeping its base PLT under the build
%% directory, and appends the exit status of rebar3 to the output
dialyze(Opts, App, Args, Name) ->
    AppDir = test:make_path([maps:get(apps_dir, Opts), atom_to_list(App)]),
    Cmd =
        test:create_rebar3_cmd(
            AppDir,
            dialyzer,
            [{"--base-plt-location", "_build/" ++ Name} | Args],
            []
        ),
    test:execute_cmd(lists:flatten(Cmd) ++ " ; echo EXIT=$?", Opts).

%% @private
base_plt(Opts, App, Name) ->
    Dir = test:make_path([maps:get(apps_dir, Opts), atom_to_list(App), "_build", Name]),
    case filelib:wildcard(Dir ++ "/AtomVM-*.plt") of
        [PLT] ->
            PLT;
        PLTs ->
            {error, {expected, one_base_plt_in, Dir, found, PLTs}}
    end.

%% @private
%% A fake installation of the atomvm reported by the launcher in the PATH,
%% whose libraries are laid out as AtomVM installs them: under the prefix in
%% lib/atomvm/lib, each in a directory named after the library and version.
fake_installation(Opts) ->
    Libs = test:make_path([
        maps:get(apps_dir, Opts), "dialyzer_libs", "_build/fake/prefix/lib/atomvm/lib"
    ]),
    %% the current version matches the running AtomVM but looks older than the
    %% obsolete one, by modification time and by name
    Current = "fake-" ++ vm_version(),
    ok = compile_beam(?CURRENT_FAKE, fake, test:make_path([Libs, Current, "ebin"]), [debug_info]),
    Info = #file_info{mtime = {{2000, 1, 1}, {0, 0, 0}}},
    ok = file:write_file_info(test:make_path([Libs, Current]), Info),
    ok = compile_beam(?OBSOLETE_FAKE, fake, test:make_path([Libs, "fake-9.9.9", "ebin"]), [
        debug_info
    ]),
    ok = compile_beam(?AAA_TWIN, twin, test:make_path([Libs, "aaa-1.0.0", "ebin"]), [debug_info]),
    ok = compile_beam(?ZZZ_TWIN, twin, test:make_path([Libs, "zzz-1.0.0", "ebin"]), [debug_info]),
    ok = compile_beam(?NO_DEBUG_INFO, nodebug, test:make_path([Libs, "nodebug-1.0.0", "ebin"]), [
        no_debug_info
    ]),
    ok.

%% @private
%% Compatibility with AtomVM v0.6.x and older
%% The same libraries in a build directory, where AtomVM keeps their beams
fake_build(Opts) ->
    Libs = test:make_path([maps:get(apps_dir, Opts), "dialyzer_libs", "_build/fake/build/libs"]),
    ok = compile_beam(?CURRENT_FAKE, fake, test:make_path([Libs, "fake", "src", "beams"]), [
        debug_info
    ]),
    ok = compile_beam(?AAA_TWIN, twin, test:make_path([Libs, "aaa", "src", "beams"]), [debug_info]),
    ok = compile_beam(?ZZZ_TWIN, twin, test:make_path([Libs, "zzz", "src", "beams"]), [debug_info]),
    %% the version of such a tree is read from its AtomVM executable
    Executable = test:make_path([
        maps:get(apps_dir, Opts), "dialyzer_libs", "_build/fake/build/src/AtomVM"
    ]),
    ok = filelib:ensure_dir(Executable),
    ok = file:write_file(Executable, "#!/bin/sh\necho 9.9.9\n"),
    ok = file:change_mode(Executable, 8#755),
    ok.

%% @private
%% Writes Source out and compiles it into Dir
compile_beam(Source, Module, Dir, Options) ->
    Src = test:make_path([Dir, atom_to_list(Module) ++ ".erl"]),
    ok = filelib:ensure_dir(Src),
    ok = file:write_file(Src, Source),
    Result = compile:file(Src, [return_errors, return_warnings, {outdir, Dir} | Options]),
    ok = file:delete(Src),
    case Result of
        {ok, _} ->
            ok;
        {ok, _, _} ->
            ok;
        Error ->
            {error, {compiling, Src, Error}}
    end.

%% @private
%% The version the atomvm launcher in the PATH reports, up to its git revision
vm_version() ->
    [Version | _] = string:split(string:trim(os:cmd("atomvm -v")), "+"),
    Version.

%% @private
expect_success(Output) ->
    ok = test:expect_contains("EXIT=0", Output),
    lists:foreach(fun(Failure) -> ok = expect_not_contains(Failure, Output) end, ?FAILURES).

%% @private
expect_not_contains(String, Output) ->
    case string:find(Output, String) of
        nomatch ->
            ok;
        _ ->
            {error, {expected, String, not_contained_in, Output}}
    end.

%% @private
expect_count(Count, Name, Files) ->
    Found = length([File || File <- Files, string:equal(filename:basename(File), Name)]),
    case Found of
        Count ->
            ok;
        _ ->
            {error, {expected, Count, Name, found, Found, in, Files}}
    end.
