%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Parse and inspect survey conditions without evaluating them.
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

-module(survey_editor_validation).
-moduledoc("
Bounded, side-effect-free survey condition inspection using the runtime grammar.
The compiler tree is checked before simplification, which can discard unknown
filters. Filter availability/arity is checked without calling the filter.
Diagnostics are advisory and do not alter survey execution or saving.
").
-export([validate/1]).

-spec validate(Expressions) -> {ok, [map()]} | {error, badarg}
    when Expressions :: term().
validate(Expressions) when is_list(Expressions), length(Expressions) =< 128 ->
    case lists:all(fun(E) -> is_binary(E) andalso byte_size(E) =< 4096 end, Expressions) of
        true -> {ok, [inspect(E) || E <- Expressions]};
        false -> {error, badarg}
    end;
validate(_) ->
    {error, badarg}.

inspect(Expression) ->
    % Match survey_q_page_break's trimming and entity decoding.
    case z_html:unescape(z_string:trim(Expression)) of
        <<>> -> result(unconditional, [], []);
        Expr ->
            try inspect_expression(Expr)
            catch
                _:_ -> result(error, [], [diagnostic(syntax, <<>>)])
            end
    end.

inspect_expression(Expr) ->
    case template_compiler_scanner:scan(<<"{{", Expr/binary, "}}">>) of
        {ok, Tokens} ->
            case template_compiler_parser:parse(Tokens) of
                {ok, {base, [{value, _, _, []} = Tree]}} ->
                    case lists:usort(filters(Tree)) of
                        [] ->
                            case z_expression:parse(Expr) of
                                % The simplified runtime tree loses the distinction between
                                % literal properties and dynamic indexes. Inspect the source tree.
                                {ok, _Parsed} -> result(ok, lists:usort(variables(Tree)), []);
                                {error, Reason} -> syntax_error(Reason)
                            end;
                        Diagnostics -> result(error, [], Diagnostics)
                    end;
                {ok, _} -> result(error, [], [diagnostic(syntax, <<>>)]);
                {error, Reason} -> syntax_error(Reason)
            end;
        {error, Reason} -> syntax_error(Reason)
    end.

syntax_error({_Location, Module, Reason}) ->
    Detail = unicode:characters_to_binary(Module:format_error(Reason)),
    result(error, [], [diagnostic(syntax, Detail)]);
syntax_error(_) ->
    result(error, [], [diagnostic(syntax, <<>>)]).

filters({apply_filter, Expr, {filter, {identifier, _, Name}, Args}}) ->
    filter_diagnostics(Name, length(Args)) ++ filters(Expr) ++ filters(Args);
filters(Tuple) when is_tuple(Tuple) -> filters(tuple_to_list(Tuple));
filters(List) when is_list(List) -> lists:flatmap(fun filters/1, List);
filters(_) -> [].

% These filters are implemented directly in z_expression, not via apply/3.
filter_diagnostics(Name, Arity) when Name =:= <<"default">>;
                                    Name =:= <<"if_undefined">>;
                                    Name =:= <<"if_none">> ->
    case Arity of
        1 -> [];
        _ -> [diagnostic(filter_arguments, Name)]
    end;
filter_diagnostics(Name, Arity) ->
    try
        Module = binary_to_existing_atom(<<"filter_", Name/binary>>, utf8),
        Function = binary_to_existing_atom(Name, utf8),
        case code:ensure_loaded(Module) of
            {module, Module} ->
                case erlang:function_exported(Module, Function, Arity + 2) of
                    true -> [];
                    false -> [diagnostic(filter_arguments, Name)]
                end;
            _ -> [diagnostic(unknown_filter, Name)]
        end
    catch
        error:badarg -> [diagnostic(unknown_filter, Name)]
    end.

variables({find_value, [{identifier, _, Name} | Path]}) ->
    [Name | lists:flatmap(fun path_variables/1, Path)];
variables(Tuple) when is_tuple(Tuple) -> variables(tuple_to_list(Tuple));
variables(List) when is_list(List) -> lists:flatmap(fun variables/1, List);
variables(_) -> [].

% A dotted identifier is a literal property; bracketed expressions can use variables.
path_variables({expr, Expression}) -> variables(Expression);
path_variables(_) -> [].

result(Status, Variables, Diagnostics) ->
    #{status => Status, variables => Variables, diagnostics => Diagnostics}.

diagnostic(Code, Detail) -> #{code => Code, detail => Detail}.
