%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc The value of a short answer question, taken from the page of the person
%% that fills in the survey.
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

-module(filter_survey_prefill).

-export([
    survey_prefill/3,
    field/1,
    fields/0
]).

-include_lib("zotonic_core/include/zotonic.hrl").

%% @doc Return the html escaped value for the question, or an empty string.
-spec survey_prefill(Block, UserId, Context) -> binary() when
    Block :: map() | undefined,
    UserId :: m_rsc:resource() | undefined,
    Context :: z:context().
survey_prefill(undefined, _UserId, _Context) ->
    <<>>;
survey_prefill(_Block, undefined, _Context) ->
    <<>>;
survey_prefill(Block, UserId, Context) ->
    IsDate = maps:get(<<"validation">>, Block, undefined) =:= <<"date">>,
    case field(Block) of
        <<"date_start">> -> date_value(UserId, IsDate, Context);
        _ when IsDate -> <<>>;
        undefined -> <<>>;
        Field -> z_convert:to_binary(z_html:escape_check(value(Field, UserId, Context)))
    end.

%% @doc The person's field that is used for the question. Without a choice the
%% validation and the name of the question decide.
-spec field(Block) -> binary() | undefined when
    Block :: map().
field(Block) ->
    case maps:get(<<"prefill">>, Block, undefined) of
        Empty when Empty =:= undefined; Empty =:= <<>> ->
            automatic_field(
                maps:get(<<"validation">>, Block, undefined),
                maps:get(<<"name">>, Block, undefined));
        Field ->
            case lists:member(Field, fields()) of
                true -> Field;
                false -> undefined
            end
    end.

automatic_field(<<"phone">>, _Name) -> <<"phone">>;
automatic_field(<<"email">>, _Name) -> <<"email">>;
automatic_field(<<"date">>, _Name) -> undefined;
automatic_field(_Validation, Name) ->
    Known = [
        <<"name">>, <<"name_first">>, <<"name_surname_prefix">>, <<"name_surname">>,
        <<"email">>, <<"phone">>, <<"phone_mobile">>,
        <<"address_street_1">>, <<"address_street_2">>, <<"address_city">>,
        <<"address_state">>, <<"address_postcode">>
    ],
    case lists:member(Name, Known) of
        true -> Name;
        false -> undefined
    end.

%% @doc All fields an editor can choose, see _admin_survey_prefill_options.tpl
-spec fields() -> [ binary() ].
fields() ->
    [
        <<"name">>, <<"name_first">>, <<"name_middle">>, <<"name_surname_prefix">>,
        <<"name_surname">>, <<"date_start">>,
        <<"email">>, <<"mail_email">>, <<"phone">>, <<"phone_mobile">>, <<"phone_alt">>,
        <<"phone_emergency">>, <<"website">>,
        <<"billing_name">>, <<"billing_email">>, <<"billing_phone">>
    ] ++ [
        <<Address/binary, Part/binary>>
        || Address <- [ <<"address_">>, <<"mail_">>, <<"billing_">> ],
           Part <- [ <<"street_1">>, <<"street_2">>, <<"postcode">>, <<"city">>, <<"state">>, <<"country">> ]
    ].

value(<<"name">>, UserId, Context) ->
    Names = [ value(F, UserId, Context) || F <- [ <<"name_first">>, <<"name_surname_prefix">>, <<"name_surname">> ] ],
    iolist_to_binary(lists:join(<<" ">>, [ N || N <- Names, N =/= <<>> ]));
value(Field, UserId, Context) when
    Field =:= <<"address_country">>; Field =:= <<"mail_country">>; Field =:= <<"billing_country">> ->
    case prop(Field, UserId, Context) of
        <<>> -> <<>>;
        Code -> country(Code, Context)
    end;
value(Field, UserId, Context) ->
    prop(Field, UserId, Context).

%% Countries are stored as a code if mod_l10n is active, and as text without it.
country(Code, Context) ->
    case z_module_manager:active(mod_l10n, Context) of
        true -> z_convert:to_binary(m_l10n:country_name(Code, Context));
        false -> Code
    end.

%% The access control of the person's page decides if the property is visible.
prop(Field, UserId, Context) ->
    case m_rsc:p(UserId, Field, Context) of
        undefined -> <<>>;
        #trans{} = Tr -> z_string:trim(z_trans:lookup_fallback(Tr, Context));
        Value -> z_string:trim(z_convert:to_binary(Value))
    end.

%% A date field needs the ISO date, a text field shows a readable date. The date
%% of a whole day is not moved to the timezone of the visitor.
date_value(UserId, IsDate, Context) ->
    case m_rsc:p(UserId, <<"date_start">>, Context) of
        {{_,_,_},{_,_,_}} = Date ->
            Context1 = case z_convert:to_bool(m_rsc:p(UserId, <<"date_is_all_day">>, Context)) of
                true -> z_context:set_tz(<<"UTC">>, Context);
                false -> Context
            end,
            Format = case IsDate of true -> "Y-m-d"; false -> "j F Y" end,
            z_convert:to_binary(z_datetime:format(Date, Format, Context1));
        _ ->
            <<>>
    end.
