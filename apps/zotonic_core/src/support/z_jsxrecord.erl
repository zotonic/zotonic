%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2017-2024 Marc Worrell
%% @doc Define records for JSON encoding
%% @end

%% Copyright 2017-2024 Marc Worrell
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

-module(z_jsxrecord).

-export([
    init/0, encode/1, decode/1
]).

-compile(nowarn_unused_record).

%% jsxrecord registers every record in this module's abstract code for
%% both encoding and decoding. Exclude server-only records at compile time.
-define(ZOTONIC_JSXRECORD, true).
-include_lib("zotonic_core/include/zotonic.hrl").

%% Used in EXIF - defined here for ensuring that this record is known.
-record(ratio, {
        numerator :: integer(),
        denominator :: integer()
    }).

%% @doc Let jsxrecord load the Zotonic record definitions from this module
init() ->
    %% Decoding depends on the registered field definitions from the first request.
    ok = jsxrecord:load_records(?MODULE),
    application:set_env(mqtt_sessions, json_encoder, ?MODULE).

%% MQTT uses one module for both directions.
encode(Term) -> jsxrecord:encode(Term).
decode(Bin) -> z_deserialize:json(Bin, transport).
