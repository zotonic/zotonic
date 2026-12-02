%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Prepare media uploads with scoped temporary file cleanup.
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

-module(z_media_upload_prepare).
-moduledoc("Run composable upload transformations before archival, with scoped temporary files.").
-export([run/4]).
-include_lib("zotonic_core/include/zotonic.hrl").

-spec run(Upload, Options, Archive, Context) -> Result when
    Upload :: #media_upload_preprocess{}, Options :: list(),
    Archive :: fun((#media_upload_preprocess{}) -> Result), Context :: z:context(), Result :: term().
run(Upload, Options, Archive, Context) ->
    case z_notifier:get_observers(media_upload_prepare, Context) of
        [] -> Archive(Upload);
        _ ->
            Dir = z_tempfile:new("-media-prepare"),
            ok = file:make_dir(Dir),
            ok = file:change_mode(Dir, 8#700),
            Guard = z_media_temp:guard(Dir, directory),
            try
                case z_notifier:foldl(#media_upload_prepare{options = Options, temp_dir = Dir}, Upload, Context) of
                    #media_upload_preprocess{} = Prepared -> Archive(Prepared);
                    {error, _} = Error -> Error
                end
            after
                z_media_temp:release(Guard)
            end
    end.
