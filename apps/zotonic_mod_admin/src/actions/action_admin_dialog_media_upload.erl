%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2009-2026 Marc Worrell
%% @doc Open a dialog with some fields to upload a new media.
%% @end

%% Copyright 2009-2026 Marc Worrell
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

-module(action_admin_dialog_media_upload).
-moduledoc(#{
    zotonic_keywords => ["reference", "frontend_developer", "wire_action", "media_management", "media_resource", "file_uploads", "upload"]
}).
-moduledoc("
Shows the admin dialog for uploading a media item. See [Media](/id/doc_developerguide_media#guide-media).

The dialog accepts either a local file or a URL.

Arguments:

* `intent` is `create`, `connect`, `select`, or `update`. It defaults to
  `update` when `id` is present and to `connect` otherwise.
* `id` identifies the media resource whose file is replaced for `update`.
* `subject_id` and `predicate` connect a newly created medium to a resource;
  `predicate` defaults to `depiction`.
* `title` overrides the dialog heading.
* `stay` prevents redirecting after creation.
* `center` controls the dialog's centering option and defaults to `1`.
* `action` can be repeated to run actions after a successful upload.
* `callback` names a safe JavaScript callback that receives the new media id.

```django
{% button text=\"Add image\" action={dialog_media_upload intent=\"connect\" subject_id=id predicate=\"depiction\"} %}
```
").
-author("Marc Worrell <marc@worrell.nl").

%% interface functions
-export([
    render_action/4,
    event/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").

render_action(TriggerId, TargetId, Args, Context) ->
    Title = proplists:get_value(title, Args),
    Id = proplists:get_value(id, Args),
    Intent = case proplists:get_value(intent, Args) of
        undefined when Id =:= undefined -> <<"connect">>;
        undefined -> <<"update">>;
        Int -> Int
    end,
    SubjectId = proplists:get_value(subject_id, Args),
    Predicate = proplists:get_value(predicate, Args, depiction),
    Actions = proplists:get_all_values(action, Args),
    Stay = proplists:get_value(stay, Args, false),
    Center = proplists:get_value(center, Args, 1),
    Callback = proplists:get_value(callback, Args),
    Postback = {media_upload_dialog, Title, Intent, Id, SubjectId, Predicate, Stay, Center, Callback, Actions},
    {PostbackMsgJS, _PickledPostback} = z_render:make_postback(Postback, click, TriggerId, TargetId, ?MODULE, Context),
    {PostbackMsgJS, Context}.


%% @doc Fill the dialog with the new page form. The form will be posted back to this module.
-spec event(term(), z:context()) -> z:context().
event(#postback{message={media_upload_dialog, Title, Intent, Id, SubjectId, Predicate, Stay, Center, Callback, Actions}}, Context) ->
    Vars = [
        {delegate, atom_to_list(?MODULE)},
        {intent, Intent},
        {id, Id},
        {subject_id, SubjectId},
        {title, Title},
        {actions, Actions},
        {callback, Callback},
        {predicate, Predicate},
        {stay, Stay},
        {center, Center}
    ],
    DTitle = case Id of
        undefined -> ?__("Add a new media file", Context);
        _ -> ?__("Replace current medium", Context)
    end,
    z_render:dialog(DTitle, "_action_dialog_media_upload.tpl", Vars, Context);


event(#submit{message={media_upload, EventProps}, form=Form}, Context) ->
    UploadContext = z_context:set(dialog_upload_form, Form, Context),
    case z_context:get_q(<<"upload_file">>, Context) of
        #upload{ filename = OriginalFilename } = Upload ->
            Category = proplists:get_value(category, EventProps),
            Intent = proplists:get_value(intent, EventProps),
            Props = case Intent of
                <<"update">> ->
                    R = #{
                        <<"original_filename">> => OriginalFilename
                    },
                    case z_context:get_q(<<"medium_language">>, Context) of
                        undefined ->
                            R;
                        Language when is_binary(Language) ->
                            R#{
                                <<"medium_language">> => Language
                            }
                    end;
                _ ->
                    NewTitle = z_string:trim(z_convert:to_binary(z_context:get_q(<<"new_media_title">>, Context))),
                    IsDependent = z_convert:to_bool( z_context:get_q(<<"is_dependent">>, Context, false) ),
                    IsPublished = z_convert:to_bool( z_context:get_q(<<"is_published">>, Context, true) ),
                    Props0 = #{
                        <<"is_published">> => IsPublished,
                        <<"is_dependent">> => IsDependent,
                        <<"title">> =>  NewTitle,
                        <<"original_filename">> => OriginalFilename,
                        <<"medium_language">> => z_context:get_q(<<"medium_language">>, Context)
                    },
                    add_content_group(EventProps, Props0, Context)
            end,
            Opts = [
                {preferred_category, Category}
            ],
            handle_media_upload(Intent, EventProps, UploadContext,
                                %% insert fun
                                fun(Ctx) -> m_media:insert_file(Upload, Props, Opts, Ctx) end,
                                %% replace fun
                                fun(Id, Ctx) -> m_media:replace_file(Upload, Id, Props, replacement_options(Context) ++ Opts, Ctx) end);
        _ ->
            Text = ?__("Add a new media file", Context),
            z_render:growl(Text, upload_feedback(true, Text, UploadContext))
    end;

event(#submit{message={media_url, EventProps}}, Context) ->
    Category = proplists:get_value(category, EventProps),
    Url = z_context:get_q(<<"url">>, Context),
    Intent = proplists:get_value(intent, EventProps),
    Props = case Intent of
        <<"update">> ->
            #{};
        _ ->
            IsDependent = z_convert:to_bool( z_context:get_q(<<"is_dependent">>, Context, false) ),
            IsPublished = z_convert:to_bool( z_context:get_q(<<"is_published">>, Context, true) ),
            Props0 = #{
                <<"is_published">> => IsPublished,
                <<"is_dependent">> => IsDependent,
                <<"title">> => z_context:get_q_validated(<<"new_media_title_url">>, Context)
            },
            add_content_group(EventProps, Props0, Context)
    end,
    Opts = [
        {preferred_category, Category}
    ],
    handle_media_upload(Intent, EventProps, Context,
                        %% insert fun
                        fun(Ctx) -> m_media:insert_url(Url, Props, Opts, Ctx) end,
                        %% replace fun
                        fun(Id, Ctx) -> m_media:replace_url(Url, Id, Props, Opts, Ctx) end).


replacement_options(Context) ->
    [
        {media_metadata_update, z_context:get_q(<<"media_metadata_update">>, Context) =:= <<"1">>},
        {media_metadata_keep_text, z_context:get_q(<<"media_metadata_keep_text">>, Context) =:= <<"1">>}
    ].

add_content_group(EventProps, Props, Context) ->
    case content_group_id(
        proplists:get_value(content_group_id, EventProps),
        proplists:get_value(subject_id, EventProps),
        Context
    ) of
        undefined ->
            Props;
        ContentGroupId ->
            Props#{ <<"content_group_id">> => ContentGroupId }
    end.

content_group_id(undefined, SubjectId, Context) when is_integer(SubjectId) ->
    m_rsc:p_no_acl(SubjectId, content_group_id, Context);
content_group_id(ContentGroupId, _SubjectId, _Context) ->
    ContentGroupId.

%% Handling the media upload.
handle_media_upload(<<"update">>, EventProps, Context, _InsertFun, ReplaceFun) ->
    % Note: the 'stay' event argument is ignored here because we never redirect
    Actions = proplists:get_value(actions, EventProps, []),
    Id = proplists:get_value(id, EventProps),
    MediaContext = case z_context:get_q(<<"media_metadata_update">>, Context) of
        <<"1">> -> Context;
        _ -> z_context:set(admin_media_update_id, Id, Context)
    end,
    case ReplaceFun(Id, MediaContext) of
        {ok, _} ->
            Context1 = z_render:wire([
                    {growl, [{text, ?__("Media item created.", Context)}]},
                    {dialog_close, []}
                    | Actions], upload_feedback(false, undefined, Context)),
            case z_context:get_q(<<"media_metadata_update">>, Context) of
                <<"1">> ->
                    z_render:add_script([
                        "setTimeout(() => window.z_admin_edit_version?.expectChange(",
                        z_json:encode(Id), "), 0);"
                    ], Context1);
                _ -> Context1
            end;
        {error, R} ->
            Text = error_message(R, Context),
            z_render:growl_error(Text, upload_feedback(true, Text, Context))
    end;
handle_media_upload(_Intent, EventProps, Context, InsertFun, _ReplaceFun) ->
    case InsertFun(Context) of
        {ok, MediaId} ->
        % Note: the 'stay' event argument is "converted" to "redirect" here and
        % handled by 'action_admin_dialog_new_rsc:do_new_page_actions/3'
            Stay = z_convert:to_bool(proplists:get_value(stay, EventProps, false)),
            NewEventProps =
                case proplists:is_defined(redirect, EventProps) of
                    true -> EventProps;
                    false -> [ {redirect, not Stay} | EventProps]
                end,
            action_admin_dialog_new_rsc:do_new_page_actions(MediaId, NewEventProps,
                upload_feedback(false, undefined, Context));
        {error, R} ->
            Text = error_message(R, Context),
            z_render:growl_error(Text, upload_feedback(true, Text, Context))
    end.

%% Emit the result in the postback response before its close/redirect actions.
%% The signed submit still owns the upload; client identifiers only route feedback.
upload_feedback(Failed, Error, Context) ->
    case {z_context:get(dialog_upload_form, Context), z_context:get_q(<<"upload_feedback_attempt">>, Context)} of
        {Form, Attempt} when is_binary(Form), is_binary(Attempt), byte_size(Attempt) =< 100 ->
            z_render:wire({publish, [
                {topic, <<"model/fileuploader/event/dialog-complete">>},
                {target, Form},
                {upload_id, Attempt},
                {failed, Failed},
                {error, Error}
            ]}, Context);
        _ ->
            Context
    end.


%% @doc Return a sane upload error message
error_message(eacces, Context) ->
    ?__("You don't have permission to change this media item.", Context);
error_message(file_not_allowed, Context) ->
    ?__("You don't have the proper permissions to upload this type of file.", Context);
error_message(metadata_strip_unavailable, Context) ->
    ?__("This image cannot be uploaded because metadata stripping is required, but no capable media processor is available.", Context);
error_message(metadata_strip_failed, Context) ->
    ?__("Metadata could not be removed safely from this image. The upload has been stopped.", Context);
error_message(metadata_privacy_config, Context) ->
    ?__("The media privacy configuration is invalid. Please contact the site administrator.", Context);
error_message(download_failed, Context) ->
    ?__("Failed to download the file.", Context);
error_message(infected, Context) ->
    ?__("This file is infected with a virus.", Context);
error_message(av_external_links, Context) ->
    ?__("This file contains links to other files or locations.", Context);
error_message(sizelimit, Context) ->
    ?__("This file is too large.", Context);
error_message(R, Context) ->
    ?LOG_WARNING(#{
        text => <<"Unknown file upload error">>,
        in => zotonic_mod_admin,
        result => error,
        reason => R
    }),
    ?__("Error uploading the file.", Context).
