%% Copyright 2026 Marc Worrell. SPDX-License-Identifier: Apache-2.0
-module(mod_media_text).
-mod_title("Document text").
-mod_description("Extract PDF and Office text with Xberg for search indexing.").
-mod_depends([base]).
-moduledoc("Extract uploaded PDF and Office text asynchronously. Enable mod_media_text\non the content site and install Xberg locally or on its media runners. The first\n30 KiB of UTF-8 text is stored in medium.media_text and included in pivot block C.\nSee doc/guides/media-text.md for installation, limits and existing-file processing.").
-include_lib("zotonic_core/include/zotonic.hrl").
-export([observe_media_upload_props/3, observe_media_update_done/2, event/2]).

event(#postback{message = {extract_all, _Args}}, Context) ->
    case m_media_text:reindex_all(Context) of
        ok ->
            z_render:growl(?__("Document text extraction has been queued. Follow progress on the Status page.", Context), Context);
        {error, eacces} ->
            z_render:growl_error(?__("You do not have permission to perform this action.", Context), Context);
        {error, Reason} ->
            ?LOG_ERROR(#{text => <<"Could not queue document text extraction">>,
                in => zotonic_mod_media_text, result => error, reason => Reason}),
            z_render:growl_error(?__("Could not queue document text extraction. Check the logs.", Context), Context)
    end.

%% Never trust derived text supplied by an upload/import or copied from an old file.
observe_media_upload_props(#media_upload_props{}, Medium, _Context) ->
    maps:remove(<<"media_text">>, Medium).

observe_media_update_done(#media_update_done{action = delete, id = Id}, Context) ->
    z_pivot_rsc:insert_queue(Id, Context);
observe_media_update_done(#media_update_done{id = Id, pre_props = Before, post_props = After}, Context) ->
    case m_media_text:identity(Before) =:= m_media_text:identity(After) of
        true -> ok;
        false ->
            z_pivot_rsc:insert_queue(Id, Context),
            m_media_text:enqueue(Id, After, Context)
    end.
