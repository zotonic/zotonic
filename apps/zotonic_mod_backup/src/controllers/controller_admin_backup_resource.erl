%% @doc Download the saved properties of one editable page as JSON.
%% A backup keeps local references and ignores configurable export columns.
-module(controller_admin_backup_resource).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "content_editor", "controller", "backup_and_restore", "resource", "export", "json"
    ]
}).
-moduledoc("
Downloads a single page as `backup-<id>.json`. You must have permission to edit the page.

Save your changes, then choose **Download backup file** in the **Backup & Restore**
panel on the edit page. Use **Restore backup** to reload the saved properties later.

The file includes the resource properties and category hierarchy. It preserves local
references and ignores configured export columns. Unsaved changes, connections and
media files are excluded.

To generate the download URL in a template, use `{% url admin_backup_resource id=id %}`.
").

-export([service_available/1, is_authorized/1, content_types_provided/1, process/4]).

service_available(Context) ->
    {true, z_context:set_nocache_headers(z_context:set_noindex_header(Context))}.

is_authorized(Context) ->
    Id = m_rsc:rid(z_context:get_q(<<"id">>, Context), Context),
    {is_integer(Id) andalso z_acl:rsc_editable(Id, Context), z_context:set(backup_id, Id, Context)}.

content_types_provided(Context) ->
    {[{<<"application">>, <<"json">>, []}], Context}.

process(_Method, _AcceptedCT, _ProvidedCT, Context) ->
    Id = z_context:get(backup_id, Context),
    case m_rsc:get(Id, Context) of
        undefined ->
            {{halt, 404}, Context};
        Props ->
            Data = z_json:encode(#{
                <<"zotonic_backup">> => 1,
                <<"categories">> => lists:reverse(m_rsc:is_a(Id, Context)),
                <<"resource">> => Props
            }),
            Disposition = <<"attachment; filename=backup-", (integer_to_binary(Id))/binary, ".json">>,
            {Data, z_context:set_resp_header(<<"content-disposition">>, Disposition, Context)}
    end.
