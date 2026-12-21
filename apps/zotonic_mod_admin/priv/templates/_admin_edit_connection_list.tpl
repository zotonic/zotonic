{% with predicate.id|member:(allowed_predicates|default:m.admin.connect_predicates.outgoing[id]) as can_add %}
{# Keep upload feedback outside the live list: edge updates must not interrupt a batch. #}
<div id="{{ #connection_upload }}"
     {% if id.is_editable and can_add and m.modules.active.mod_fileuploader %}
         data-fileuploader="{{ %{ subject_id: id.id, predicate: predicate, content_group_id: id.content_group_id.id }|escape }}"
         {% if id.is_a.collection and predicate == `haspart` %}data-fileuploader-folders{% endif %}
     {% endif %}>
    {% if id.is_editable and can_add and m.modules.active.mod_fileuploader %}
        {% if id.is_a.collection and predicate == `haspart` %}
            {% with_msgctxt "media management" %}
            <p class="help-block fileuploader-drag-help">{_ Drag files or folders here to upload and add them to this collection. _}</p>
            {% endwith_msgctxt %}
        {% endif %}
        <p class="fileuploader-status" role="status" aria-live="polite"></p>
    {% endif %}
    {% live template="_admin_edit_content_page_connections_list.tpl"
        topic={object id=id predicate=predicate}
        id=id predicate=predicate detailed=detailed can_add=can_add
        button_label=button_label button_class=button_class
        dialog_title_add=dialog_title_add callback=callback action=action
        nocatselect=nocatselect content_group=content_group
        unlink_action=unlink_action undo_message_id=undo_message_id|default:"unlink-undo-message"
        list_id=list_id tabs_enabled=tabs_enabled
    %}
</div>
{% endwith %}
