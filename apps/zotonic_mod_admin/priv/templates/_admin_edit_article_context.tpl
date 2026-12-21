<div class="edit-article-context">
    {% live element="span" template="_admin_edit_thumbnail.tpl" id=id
        topic={object id=id predicate=`depiction`}
        topic=["bridge", "origin", "model", "media", "event", id, "update"]
    %}
    {% include "_admin_authoritative_info.tpl" %}
    {% live element="span" template="_admin_edit_parent_collections.tpl" topic={subject id=id predicate="haspart"} id=id %}
</div>
