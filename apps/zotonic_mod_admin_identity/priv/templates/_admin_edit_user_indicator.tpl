{# Credentials can be supplied by several identity providers. #}
<span class="edit-user-slot" id="{{ #indicator }}">
    {% live target=#indicator template="_admin_edit_user_indicator_live.tpl" id=id
            topic=["bridge", "origin", "model", "identity", "event", id, "#"] %}
</span>
