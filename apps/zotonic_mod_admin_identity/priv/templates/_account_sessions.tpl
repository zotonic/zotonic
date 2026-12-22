{% if id == m.acl.user %}
    {% include "_sessions_overview.tpl" session_user_id=id is_self_service %}
{% elseif m.acl.is_admin %}
    {% include "_sessions_overview.tpl" session_user_id=id is_self_service=false %}
{% endif %}
