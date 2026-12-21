{# The person and institution templates already include this panel, even before an account exists. #}
{% if not id.is_a.person and not id.is_a.institution and m.identity[id].is_user %}
    {% include "_admin_edit_sidebar_identity.tpl" %}
{% endif %}
