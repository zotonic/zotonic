{# A session can change between the page request and the visibility postback. #}
{% if dashboard_user == m.acl.user and m.acl.user and m.acl.use.mod_admin %}
    {% include panel.template panel=panel %}
{% endif %}
