{% if not dashboard_registry and m.acl.use.mod_mailinglist %}
    {% include "_admin_dashboard_mailinglist.tpl" %}
{% endif %}
