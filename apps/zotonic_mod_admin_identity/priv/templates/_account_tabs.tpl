{# Render the same declarations for navigation, panels and signed lazy loads. #}
{% include "_account_tab_item.tpl" name="overview" label=_"Overview"
    panel_template="_account_overview.tpl" tab_url=overview_url|default:({admin_user_account id=id}|url) %}
{% include "_account_tab_item.tpl" name="security" label=_"Sign-in & recovery"
    panel_template="_account_security.tpl" tab_url=security_url %}

{% all include "_account_tab.tpl" id=id tab=tab part=part %}

{% if m.acl.is_admin or id == m.acl.user %}
    {% include "_account_tab_item.tpl" name="sessions" label=_"Sessions"
        panel_template="_account_sessions.tpl" tab_url=sessions_url %}
{% endif %}
{% if m.acl.is_admin and not is_site_account %}
    {% include "_account_tab_item.tpl" name="identities" label=_"Identities"
        panel_template="_admin_account_identities.tpl" %}
{% endif %}
