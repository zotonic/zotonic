{% if m.acl.is_admin and not is_site_account %}
    {% include "_account_tab_item.tpl" name="sandbox" label=_"Sandbox" panel_template="_account_sandbox.tpl" %}
{% endif %}
