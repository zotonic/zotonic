{# Recheck both the viewer and the provider's visibility condition on postback. #}
{% if viewer == m.acl.user and viewer and m.admin_identity.can_view_account[id] and m.identity[id].is_user %}
    {% include "_account_tabs.tpl" part="load" id=id tab=tab %}
{% else %}
    <p class="alert alert-warning">{_ Account unavailable. _}</p>
{% endif %}
