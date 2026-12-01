{% if m.acl.is_admin_editable %}
<div class="widget"><div class="widget-header">{_ Access to personal information _}</div><div class="widget-content">
    <p>{_ Resource privacy and access rules determine who can read personal information. _}</p>
    <p><a href="{% url admin_acl_rules_rsc %}">{_ Review access control rules _}</a></p>
</div></div>
{% endif %}
