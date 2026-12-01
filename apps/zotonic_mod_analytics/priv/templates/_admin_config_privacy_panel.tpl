{% if m.acl.is_admin_editable %}
<div class="widget"><div class="widget-header">{_ Analytics _}</div><div class="widget-content">
    <p>{_ Review which measurements collect information and their retention limits. _}</p>
    <p><a href="{% url admin_analytics_config %}">{_ Analytics configuration _}</a></p>
</div></div>
{% endif %}
