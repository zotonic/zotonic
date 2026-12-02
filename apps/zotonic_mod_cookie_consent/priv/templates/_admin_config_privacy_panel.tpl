{% if m.acl.is_admin_editable and m.rsc.cookie_consent.id %}
<div class="widget"><div class="widget-header">{_ Cookie consent _}</div><div class="widget-content">
    <p><a href="{% url admin_edit id=m.rsc.cookie_consent.id %}">{_ Edit cookie consent information _}</a></p>
</div></div>
{% endif %}
