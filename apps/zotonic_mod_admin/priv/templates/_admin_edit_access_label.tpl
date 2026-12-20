{_ Access control _}
{% if m.acl.anonymous.view[id] %}
    <small class="text-muted" title="{_ Visible to anonymous visitors _}">{_ Public _}</small>
{% endif %}
<b class="caret"></b>
