{% with m.identity[id].user_info as info %}
    {% if info.username %}<p>{_ Username _} <strong>{{ info.username|escape }}</strong></p>{% endif %}
    {% if info.visited %}<p>{_ Last logon _} {{ info.visited|date:_"Y-m-d H:i" }}</p>{% endif %}
{% endwith %}
{% for service in m.admin_identity.connections[id] %}<p>{_ Connected via _} {{ service.name|escape }}</p>{% endfor %}
{% all include "_account_summary_extra.tpl" id=id %}
