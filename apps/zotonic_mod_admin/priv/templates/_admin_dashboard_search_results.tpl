{% if preview.items or preview.count > 0 or not preview or not panel.hide_empty %}
{% compose "admin_widget_dashboard.tpl" %}
    {% block widget_headline %}
        <span class="pull-right">
            {% if preview.url %}
                <a class="btn btn-default btn-xs" href="{{ preview.url|escape }}">{_ show all _}</a>
            {% endif %}
            {% if panel.search_id and not m.acl.is_read_only %}
                {% button class="btn btn-link btn-xs" text=_"Delete search"
                    action={confirm
                        text=_"Delete this saved search from your dashboard? The pages will be kept."
                        is_danger
                        ok=_"Delete"
                        postback={dashboard_search_delete id=panel.search_id}
                        delegate=`mod_admin`
                    }
                %}
            {% endif %}
        </span>
        {{ panel.title|escape }}
    {% endblock %}
    {% block widget_content %}
        {% if preview and panel.view == `counter` %}
            <a class="dashboard-counter" href="{{ preview.url|escape }}">{{ preview.count }}</a>
        {% elseif preview.items and (panel.view == `compact` or panel.view == `thumbnails`) %}
            {% include "_admin_dashboard_results.tpl" pages=preview.items %}
        {% elseif preview %}
            <table class="table">
                <tbody>
                    {% for page in preview.items %}
                        <tr>
                            <td><a href="{% url admin_edit_rsc id=page %}">{{ page.title|default:page.short_title|striptags|default:_"Untitled" }}</a></td>
                            <td>{{ page.category_id.short_title|default:page.category_id.title }}</td>
                        </tr>
                    {% empty %}
                        <tr><td class="text-muted">{_ No matching pages _}</td></tr>
                    {% endfor %}
                </tbody>
            </table>
        {% else %}
            <div class="widget-content text-muted">{_ This search is no longer available. _}</div>
        {% endif %}
    {% endblock %}
{% endcompose %}
{% endif %}
