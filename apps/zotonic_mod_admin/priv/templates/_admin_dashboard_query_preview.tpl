{% with m.admin_dashboard_query.preview[query_id][3] as preview %}
    {% if preview.items %}
        <ul class="list-unstyled">
            {% for page in preview.items %}
                <li>{{ page.title|default:page.short_title|striptags|default:_"Untitled" }}</li>
            {% endfor %}
        </ul>
        {% with m.admin_dashboard_query.preview[query_id].counter as total %}
            <a href="{{ preview.url|escape }}" target="_blank" rel="noopener">
                {_ Show all _}{% if total.count %} ({{ total.count }}){% endif %}
            </a>
        {% endwith %}
    {% elseif preview %}
        <span class="text-muted">{_ No matching pages _}</span>
    {% else %}
        <span class="text-muted">{_ This query is no longer available. _}</span>
    {% endif %}
{% endwith %}
