{% for match in matches %}
    <div class="dashboard-query-match">
        <button class="btn btn-default btn-sm pull-right" type="button"
                data-add-query="{{ match.id|escape }}" data-add="{_ Add _}" data-show="{_ Show _}"
                data-added="{_ Added _}">{_ Add _}</button>
        <strong>{{ match.title|escape }}</strong>
        {% with match.query_id as id %}
            <div class="text-muted">
                <small>
                    {% if match.admin_query %}{% trans "Admin query" msgctxt="saved query" %}{% else %}{_ Query _}{% endif %} · #{{ id }}
                    {% if not id.is_published %} · {_ Unpublished _}{% endif %}
                </small>
            </div>
            <div id="{{ #preview.id }}">
                {% button class="btn btn-link btn-xs" type="button" text=_"Preview results"
                    action={update target=#preview.id template="_admin_dashboard_query_preview.tpl" query_id=id} %}
            </div>
        {% endwith %}
        <template>{% include "_admin_dashboard_panel_row.tpl" panel=match %}</template>
    </div>
{% empty %}
    <div class="dashboard-query-match">{_ No matching queries. Try another title or ID. _}</div>
{% endfor %}
