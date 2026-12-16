{# Keep legacy panel contributions independent of personal visibility settings. #}
{% all include "_admin_dashboard_widgets.tpl" dashboard_registry %}
{# Stack each column independently, retaining the configured reading order on mobile. #}
{% for row in dashboard.rows|default_if_undefined:m.admin_dashboard.rows %}
    {% if row.wide %}
        {% include "_admin_dashboard_panel.tpl" panel=row.wide %}
    {% else %}
        <div class="row">
            {% for column in row.columns|vsplit_in:2 %}
                <div class="col-md-6">
                    {% for panel in column %}
                        {% include "_admin_dashboard_panel.tpl" panel=panel %}
                    {% endfor %}
                </div>
            {% endfor %}
        </div>
    {% endif %}
{% endfor %}
