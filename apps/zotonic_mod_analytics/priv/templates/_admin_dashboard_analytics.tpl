{% with m.analytics.panel[panel.collector_id] as report %}
    {% if report and (report.total > 0 or not panel.hide_empty) %}
        {% compose "admin_widget_dashboard.tpl" %}
            {% block widget_headline %}
                <a class="pull-right btn btn-default btn-xs" href="{% url admin_analytics period="24hours" %}#analytics-recording-{{ panel.collector_id }}">{_ Details _}</a>
                {{ panel.title|escape }}
            {% endblock %}
            {% block widget_content %}
                <div class="dashboard-analytics">
                    <div><strong>{{ report.total }}</strong> {_ events in the last 24 hours _}</div>
                    {% if panel.view != `counter` %}
                        {% include "_admin_analytics_chart_unit.tpl" panel=%{report: report} c=%{event: panel.collector_event} %}
                        {% if report.popular %}
                            {% chart type="horizontal_bar" title=panel.title data=report.chart width=680 height=190 hide_table %}
                        {% else %}
                            {% chart type="line" title=panel.title series=report.chart width=680 height=190 hide_table %}
                        {% endif %}
                        {% if report.guard_comparison %}
                            <small class="text-muted">{% trans "Guard attempts are shown separately and are excluded from the total." msgctxt="traffic guard statistics" %}</small>
                        {% endif %}
                    {% endif %}
                    {% if report.incomplete %}
                        <small class="text-muted">{_ Includes incomplete or unrecorded intervals _}</small>
                    {% endif %}
                </div>
            {% endblock %}
        {% endcompose %}
    {% endif %}
{% endwith %}
