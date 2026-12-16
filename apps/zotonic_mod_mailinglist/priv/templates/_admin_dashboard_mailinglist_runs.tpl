{% with m.mailinglist_run.recent[panel.pagelen|default:5] as runs %}
{% if runs or not panel.hide_empty %}
{% compose "admin_widget_dashboard.tpl" %}
{% block widget_headline %}
    {_ Recent mailings _}
    <a class="btn btn-default btn-xs pull-right" href="{% url admin_mailings %}">{_ All mailings _}</a>
{% endblock %}

{% block widget_content %}
<table class="table">
    <thead><tr><th>{_ Mailing _}</th><th>{_ Status and progress _}</th></tr></thead>
    <tbody>
        {% for run in runs %}
            <tr>
                <td>
                    <a href="{% url admin_mailing_run run_id=run.id %}">{{ m.rsc[run.page_id].title|default:_"Untitled" }}</a>
                    {% if run.is_test %}<span class="label label-info">{_ Test email _}</span>{% endif %}
                    <br>{{ m.rsc[run.mailinglist_id].title }}
                    <br><small>{{ run.created|date:"Y-m-d H:i" }} ·
                        {% if run.language %}
                            {{ m.translation.language_list_configured[run.language].name|default:run.language|escape }}
                        {% else %}
                            {_ Recipient preference _}
                        {% endif %}
                    </small>
                </td>
                <td>
                    <a href="{% url admin_mailing_run run_id=run.id %}">
                        {% include "_mailing_run_status.tpl" status=run.status type=run.type due=run.due %}
                    </a>
                    {% if run.status == "scheduled" and run.type == "date" %}
                        <br>{{ run.due|date:"Y-m-d H:i" }}
                    {% endif %}
                    {% include "_mailing_run_counts.tpl" stats=run.stats %}
                </td>
            </tr>
        {% empty %}
            <tr>
                <td colspan="2">
                    <span class="text-muted">{_ No mailings yet. Send a mailing from a page’s edit screen to see its progress here. _}</span>
                </td>
            </tr>
        {% endfor %}
    </tbody>
</table>
{% endblock %}
{% endcompose %}
{% endif %}
{% endwith %}
