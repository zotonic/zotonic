{% if count > 0 or not panel.hide_empty %}
    {% compose "admin_widget_dashboard.tpl" %}
        {% block widget_headline %}{{ headline|escape }}{% endblock %}
        {% block widget_content %}
            <a class="dashboard-counter" href="{% if edited_by_me %}{% url admin_overview_rsc qedited_by_me=1 %}{% elseif modifier_id %}{% url admin_overview_rsc qmodifier_id=modifier_id %}{% else %}{% url admin_overview_rsc qcat=cat %}{% endif %}">{{ count }}</a>
        {% endblock %}
    {% endcompose %}
{% endif %}
