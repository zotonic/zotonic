{% extends "admin_widget_dashboard.tpl" %}

{% block widget_class %}{% if panel.hide_empty %}dashboard-pins-hide-empty{% endif %}{% endblock %}
{% block widget_headline %}{_ Pinned pages _}{% endblock %}

{% block widget_content %}
    <div id="admin-pin-lists">
        {% include "_admin_pin_lists.tpl" %}
    </div>
{% endblock %}
