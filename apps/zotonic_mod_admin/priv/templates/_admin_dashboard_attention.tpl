{% with m.admin_attention.groups as groups %}
    {% if groups %}
        {% compose "admin_widget_dashboard.tpl" %}
            {% block widget_headline %}{_ Needs attention _}{% endblock %}
            {% block widget_content %}
                {% for group, items in groups %}
                    <section class="dashboard-attention">
                        <h3>
                            {% if group == `failed` %}
                                <span class="fa fa-exclamation-triangle text-danger" aria-hidden="true"></span>
                                {_ Problems _}
                            {% elseif group == `schedule` %}
                                <span class="fa fa-calendar" aria-hidden="true"></span>
                                {_ Publication schedule _}
                            {% else %}
                                <span class="fa fa-pencil" aria-hidden="true"></span>
                                {% trans "To review" msgctxt="content review" %}
                            {% endif %}
                        </h3>
                        {% for item in items %}
                            <a href="{{ item.url|escape }}">
                                <span>{{ item.title|escape }}</span>
                                <strong>{{ item.count }}</strong>
                                <span class="fa fa-chevron-right" aria-hidden="true"></span>
                            </a>
                        {% endfor %}
                    </section>
                {% endfor %}
            {% endblock %}
        {% endcompose %}
    {% endif %}
{% endwith %}
