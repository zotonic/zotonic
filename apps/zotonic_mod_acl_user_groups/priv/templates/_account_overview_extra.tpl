<div class="widget">
    <h3 class="widget-header">{_ User groups _}</h3>
    <div class="widget-content">
        <p>{% include "_account_groups.tpl" id=id %}</p>
        {% with id.s.hascollabmanager, id.s.hascollabmember as managers, members %}
            {% if managers or members %}
                <h4>{_ Collaboration groups _}</h4>
                {% for group in managers %}
                    {% if group.is_visible %}<p>{{ group.title }} &mdash; {_ Manager _}</p>{% endif %}
                {% endfor %}
                {% for group in members %}
                    {% if group.is_visible and not group|member:managers %}<p>{{ group.title }} &mdash; {_ Member _}</p>{% endif %}
                {% endfor %}
            {% endif %}
        {% endwith %}
        {% if access_url or not is_site_account %}
            <p><a href="{% if access_url %}{{ access_url|escape }}{% else %}{% url admin_user_account id=id tab="access" %}{% endif %}">{_ View access and groups _}</a></p>
        {% endif %}
    </div>
</div>
