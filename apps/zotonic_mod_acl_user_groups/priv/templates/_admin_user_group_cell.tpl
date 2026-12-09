<td>
    {% with id.o.hasusergroup as groups %}
        {% if id == 1 %}
            {% with m.rsc.acl_user_group_managers.id as manager %}
                {% if manager.is_visible and not manager|member:groups %}<span class="label label-default">{{ manager.title }}</span>{% endif %}
            {% endwith %}
        {% endif %}
        {% for group in groups %}
            {% if group.is_visible %}<span class="label label-default">{{ group.title }}</span>{% endif %}
        {% empty %}
            {% if id != 1 and m.identity[id].is_user %}
                {% with m.rsc.acl_user_group_members.id as members %}
                    {% if members.is_visible %}<span class="label label-default">{{ members.title }}</span>{% endif %}
                {% endwith %}
            {% endif %}
        {% endfor %}
    {% endwith %}
</td>
