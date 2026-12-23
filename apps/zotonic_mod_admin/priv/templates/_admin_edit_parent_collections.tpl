{% with id.s.haspart|is_visible|is_a:"collection" as parents %}
    {% if parents %}
        <span class="admin-parent-collections">
            {% trans "Part of collection:" "Part of collections:" n=parents|length %}
            {% with parents[1] as parent %}
                <a href="{% url admin_edit_rsc id=parent.id %}">{{ parent.title|default:parent.short_title }}</a>
            {% endwith %}
            {% if parents|length > 1 %}
                <span class="btn-group">
                    <button class="btn btn-default btn-xs dropdown-toggle" type="button" data-toggle="dropdown" aria-expanded="false">
                        +{{ parents|length-1 }} <b class="caret"></b>
                    </button>
                    <ul class="dropdown-menu">
                        {% for parent in parents %}
                            {% if not forloop.first %}
                                <li><a href="{% url admin_edit_rsc id=parent.id %}">{{ parent.title|default:parent.short_title }}</a></li>
                            {% endif %}
                        {% endfor %}
                    </ul>
                </span>
            {% endif %}
        </span>
    {% endif %}
{% endwith %}
