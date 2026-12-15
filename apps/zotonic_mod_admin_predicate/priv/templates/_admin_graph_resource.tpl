<details {% if q.show_details %}open{% endif %}>
    <summary class="graph-active-resource-header">
        {_ Selected page _}
    </summary>
    <div class="graph-active-resource-detail">
        {% with m.rsc[q.id].id as id %}
            {% if id.is_visible %}
                <h4>{{ id.title|default:id.short_title|default:_"Untitled"|truncate:80 }}</h4>
                <div class="graph-resource-meta">
                    {{ id.category_id.title }}
                    {% if id.creator_id %}
                        &middot; {% include "_name.tpl" id=id.creator_id %}
                    {% endif %}
                </div>

                <div class="graph-resource-actions">
                    <a href="{% url admin_edges_graph id=id %}" class="btn btn-sm">
                        <svg width="15" height="15" viewBox="0 0 20 20" fill="none" stroke="currentColor" stroke-width="1.8" aria-hidden="true">
                            <path d="M6 9L13 5M6 11L13 15"/>
                            <circle cx="4" cy="10" r="2.5"/>
                            <circle cx="15.5" cy="4" r="2.5"/>
                            <circle cx="15.5" cy="16" r="2.5"/>
                        </svg>
                        {_ Graph _}
                    </a>
                    <a href="{% url admin_edit_rsc id=id %}" target="admin-edit" class="btn btn-default btn-sm">
                        <span class="glyphicon glyphicon-pencil" aria-hidden="true"></span>
                        {_ Edit _}
                    </a>
                    <a href="{{ id.page_url }}" target="admin-view" class="btn btn-default btn-sm">
                        <span class="glyphicon glyphicon-new-window" aria-hidden="true"></span>
                        {_ View _}
                    </a>
                </div>

                {% if id.depiction as depiction %}
                    <div class="graph-resource-media">
                        {% media depiction mediaclass="admin-media" %}
                    </div>
                {% endif %}

                {% if id|summary as summary %}
                    <p class="graph-resource-summary">{{ summary }}</p>
                {% endif %}

                {% if q.path_nodes|length > 1 %}
                    <h5>{_ Path _}</h5>
                    <ol class="graph-active-resource-path">
                        {% for pid in q.path_nodes|reversed %}
                            {% with m.rsc[pid].id as page_id %}
                                <li>
                                    <a href="{% url admin_edit_rsc id=page_id %}" target="admin-edit">
                                        {{ page_id.title|default:page_id.short_title|default:_"Untitled"|truncate:80 }}
                                        <span class="fa fa-external-link" aria-hidden="true"></span>
                                    </a>
                                </li>
                            {% endwith %}
                        {% endfor %}
                    </ol>
                {% endif %}
            {% else %}
                <p>{_ No such page or page not visible. _}</p>
            {% endif %}
        {% endwith %}
    </div>
</details>
