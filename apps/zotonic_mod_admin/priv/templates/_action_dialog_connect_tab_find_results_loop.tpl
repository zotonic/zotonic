{% if result|length %}
    {% with predicate|as_atom as predicate %}
        <div class="row">
        {% for id in result %}
            {% with subject_id|default:id, object_id|default:id as s, o %}
                {% with intent == "connect" and id.is_visible and m.edge.id[s][predicate][o] as connected %}
                    {% if id.is_visible and (intent != "connect"
                        or (connected and m.admin.can_disconnect[s][predicate][o])
                        or (not connected and m.acl.is_allowed.link[s][predicate][o])) %}
                        {% catinclude "_action_dialog_connect_tab_find_results_item.tpl" id
                            predicate=predicate
                            subject_id=subject_id
                            object_id=object_id
                            is_connected=connected|default:is_connected
                        %}
                    {% endif %}
                {% endwith %}
            {% endwith %}
        {% endfor %}
        </div>
    {% endwith %}
{% else %}
    {_ No pages found. _}
{% endif %}
