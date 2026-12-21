{% extends "admin_edit_widget_std.tpl" %}

{# Widget for editing connections between rscs #}

{% block widget_title %}
{_ Page connections _}
<div class="widget-header-tools">
    <a href="#" class="z-btn-help do_dialog" data-dialog="{{
            %{
                title: _"Page connections",
                text: _"This page is able to connect to others. For example you can connect it to an actor or a brand."
            }|escape
        }}" title="{_ Need more help? _}"></a>
</div>
{% endblock %}

{% block widget_show_minimized %}false{% endblock %}
{% block widget_id %}sidebar-connections{% endblock %}

{% block widget_content %}

{% with m.admin.connect_predicates.outgoing[id] as allowed_predicates %}
{% if not hide_all_connections %}
    <div class="form-group">
        {% if m.modules.active.mod_admin_predicate %}
            <a class="btn btn-default btn-sm" href="{% url admin_edges qhassubject=id %}">
                ○→ {_ View all connections _}
            </a>
        {% endif %}
        {% if editor_shortcuts %}
            {% if id.is_a.collection %}
                <button type="button" class="btn btn-default btn-sm" hidden data-edit-jump="edit-contains">
                    {{ m.rsc.haspart.title }}
                    {% live element="span" template="_admin_edit_predicate_count.tpl" topic={object id=id predicate=`haspart`} id=id predicate=`haspart` %}
                </button>
            {% endif %}
            <button type="button" class="btn btn-default btn-sm" hidden data-edit-jump="edit-depiction">
                {_ Attached media _}
                {% live element="span" template="_admin_edit_predicate_count.tpl" topic={object id=id predicate=`depiction`} id=id predicate=`depiction` %}
            </button>
        {% endif %}
        {% if allowed_predicates %}
            <button id="{{ #connect_object }}" type="button" class="btn btn-default btn-sm">
                + {_ Add connection _}
            </button>
            {% wire id=#connect_object
                action={dialog_open
                    template="_action_dialog_connect_select_predicate.tpl"
                    title=_"Add a connection"
                    subject_id=id
                    center=0
                    width="large"
                }
            %}
        {% endif %}
    </div>
{% endif %}

<div id="unlink-undo-message"></div>

{# Existing edges stay visible even when the predicate no longer allows new edges. #}
{% with id.op as present %}
    {% if editor_shortcuts and (not predicate_ids or m.rsc.depiction.id|member:predicate_ids)
        and (m.rsc.depiction.id|member:allowed_predicates or `depiction`|member:present)
        and m.rsc.depiction.is_visible and not m.rsc.depiction.is_connections_hide %}
        <div class="edit-relation">
            <h4>{_ Attached media _}</h4>
            {% include "_admin_edit_connection_list.tpl" predicate=`depiction` %}
        </div>
    {% endif %}
    {% for name in m.predicate|make_list|element:1|sort:`title` %}
        {% if name != "depiction" and not (id.is_a.collection and name == "haspart")
            and (not predicate_ids or name.id|member:predicate_ids)
            and (name.id|member:allowed_predicates or name|as_atom|member:present)
            and not name.is_connections_hide %}
            {% if editor_shortcuts %}<div class="edit-relation">{% endif %}
                <h4>{{ name.title }}</h4>
                {% include "_admin_edit_connection_list.tpl" predicate=name|as_atom %}
            {% if editor_shortcuts %}</div>{% else %}<hr>{% endif %}
        {% endif %}
    {% endfor %}
{% endwith %}
{% endwith %}

{% endblock %}
