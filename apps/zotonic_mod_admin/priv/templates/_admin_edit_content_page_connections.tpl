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

{% if not hide_all_connections %}
    <div class="form-group">
        {% if m.modules.active.mod_admin_predicate %}
            <a class="btn btn-default btn-sm" href="{% url admin_edges qhassubject=id %}">
                ○→ {_ View all connections _}
            </a>
        {% endif %}
        {% if editor_shortcuts %}
            {% if id.is_a.collection %}
                <button type="button" class="btn btn-default btn-sm" hidden data-edit-jump="edit-contains">{{ m.rsc.haspart.title }}</button>
            {% endif %}
            <button type="button" class="btn btn-default btn-sm" hidden data-edit-jump="edit-depiction">{_ Attached media _}</button>
        {% endif %}
        {% if m.acl.is_allowed.link[id] %}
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

{% with predicate_ids|default:id.predicates_edit as pred_shown %}
    {% for name, p in m.predicate %}
        {% if p.id|member:pred_shown and not p.id.is_connections_hide and not (id.is_a.collection and name == "haspart") %}
           {% ifnotequal name "depiction" %}
               <h4>{{ p.title }}</h4>

                {% include "_admin_edit_connection_list.tpl" predicate=name|as_atom %}

                <hr>
            {% endifnotequal %}
        {% endif %}
    {% endfor %}
{% endwith %}

{% endblock %}
