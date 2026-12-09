{% extends "admin_base.tpl" %}

{% block title %}{_ Predicates _}{% endblock %}

{% block bodyclass %}system-content{% endblock %}

{% block content %}
{% include "_admin_system_content_warning.tpl" category_id=`predicate` %}
{% with m.acl.is_admin as editable %}
<div class="admin-header">

    <h2>{_ Predicates _}</h2>

    <p>{_ A predicate denotes traits or aspects of a page and expresses a relationship between two pages.
    The relation is always directed, from the subject to the object.<br/>Predicates are defined in ontologies like <a href="http://sioc-project.org/">SIOC</a>.  On this page you can define the predicates known to Zotonic. _}</p>
</div>

{% if m.acl.insert.predicate %}
<div class="well z-button-row">
    {% button class="btn btn-primary" text=_"Make a new predicate" action={dialog_predicate_new title=""} %}
</div>
{% endif %}

{% with m.predicate.usage as usage %}
<table class="table table-striped do_adminLinkedTable">
    <thead>
        <tr>
            <th width="20%">{_ Title _}</th>
            <th width="20%">{_ Unique name _}</th>
            <th>{_ URI _}</th>
            <th>{_ Usage _}</th>
            <th width="20%">&nbsp;</th>
        </tr>
    </thead>

    <tbody id="predicate-list">
        {% for name,p in m.predicate %}
        <tr id="{{ #li.name }}" data-href="{% url admin_edit_rsc id=p.id %}" data-id="{{ p.id }}">
            <td>{{ p.title|default:"&nbsp;" }}</td>
            <td>{{ p.name|default:"&nbsp;" }}</td>
            <td>{{ p.uri|default:"&nbsp;" }}</td>
            <td>
                {% if usage[p.id] == true %}
                    <span class="label label-success"><span aria-hidden="true">&#10003;</span> {_ In use _}</span>
                {% elseif usage[p.id] == false %}
                    <span class="label label-default"><span aria-hidden="true">&times;</span> {_ No connections _}</span>
                {% else %}
                    &mdash;
                {% endif %}
            </td>
            <td>
                <div class="pull-right buttons">
                    {% if m.acl.is_allowed.delete[p.id] %}
                        {% button class="btn btn-default btn-xs" disabled=p.id.is_protected text=_"delete" action={dialog_delete_rsc id=p.id} %}
                    {% endif %}
                    {% if m.acl.is_allowed.update[p.id] %}
                        <a href="{% url admin_edit_rsc id=p.id %}" class="btn btn-default btn-xs">{_ edit _}</a>
                    {% endif %}
                </div>
                {{ p.reversed|yesno:"reversed,&nbsp;" }}
            </td>
        </tr>
        {% empty %}
        <tr>
            <td colspan="5">{_ No predicates found. _}</td>
        </tr>
        {% endfor %}
    </tbody>

</table>
<p class="help-block">{_ Predicates without connections may still be used in templates or code. _}</p>
{% endwith %}
{% endwith %}

{% javascript %}
    cotonic.broker.subscribe("bridge/origin/model/rsc/event/+id/delete", function(msg, bindings) {
        let id = bindings.id.replace(/[^0-9]/g, '');
        $('#predicate-list tr[data-id='+id+']').remove();
    });
{% endjavascript %}

{% endblock %}


