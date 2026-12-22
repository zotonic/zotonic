{% extends "admin_base.tpl" %}

{% block title %}{_ Account _}{% endblock %}

{% block head_extra %}{% lib "css/admin-account.css" %}{% endblock %}

{% block content %}
    {% with m.rsc[q.id].id as id %}
        {% if id and m.admin_identity.can_view_account[id] and m.identity[id].is_user %}
            <div class="admin-header">
                <h2>
                    <span class="text-muted">{_ Account _} &mdash;</span> {{ id.title }} <small>#{{ id }}</small>
                    {% if id.is_editable %}
                        <a class="btn btn-default btn-xs" href="{% url admin_edit_rsc id=id %}">{_ Edit page _}</a>
                    {% endif %}
                    {% if m.acl.is_admin and id != 1 and id != m.acl.user and not m.acl.is_read_only %}
                        {% button class="btn btn-default btn-xs"
                                  action={confirm
                                      text=_"Click OK to log on as this user. You will be redirected to the home page if this user has no rights to access the admin system."
                                      postback={switch_user id=id}
                                      delegate=`mod_admin_identity`}
                                  text=_"Log on as this user" %}
                    {% endif %}
                </h2>
            </div>
            {% include "_account.tpl" id=id tab=q.tab %}
        {% else %}
            <div class="alert alert-warning">{_ Account unavailable. _}</div>
        {% endif %}
    {% endwith %}
{% endblock %}
