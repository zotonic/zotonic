{% extends "admin_base.tpl" %}

{% block title %}{_ Users _}{% endblock %}

{% block content %}
    {% with m.acl.is_allowed.use.mod_admin_identity as is_users_editable %}

    <div class="admin-header">
        <h2>
            {% if q.qs %}
                {_ Users _} {_ matching _} “{{ q.qs|escape }}”
            {% else %}
                {_ Users Overview _}
            {% endif %}
        </h2>
        <p>
            {_ Every page/person can be made into a user on the edit page. The difference between a user and a normal page is only that the former has logon credentials attached to its page record. _}
        </p>
    </div>

    {% if is_users_editable %}
        <div class="well z-button-row">
            {% button class="btn btn-primary" text=_"Make a new user" action={dialog_user_add on_success={reload}} %}
        </div>
    {% else %}
        <div class="alert alert-info">{_ You need to be an administrator to add users. _}</div>
    {% endif %}

    {% with m.acl.user as me %}

        <form method="GET" id="admin-users-filter" class="admin-filter-bar" action="{% url admin_user %}">
            <div class="admin-filter-bar__search">
                <label for="admin-users-search" class="sr-only">{_ Search users _}</label>
                <input id="admin-users-search" type="search" name="qs" class="form-control"
                       value="{{ q.qs|escape }}" placeholder="{_ Name or username _}">
                <button type="submit" class="btn btn-default">{_ Search _}</button>
            </div>
            <label class="admin-filter-bar__checkbox">
                <input type="checkbox" name="persons" value="1" {% if q.persons %}checked="checked"{% endif %}>
                {_ Also show persons without user account _}
            </label>

            {% all include "_admin_user_group_filter.tpl" %}

            <div class="admin-filter-bar__sort">
                <label for="admin-users-sort">{_ Sort by _}</label>
                <select id="admin-users-sort" name="qsort" class="form-control">
                    <option value="">{_ Default order _}</option>
                    {% for value, label in [
                        ["title", _"Display name (A–Z)"],
                        ["-title", _"Display name (Z–A)"],
                        ["-created", _"Newest accounts first"],
                        ["created", _"Oldest accounts first"],
                        ["-modified", _"Recently modified first"],
                        ["modified", _"Least recently modified first"]
                    ] %}
                        <option value="{{ value }}" {% if q.qsort == value %}selected{% endif %}>{{ label }}</option>
                    {% endfor %}
                </select>
            </div>

            {% javascript %}
                document.getElementById('admin-users-filter').addEventListener('change', function(event) {
                    if (event.target.matches('select, input[type="checkbox"]')) {
                        this.requestSubmit();
                    }
                });
            {% endjavascript %}
        </form>

        {% with m.search.paged[{users text=q.qs page=q.page users_only=not(q.persons) sort=q.qsort user_group=q.user_group}] as result %}

            <table class="table table-striped do_adminLinkedTable">
                <thead>
                    <tr>
                        <th width="20%">{_ Display name _}</th>
                        <th width="20%">{_ Username _}</th>
                        <th></th>
                        {% all include "_admin_user_group_header.tpl" %}
                        <th>{_ Last logon _}</th>
                        <th>{_ Created on _}</th>
                        <th>{_ Modified on _}</th>
                        <th></th>
                    </tr>
                </thead>

                <tbody>
                    {% for id in result %}
                    {% with m.identity[id].user_info as user_info %}
                        <tr id="{{ #tr.id }}" data-href="javascript:;" {% if not id.is_published %}class="unpublished"{% endif %}>
                            <td>{{ m.rsc[id].title|striptags }}</td>
                            <td>
                                {% if not user_info.username %}
                                    &mdash;
                                {% else %}
                                    {{ user_info.username|escape }}
                                    {% if id == me %}  <strong>{_ (that's you) _}</strong>{% endif %}
                                {% endif %}
                            </td>
                            <td>{% all include "_admin_user_info.tpl" id=id %}</td>
                            {% all include "_admin_user_group_cell.tpl" id=id %}
                            <td>{{ user_info.visited|date:_"d M Y, H:i" }}</td>
                            <td>{{ id.created|date:_"d M Y, H:i" }}</td>
                            <td>{{ id.modified|date:_"d M Y, H:i" }}</td>
                            <td>
                                <div class="pull-right buttons">
                                    {% if user_info.username or m.identity[id].is_user %}
                                        {% if m.admin_identity.can_view_account[id] %}
                                            <a href="{% url admin_user_account id=id %}" class="btn btn-default btn-xs">{_ Manage account _}</a>
                                        {% endif %}
                                    {% elseif is_users_editable and id != 1 and id.is_editable %}
                                        {% button class="btn btn-default btn-xs"
                                                  action={dialog_set_username_password id=id}
                                                  text=_"Create account…"
                                        %}
                                    {% endif %}
                                    <a href="{% url admin_edit_rsc id=id %}" class="btn btn-default btn-xs">{_ edit _}</a>
                                </div>
                            </td>
                        </tr>
                        {% wire id=#tr.id|append:" td:not(:last-child)" action={dialog_edit_basics id=id target=undefined} %}
                    {% endwith %}
                    {% empty %}
                        <tr>
                            <td colspan="{% if m.modules.active.mod_acl_user_groups %}8{% else %}7{% endif %}">
                                {_ No users found. _}
                            </td>
                        </tr>
                    {% endfor %}
                </tbody>
            </table>

            {% pager result=result dispatch="admin_user" qargs hide_single_page %}

        {% endwith %}
    {% endwith %}

{% endwith %}
{% all include "_admin_authentication_maintenance.tpl" %}
{% endblock %}
