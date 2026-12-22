{% if m.acl_account.memberships[id] as access %}
    <div class="row" id="account-access">
        <div class="col-md-6">
            <section class="widget">
                <h3 class="widget-header">
                    {% if m.acl.use.mod_acl_user_groups and not is_site_account %}
                        <a class="pull-right btn btn-default btn-xs" href="{% url admin_acl_rules_rsc %}">{_ Access control rules _}</a>
                    {% endif %}
                    {_ User groups _}
                </h3>
                <div class="widget-content">
                    <table class="table table-condensed">
                        <thead>
                            <tr><th>{_ Group _}</th><th>{_ Membership _}</th></tr>
                        </thead>
                        <tbody>
                            {% for row in access.direct %}
                                <tr data-direct="{{ row.id }}">
                                    <td>{{ row.id.title }}</td>
                                    <td>{_ Direct _}</td>
                                </tr>
                            {% endfor %}
                            {% for group in access.automatic %}
                                <tr data-automatic="{{ group }}"><td>{{ group.title }}</td><td class="text-muted">{_ Automatic _}</td></tr>
                            {% endfor %}
                            {% for group in access.inherited %}
                                <tr data-inherited="{{ group }}"><td>{{ group.title }}</td><td class="text-muted">{_ Inherited _}</td></tr>
                            {% endfor %}
                            {% if not access.direct and not access.automatic and not access.inherited %}
                                <tr><td colspan="2" class="text-muted">{_ No visible groups. _}</td></tr>
                            {% endif %}
                        </tbody>
                    </table>
                    {% if access.available or access.removable %}
                        {% button class="btn btn-default account-set-groups" text=_"Set user groups…"
                            action={dialog_open title=_"Set user groups" template="_dialog_account_groups.tpl" id=id} %}
                    {% endif %}
                </div>
            </section>
        </div>
        <div class="col-md-6">
            <section class="widget">
                <h3 class="widget-header">{_ Collaboration groups _}</h3>
                <div class="widget-content">
                    {% if access.collabs %}
                        <table class="table table-condensed">
                            <thead><tr><th>{_ Group _}</th><th>{_ Role _}</th><th></th></tr></thead>
                            <tbody>
                                {% for row in access.collabs %}
                                    <tr data-collab="{{ row.id }}" data-role="{{ row.role }}">
                                        <td>{{ row.id.title }}</td>
                                        <td>
                                            {% if row.role == 'none' %}{_ Automatic _}
                                            {% elseif row.role == 'member' %}{_ Member _}
                                            {% elseif row.role == 'both' %}{_ Manager and member _}
                                            {% else %}{_ Manager _}{% endif %}
                                        </td>
                                        <td class="text-right">
                                            {% if row.promote %}
                                                {% button class="btn btn-default btn-xs account-promote" text=_"Make manager"
                                                    postback={account_membership id=id group=row.id from=row.role to=`manager`} delegate=`mod_acl_user_groups` %}
                                            {% endif %}
                                            {% if row.demote %}
                                                {% button class="btn btn-default btn-xs account-demote" text=_"Make member"
                                                    postback={account_membership id=id group=row.id from=row.role to=`member`} delegate=`mod_acl_user_groups` %}
                                            {% endif %}
                                            {% if row.remove %}
                                                {% button class="btn btn-danger btn-xs account-remove" text=_"Remove"
                                                    postback={account_membership id=id group=row.id from=row.role to=`none`} delegate=`mod_acl_user_groups` %}
                                            {% endif %}
                                        </td>
                                    </tr>
                                {% endfor %}
                            </tbody>
                        </table>
                    {% else %}
                        <p class="text-muted">{_ No collaboration groups to show. _}</p>
                    {% endif %}
                    {% if access.edit %}
                        {% button class="btn btn-default account-add-collab" text=_"Add to a collaboration group…"
                            action={dialog_open title=_"Add to a collaboration group" template="_dialog_account_collab.tpl" id=id} %}
                    {% endif %}
                </div>
            </section>
        </div>
    </div>
{% endif %}
