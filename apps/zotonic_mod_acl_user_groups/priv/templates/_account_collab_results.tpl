{% with m.search.paged[{query cat='acl_collaboration_group' text=search_text
        page=page|default:1 pagelen=20}] as groups %}
    <table class="table table-condensed">
        <tbody>
            {% for group in groups.result|without:id.s.hascollabmanager|without:id.s.hascollabmember %}
                {% if m.acl_account.can_join[id][group] %}
                    <tr data-join="{{ group }}">
                        <td>{{ group.title }}</td>
                        <td class="text-right">
                            {% button class="btn btn-default btn-xs account-join" text=_"Add as member"
                                postback={account_membership id=id group=group from=`none` to=`member`} delegate=`mod_acl_user_groups` %}
                        </td>
                    </tr>
                {% endif %}
            {% empty %}
                <tr><td class="text-muted account-no-groups">{_ No matching groups. _}</td></tr>
            {% endfor %}
        </tbody>
    </table>
    {% if groups.page > 1 %}
        {% button class="btn btn-default" text=_"Previous"
            action={update target=results template="_account_collab_results.tpl" id=id
                results=results search_text=search_text page=groups.prev} %}
    {% endif %}
    {% if groups.next %}
        {% button class="btn btn-default" text=_"Next"
            action={update target=results template="_account_collab_results.tpl" id=id
                results=results search_text=search_text page=groups.next} %}
    {% endif %}
{% endwith %}
