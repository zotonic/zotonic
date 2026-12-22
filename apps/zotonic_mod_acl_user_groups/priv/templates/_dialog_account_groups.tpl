{% with m.acl_account.memberships[id] as access %}
    {% if access.available or access.removable %}
        {% wire id=#form type="submit" delegate=`mod_acl_user_groups`
            postback={account_groups id=id original=access.removable available=access.available} %}
        <form id="{{ #form }}" class="account-groups-form" method="post" action="postback">
            <p>{_ Select direct memberships for _} <strong>{{ id.title }}</strong>.</p>
            {% include "_acl_group_checkboxes.tpl" field="group_id" restricted
                ugs=access.removable available=access.available %}
            <p class="help-block">{_ The default Members group applies when there are no direct memberships. _}</p>
            <div class="modal-footer">
                {% button class="btn btn-default" action={dialog_close} text=_"Cancel" tag="a" %}
                <button class="btn btn-primary" type="submit">{_ Save _}</button>
            </div>
        </form>
    {% else %}
        <p>{_ No editable user groups. _}</p>
    {% endif %}
{% endwith %}
