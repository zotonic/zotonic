{% if m.acl_account.memberships[id].edit %}
    {% wire id=#form type="submit" delegate=`mod_acl_user_groups`
        postback={account_collab_search id=id results=#results} %}
    <form id="{{ #form }}" class="form-group account-collab-search" method="post" action="postback">
        <div class="input-group">
            <input type="search" class="form-control" name="group_search" aria-label="{_ Group name _}" placeholder="{_ Group name _}" autofocus>
            <span class="input-group-btn"><button class="btn btn-default" type="submit">{_ Search _}</button></span>
        </div>
    </form>
    <div id="{{ #results }}" aria-live="polite">
        {% include "_account_collab_results.tpl" id=id results=#results %}
    </div>
    <div class="modal-footer">
        {% button class="btn btn-default" action={dialog_close} text=_"Cancel" %}
    </div>
{% else %}
    <p>{_ Account unavailable. _}</p>
{% endif %}
