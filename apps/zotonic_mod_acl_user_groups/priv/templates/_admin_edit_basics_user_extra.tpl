<div class="col-md-6">
    <div class="well">
        <h4 style="margin-top: 0">{_ User groups _}</h4>

        {% include "_acl_group_checkboxes.tpl" field="o.hasusergroup[]"
            ugs=id.o.hasusergroup|default:(m.identity[id].is_user|if:[m.rsc.acl_user_group_members.id]:[]) %}

    </div>
</div>
