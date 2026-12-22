{% overrules %}

{% block category %}
    {% include "_admin_catcg.tpl" cat_id=m.rsc.person.id form=form no_collab %}
{% endblock %}

{% block user_extra %}
    <h4>{_ User groups _}</h4>

    <div class="form-group">
        {% include "_acl_group_checkboxes.tpl" field="o.hasusergroup[]"
            ugs=id.o.hasusergroup|default:(m.identity[id].is_user|if:[m.rsc.acl_user_group_members.id]:[]) %}
    </div>

    {% inherit %}

{% endblock %}
