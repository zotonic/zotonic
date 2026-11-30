{% wire id=#form type="submit"
    postback={rsc_edit_basics
        id=id
        edge_id=edge_id
        update_element=update_element
        template=template
        actions=actions
        callback=callback
        is_update=is_update
    }
    delegate=delegate
%}
<form id="{{ #form }}" method="POST" action="postback" class="form">
    <div class="tabbable">
        {% block tabbar %}
            <ul class="nav nav-pills">
                <li class="active"><a data-toggle="tab" data-tab="main" href="#{{ #main }}">{_ Main _}</a></li>
                <li><a data-toggle="tab" data-tab="acl" href="#{{ #acl }}">{_ Access control _}</a></li>
                {% block tabbar_extra %}
                {% endblock %}
                </ul>
        {% endblock %}
        <div class="tab-content">
            {% block tab_content %}
                <div class="tab-pane active" id="{{ #main }}">
                    {% catinclude "_admin_edit_basics.tpl" id in_dialog show_header %}

                    {% if id.is_a.meta %}
                        <div class="form-group label-floating">
                            <input class="form-control" type="text" id="{{ #unique }}" name="name" value="{{ id.name }}" placeholder="{_ Unique name _}">
                            {% if id.is_a.category or id.is_a.predicate %}
                                {% validate id=#unique
                                            name="name"
                                            type={presence}
                                            type={format pattern="^[A-Za-z0-9_]*$"}
                                %}
                            {% else %}
                                {% validate id=#unique
                                            name="name"
                                            type={format pattern="^[A-Za-z0-9_]*$"}
                                %}
                            {% endif %}
                            <label class="control-label" for="{{ #unique }}">{_ Unique name _}</label>
                        </div>
                    {% endif %}

                    <div class="form-group">
                        <label class="checkbox">
                            <input type="checkbox" id="{{ #published }}" name="is_published" value="1" {% if id.is_published %}checked="checked"{% endif %}>
                            {_ Published _}
                        </label>
                        {% if m.admin.rsc_dialog_hide_dependent %}
                            <input type="hidden" name="is_dependent" value="{% if id.is_dependent %}1{% else %}0{% endif %}">
                        {% else %}
                            <label class="checkbox" title="{_ Delete if no other page is connected to this page. _}">
                                <input type="checkbox" id="{{ #dependent }}" name="is_dependent" value="1" {% if id.is_dependent %}checked="checked"{% endif %} {% if id == 1 or id.is_protected %}disabled="disabled"{% endif %}>
                                {_ Dependent _}
                            </label>
                        {% endif %}
                    </div>
                </div>
            {% endblock %}

            {% block tab_visible_for %}
                <div class="tab-pane" id="{{ #acl }}">
                    {% optional include "_admin_edit_visible_for.tpl" id=id %}
                </div>
            {% endblock %}

            {% block tab_extra %}
            {% endblock %}
        </div>
    </div>

    {% block modal_footer %}
        <div class="modal-footer">
            {% if id.is_a.media %}
                {% optional include "_image_edit_button.tpl" %}
            {% endif %}
            {% if id.is_editable and (m.acl.use.mod_admin_frontend or m.acl.use.mod_admin) %}
                <a href="{% url admin_edit_rsc id=id %}" class="btn btn-default pull-left">{_ Visit full edit page _}</a>
            {% endif %}

            {% button class="btn btn-default" action={dialog_close} text=_"Cancel" tag="a" %}
            {% button class="btn btn-primary" type="submit" text=_"Save" %}
        </div>
    {% endblock %}
</form>
