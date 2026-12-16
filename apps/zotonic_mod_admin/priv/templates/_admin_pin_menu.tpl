{% with m.admin_pin.menu[id] as menu %}
    {% if menu.lists %}
        <div class="btn-group pull-left" id="admin-pin-menu">
            <button type="button" class="btn btn-link dropdown-toggle" data-toggle="dropdown"
                    aria-haspopup="true" aria-expanded="false" title="{_ Pin page _}" aria-label="{_ Pin page _}">
                <span aria-hidden="true" class="glyphicon glyphicon-star{% if not menu.pinned %}-empty{% endif %}"></span>
            </button>
            <ul class="dropdown-menu" role="menu">
                <li class="dropdown-header">{_ Pin page to _}</li>
                {% for scope in menu.lists %}
                    {% with forloop.counter as index %}
                        <li role="presentation">
                            <a href="#" id="{{ #pin.index }}" role="menuitemcheckbox" aria-checked="{% if scope.pinned %}true{% else %}false{% endif %}">
                                <span aria-hidden="true" class="glyphicon glyphicon-{% if scope.pinned %}check{% else %}unchecked{% endif %}"></span>
                                {{ scope.title|escape }}
                            </a>
                            {% if scope.pinned %}
                                {% wire id=#pin.index
                                    action={confirm
                                        text_template="_admin_pin_confirm.tpl" page=id list_title=scope.title
                                        ok=_"Unpin"
                                        postback={admin_pin from=`edit` action=`unpin` scope=scope.key id=id}
                                        delegate=`mod_admin`
                                    }
                                %}
                            {% else %}
                                {% wire id=#pin.index postback={admin_pin from=`edit` action=`pin` scope=scope.key id=id} delegate=`mod_admin` %}
                            {% endif %}
                        </li>
                    {% endwith %}
                {% endfor %}
            </ul>
        </div>
    {% endif %}
{% endwith %}
