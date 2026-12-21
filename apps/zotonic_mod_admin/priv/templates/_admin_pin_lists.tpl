{% for scope in m.admin_pin.lists %}
    <table class="table">
        <thead>
            <tr><th colspan="3">{{ scope.title|escape }}</th></tr>
        </thead>
        <tbody>
            {% for page in scope.pages %}
                <tr>
                    <td>
                        <a href="{% url admin_edit_rsc id=page %}">{{ page.title|default:page.short_title|default:_"Untitled" }}</a>
                    </td>
                    <td>
                        <time class="text-nowrap" datetime="{{ page.modified|date:"c" }}"
                              title="{{ page.modified|date:"j F Y - H:i:s" }}">{{ page.modified|date:"j M Y" }}</time>
                    </td>
                    <td class="text-right">
                        <span class="text-nowrap">
                            {% if page.page_url %}
                                <a href="{{ page.page_url }}" class="btn btn-default btn-xs">{_ view _}</a>
                            {% endif %}
                            <a href="{% url admin_edit_rsc id=page %}" class="btn btn-default btn-xs">{_ edit _}</a>
                        </span>
                        {% if scope.editable %}
                            {% if not forloop.first %}
                                {% button class="btn btn-default btn-xs" text="↑" title=_"Move up"
                                    postback={admin_pin from=`dashboard` action=`up` scope=scope.key id=page} delegate=`mod_admin` %}
                            {% endif %}
                            {% if not forloop.last %}
                                {% button class="btn btn-default btn-xs" text="↓" title=_"Move down"
                                    postback={admin_pin from=`dashboard` action=`down` scope=scope.key id=page} delegate=`mod_admin` %}
                            {% endif %}
                            {% button class="btn btn-default btn-xs" text=_"Unpin"
                                action={confirm
                                    text_template="_admin_pin_confirm.tpl" page=page list_title=scope.title
                                    ok=_"Unpin"
                                    postback={admin_pin from=`dashboard` action=`unpin` scope=scope.key id=page}
                                    delegate=`mod_admin`
                                }
                            %}
                        {% endif %}
                    </td>
                </tr>
            {% endfor %}
        </tbody>
    </table>
{% empty %}
    <div class="widget-content text-muted">
        {% if m.acl.is_read_only %}
            {_ No pinned pages. _}
        {% else %}
            {_ Use the star next to a page’s title in the editor to pin it here. _}
        {% endif %}
    </div>
{% endfor %}
