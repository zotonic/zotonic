{# Called by a module's _account_tab.tpl with a unique, literal name and template. #}
{% with "account-pane-" ++ name as pane_id %}
    {% if part == 'navigation' %}
        <li {% if tab == name %}class="active"{% endif %}>
            <a id="{{ #link }}" data-account-tab="{{ name|escape }}"
               href="{% if tab_url %}{{ tab_url|escape }}{% else %}{% url admin_user_account id=id tab=name %}{% endif %}"
               {% if not is_site_account %}data-toggle="tab" data-target="#{{ pane_id|escape }}"{% endif %}>
                {{ label|escape }}
            </a>
            {% if tab != name and not is_site_account %}
                {% wire id=#link type="accountload"
                    action={update target=pane_id template="_account_tab_load.tpl"
                        id=id tab=name viewer=m.acl.user} %}
            {% endif %}
        </li>
    {% elseif part == 'pane' and (not is_site_account or tab == name) %}
        <div class="tab-pane {% if tab == name %}active{% endif %}" id="{{ pane_id|escape }}">
            {% if tab == name %}
                {% include panel_template id=id %}
            {% else %}
                <p role="status">{_ Loading… _}</p>
            {% endif %}
        </div>
    {% elseif part == 'load' and tab == name %}
        {% include panel_template id=id %}
    {% endif %}
{% endwith %}
