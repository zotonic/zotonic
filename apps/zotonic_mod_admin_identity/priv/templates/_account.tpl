{# Site templates can supply their own navigation URLs. #}
{% if id and m.admin_identity.can_view_account[id] %}
    <div class="account-tabs" id="{{ #account }}">
        <ul class="nav nav-pills" aria-label="{_ Account _}">
            {% include "_account_tabs.tpl" part="navigation" id=id tab=tab|default:"overview" %}
        </ul>
        <div class="tab-content">
            {% include "_account_tabs.tpl" part="pane" id=id tab=tab|default:"overview" %}
            {% if not is_site_account %}
                <p class="account-tab-unavailable alert alert-warning">{_ This account tab is unavailable. _}</p>
            {% endif %}
        </div>
    </div>
    {% if not is_site_account %}
        {% javascript %}
        // Initialize each pane once, preserving forms and live subscriptions.
        $("#{{ #account }} > .nav a[data-account-tab]").one("shown.bs.tab", function() {
            $(this).trigger("accountload");
        });
        {% endjavascript %}
    {% endif %}
{% endif %}
