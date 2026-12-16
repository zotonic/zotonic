{% extends "admin_base.tpl" %}

{% block bodyclass %}dashboard{% endblock %}
{% block title %}{_ Dashboard _}{% endblock %}

{% block content %}
    {% with m.admin_dashboard.current as dashboard %}
    <div class="admin-header dashboard-heading">
        {% if dashboard.choices|length > 1 %}
            <h2 class="dashboard-switcher">
                <select id="dashboard-select" aria-label="{_ Select dashboard _}">
                    {% for choice in dashboard.choices %}
                        <option value="{{ choice.key|escape }}" {% if choice.key == dashboard.scope %}selected{% endif %}>
                            {{ choice.title|escape }}
                        </option>
                    {% endfor %}
                </select>
            </h2>
            {% wire id="dashboard-select" type="change" postback={dashboard_select} delegate=`mod_admin` %}
        {% else %}
            <h2>{_ Dashboard _}</h2>
        {% endif %}
        {% if m.acl.user and not m.acl.is_read_only %}
            <button type="button" id="dashboard-customize" class="btn btn-link btn-sm"
                    title="{_ Customize dashboard _}" aria-label="{_ Customize dashboard _}">
                <span class="fa fa-cog" aria-hidden="true"></span>
                <span class="hidden-xs">{_ Customize _}</span>
            </button>
            {% wire id="dashboard-customize"
                action={dialog_open title=_"Customize dashboard"
                    template="_dialog_admin_dashboard.tpl" dashboard_scope=dashboard.edit_scope}
            %}
        {% endif %}
    </div>

    {% all include "_admin_status_alert.tpl" %}
    {% include "_admin_dashboard_buttons.tpl" %}
    {% include "_admin_dashboard.tpl" dashboard=dashboard %}
    {% endwith %}
{% endblock %}

{% block footer %}
    {% if not m.modules.active.mod_tkvstore %}
        <p class="container-fluid text-muted">
            <small>{_ Your dashboard selection won’t be remembered because mod_tkvstore is disabled. Layout changes are still saved. _}</small>
        </p>
    {% endif %}
    {% inherit %}
{% endblock %}
