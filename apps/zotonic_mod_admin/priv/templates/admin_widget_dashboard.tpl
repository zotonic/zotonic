<div class="widget {% block widget_class %}{% endblock %}">
    <div class="widget-header">
        {% if panel.id and m.acl.user and not m.acl.is_read_only %}
            <button type="button" class="btn btn-link btn-xs pull-right dashboard-panel-settings" id="{{ #panelsettings }}"
                    title="{_ Customize panel _}" aria-label="{_ Customize panel _} · {{ panel.title|escape }}">
                <span class="fa fa-cog" aria-hidden="true"></span>
            </button>
            {% wire id=#panelsettings action={dialog_open title=_"Customize dashboard"
                template="_dialog_admin_dashboard.tpl" dashboard_scope=panel.edit_scope focus_panel=panel.id} %}
        {% endif %}
        {% block widget_headline %}{% endblock %}
    </div>
    <div class="widget-content widget-content-full">
        {% block widget_content %}{% endblock %}
    </div>
</div>
