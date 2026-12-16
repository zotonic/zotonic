{% if panel.lazy %}
    <div id="{{ #slot }}">
        <div class="widget dashboard-loading" aria-busy="true">
            <div class="widget-header">{{ panel.title|escape }}</div>
            <div class="widget-content{% if panel.view == `counter` %} dashboard-loading-counter{% endif %}" role="status">
                <img src="{% lib_url "images/spinner.gif" %}" width="16" height="16" alt=""> {_ Loading… _}
            </div>
        </div>
    </div>
    {% lazy target=#slot template="_admin_dashboard_panel_content.tpl" panel=panel dashboard_user=m.acl.user %}
{% else %}
    {% include panel.template panel=panel %}
{% endif %}
