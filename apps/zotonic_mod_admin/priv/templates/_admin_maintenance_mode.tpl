{% with m.admin.maintenance as status %}
{% if status %}
<section class="widget">
    <h3 class="widget-header">{_ Maintenance mode _} <small>{{ status.state|escape }}</small></h3>
    <div class="widget-content">
        <p>{_ Read-only mode lets visitors browse while changes, scheduled tasks and outgoing email are paused. Offline mode also stops public page requests. _}</p>
        {% if status.holds.temporary as temporary %}
            <p>{{ temporary.reason|escape }} · {_ Temporary read-only mode ends automatically. _}</p>
        {% endif %}
        {% if status.holds.manual as manual %}
            <p>{_ Manual maintenance _} · {{ manual.mode|escape }} · {{ manual.since|date:"Y-m-d H:i:s" }} {{ manual.reason|escape }}</p>
        {% endif %}
        {% if status.holds.transfer as transfer %}
            <p>{_ Site transfer _} · {{ transfer.role|escape }} · {{ transfer.phase|escape }}</p>
            <p>{_ Releasing manual maintenance leaves the transfer restrictions in place. _}</p>
            {% include "_admin_backup_handover.tpl" transfer=transfer %}
        {% endif %}
        {% if status.state == `draining` %}
            <p>{_ Waiting for these operations to finish _}</p>
            <ul>{% for kind, count in status.active_operations %}<li>{{ kind|escape }} · {{ count }}</li>{% endfor %}</ul>
            <a class="btn btn-default" href="{% url admin_maintenance %}">{_ Refresh status _}</a>
        {% endif %}
        {% if m.acl.is_admin %}
            {% if status.holds.manual %}
                {% button class="btn btn-primary" text=_"Release manual maintenance" postback={maintenance mode=`off`} delegate=`mod_admin` %}
            {% else %}
                {% button class="btn btn-default" text=_"Enable read-only mode" postback={maintenance mode=`read_only`} delegate=`mod_admin` %}
            {% endif %}
            {% if status.state != `offline` %}
                {% button class="btn btn-warning" text=_"Take site offline" postback={maintenance mode=`offline`} delegate=`mod_admin` %}
            {% endif %}
        {% endif %}
    </div>
</section>
{% endif %}
{% endwith %}
