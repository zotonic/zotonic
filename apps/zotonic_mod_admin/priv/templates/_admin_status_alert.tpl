{% if m.acl.is_admin %}
    {% if show_status %}
        <h4>{_ System resources and configuration _}</h4>
        {% if m.modules.active.mod_ratelimit and m.admin_status.is_ssl_application_configured and not m.admin_status.disks.alert and not m.admin_status.os_memory.alert %}
            <p class="text-success"><span class="glyphicon glyphicon-ok-sign" aria-hidden="true"></span> {_ No problems found. _}</p>
        {% endif %}
    {% endif %}
    {% if not m.modules.active.mod_ratelimit %}
        <div class="alert alert-warning" role="alert">
            {% include "_admin_status_warning_icon.tpl" %}
            {_ Enable mod_ratelimit to limit repeated login attempts, password resets and signup code requests. _}
            {% if m.modules.active.mod_admin_modules %}
                <a class="btn btn-warning btn-xs" href="{% url admin_modules module_search="mod_ratelimit" %}">{_ Open Modules list _}</a>
            {% endif %}
        </div>
    {% endif %}
    {% if not m.admin_status.is_ssl_application_configured %}
        <div class="alert alert-warning" role="alert">
            {% include "_admin_status_warning_icon.tpl" %}
            {_ SSL Application uses Erlang defaults, it is recommended to change this configuration in your <tt>erlang.config</tt>. _}
            <br />
            <em>{_ See also: <a href="https://zotonic.com/en/stable/ref/configuration/zotonic-configuration.html#the-erlang-config-file">The erlang.config file</a> _}</em>
        </div>
    {% endif %}

    {% if m.admin_status.disks.alert %}
        <div class="alert alert-danger" role="alert">
            {% include "_admin_status_warning_icon.tpl" %}
            {_ Some disks are almost full. _}
            {% if zotonic_dispatch != `admin_status` %}
                &nbsp; <a class="btn btn-danger btn-xs" href="{% url admin_status %}#disk_status">{_ View status _}</a>
            {% endif %}
        </div>
    {% endif %}

    {% if m.admin_status.os_memory.alert %}
        <div class="alert alert-danger" role="alert">
            {% include "_admin_status_warning_icon.tpl" %}
            {_ The system has allocated more than the specified threshold of available memory, as reported by the underlying operating system. _}
            {% if zotonic_dispatch != `admin_status` %}
                &nbsp; <a class="btn btn-danger btn-xs" href="{% url admin_status %}#os_memory_status">{_ View status _}</a>
            {% endif %}
        </div>
    {% endif %}
{% endif %}
