{% if m.acl.use.mod_admin %}
    {% with m.media_text.xberg_status as status %}
        {% if status and not status.available %}
            <div class="alert alert-warning" role="alert">
                {% include "_admin_status_warning_icon.tpl" %}
                <strong>{_ Xberg unavailable _}</strong>
                {% if status.mode == `remote` %}
                    {_ No reachable media runner reports compatible Xberg support. Install Xberg on a media runner and check its connection. _}
                    {% if status.local_fallback_available %}
                        {_ Local Xberg is available and local fallback is enabled. _}
                    {% endif %}
                {% elseif status.mode == `configuration_error` %}
                    {_ The media runner configuration is invalid. Check the media processing status. _}
                {% else %}
                    {_ Xberg could not be found or started locally. Install Xberg on the Zotonic host and make it available on the service PATH. _}
                {% endif %}
                {_ This affects PDF and Office documents. Text and JSON extraction do not require Xberg. _}
            </div>
        {% elseif status and show_status %}
            <p class="text-success"><span class="glyphicon glyphicon-ok-sign" aria-hidden="true"></span>
                {% if status.mode == `remote` %}{_ Xberg is available on a media runner. _}{% else %}{_ Xberg is available locally. _}{% endif %}
            </p>
        {% endif %}
    {% endwith %}
{% endif %}
