{% if m.acl.is_admin %}
    {% with m.ssl_letsencrypt.status as status %}
        {% if status.dns_config_error %}
            {% include "_ssl_letsencrypt_dns_config_error.tpl" %}
        {% else %}
            {% for route in status.dns_routes %}
                {% if route.health_stale %}
                    {% include "_ssl_letsencrypt_dns_stale.tpl" %}
                {% endif %}
                {% if not route.health %}
                    {% if show_status and not route.health_stale %}
                        <p class="text-muted">{{ route.zone|escape }} &mdash; {_ Waiting for the first daily DNS check. _}</p>
                    {% endif %}
                {% elseif route.health.check == `visible` and route.health.cleanup == `ok` %}
                    {% if show_status and not route.health_stale %}
                        <p class="text-success">
                            <span class="glyphicon glyphicon-ok-sign" aria-hidden="true"></span>
                            {{ route.zone|escape }} &mdash; {_ Daily DNS check passed _} &mdash; {{ route.health.checked_at|timesince }}
                        </p>
                    {% endif %}
                {% else %}
                    <div class="alert alert-warning" role="alert">
                        {% include "_admin_status_warning_icon.tpl" %}
                        <strong>{_ Let’s Encrypt DNS check failed _}</strong>
                        {{ route.zone|escape }} ({{ route.provider|escape }}) &mdash; {{ route.health.checked_at|timesince }}
                        {% if route.health.cleanup == `failed` %}
                            {_ Check for a leftover TXT record. _}
                        {% elseif route.health.check == `publish_failed` %}
                            {_ Check the zone, credentials and DNS permissions. _}
                        {% else %}
                            {_ Zotonic could not verify the temporary TXT record in DNS. _}
                        {% endif %}
                        {% if m.acl.use.mod_admin_config %}
                            <a href="{% url admin_config_ssl %}#letsencrypt-dns">{_ Review DNS validation _}</a>
                        {% endif %}
                    </div>
                {% endif %}
            {% empty %}
                {% if show_status %}<p class="text-muted">{_ No DNS zones configured. _}</p>{% endif %}
            {% endfor %}
        {% endif %}
    {% endwith %}
{% endif %}
