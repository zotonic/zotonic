{% if id == m.acl.user or m.acl.is_admin %}
    {% with m.admin_identity.connections[id] as services %}
        {% if services or (id == m.acl.user and id != 1 and id.is_editable and not m.acl.is_read_only) %}
            <section class="widget" id="account-services">
                <h3 class="widget-header">{_ Connected services _}</h3>
                <div class="widget-content">
                    {% for service in services %}
                        <p>
                            {{ service.name|escape }}
                            {% if m.acl.is_admin and id != m.acl.user and id != 1 and id.is_editable and not m.acl.is_read_only %}
                                {% include "_account_disconnect.tpl" id=id identity_id=service.id %}
                            {% endif %}
                        </p>
                    {% empty %}
                        <p>{_ No connected services. _}</p>
                    {% endfor %}
                    {% if id == m.acl.user and id != 1 and id.is_editable and not m.acl.is_read_only and m.acl.sudo_user == id %}
                        {% include "_authentication_services_connected.tpl" %}
                    {% endif %}
                </div>
            </section>
        {% endif %}
    {% endwith %}
{% endif %}
