{% with m.modules.active.mod_email_status, m.modules.active.mod_logging and m.acl.use.mod_logging as show_status, show_log %}
    <section class="widget" id="account-email-overview">
        <h3 class="widget-header">{_ Email addresses _}</h3>
        <div class="widget-content">
            {% if m.identity[id].all.email as addresses %}
                <div class="table-responsive">
                    <table class="table table-condensed">
                        <thead>
                            <tr>
                                <th>{_ Email _}</th>
                                <th>{_ Verified _}</th>
                                {% if show_status %}<th>{_ Status _}</th>{% endif %}
                                {% if show_log %}<th>{_ Email log _}</th>{% endif %}
                            </tr>
                        </thead>
                        <tbody>
                            {% for email in addresses %}
                                <tr>
                                    <td>
                                        {{ email.key|escape }}
                                        {% if email.key == id.email_raw|normalize_email %}<span class="label label-default">{_ Primary _}</span>{% endif %}
                                    </td>
                                    <td>{% if email.is_verified %}{_ Yes _}{% else %}{_ No _}{% endif %}</td>
                                    {% if show_status %}
                                        <td>
                                            {% if m.email_status.summary[email.key] as status %}
                                                {% if status.is_blocked %}<span class="text-danger">{_ Blocked _}</span>
                                                {% elseif not status.is_valid %}<span class="text-danger">{_ Invalid _}</span>
                                                {% elseif not status.is_ok_to_send %}<span class="text-warning">{_ Delivery paused _}</span>
                                                {% else %}{_ OK _}{% endif %}
                                            {% else %}&mdash;{% endif %}
                                        </td>
                                    {% endif %}
                                    {% if show_log %}
                                        <td><a href="{% url admin_log_email severity=4 to=email.key %}">{_ View log _}</a></td>
                                    {% endif %}
                                </tr>
                            {% endfor %}
                        </tbody>
                    </table>
                </div>
            {% else %}
                <p>{_ No email addresses. _}</p>
            {% endif %}
            {% if not m.acl.is_read_only %}
                <a class="btn btn-default btn-sm" href="{% if security_url %}{{ security_url|escape }}{% else %}{% url admin_user_account id=id tab="security" %}{% endif %}#account-email">{_ Manage email addresses _}</a>
            {% endif %}
        </div>
    </section>
{% endwith %}
