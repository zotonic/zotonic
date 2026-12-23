{% if m.acl.is_admin %}
    {% if show_status %}
        {% include "_admin_status_check.tpl" check_title=_"Let’s Encrypt DNS validation" check_template="_ssl_letsencrypt_dns_health.tpl" %}
    {% else %}
        <div id="{{ #dns_health }}" role="status" aria-live="polite"></div>
        {% wire type="load" action={update target=#dns_health template="_ssl_letsencrypt_dns_health.tpl"} %}
    {% endif %}
{% endif %}
