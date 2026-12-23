{% if m.acl.is_admin %}
    <h4 id="letsencrypt-dns">{_ DNS validation _}</h4>
    <p>{_ Configure a DNS zone to request wildcard certificates. Other domains use HTTP validation. _}</p>
    {% if routes %}
        <p class="help-block">{_ Zotonic tests each zone daily. Click Test DNS to run the same check now. Each test creates, verifies and removes a temporary TXT record without requesting a certificate. _}</p>
    {% endif %}
    {% for route in routes %}
        <p>
            <strong>{{ route.zone|escape }}</strong> ({{ route.provider|escape }})
            {% if test.check != `running` %}
                {% button class="btn btn-default btn-xs" text=_"Test DNS"
                    postback={dns_test zone=route.zone} delegate=`mod_ssl_letsencrypt`
                %}
            {% endif %}
            {% button class="btn btn-default btn-xs" text=_"Edit"
                action={dialog_open title=_"DNS validation" template="_dialog_ssl_letsencrypt_dns.tpl"
                    zone=route.zone provider=route.provider}
            %}
            {% button class="btn btn-danger btn-xs" text=_"Remove"
                action={confirm text=_"Remove this DNS zone and its saved credentials?"
                    postback={dns_remove zone=route.zone} delegate=`mod_ssl_letsencrypt`}
            %}
        </p>
        {% if route.health_stale %}
            {% include "_ssl_letsencrypt_dns_stale.tpl" %}
        {% endif %}
        {% if route.health %}
            {% if route.health.check == `visible` and route.health.cleanup == `ok` %}
                {% if not route.health_stale %}
                    <p class="text-success">{_ Daily DNS check passed _} &mdash; {{ route.health.checked_at|timesince }}</p>
                {% endif %}
            {% else %}
                {% include "_ssl_letsencrypt_dns_result.tpl" test=route.health %}
            {% endif %}
        {% endif %}
        {% if route.zone == test.zone and route.provider == test.provider %}
            {% include "_ssl_letsencrypt_dns_result.tpl" test=test %}
        {% endif %}
    {% endfor %}
    <div class="form-group" style="display: flex; flex-wrap: wrap; gap: 6px 4px;">
        {% button class="btn btn-default btn-sm" text="AWS Route 53"
            action={dialog_open title=_"DNS validation" template="_dialog_ssl_letsencrypt_dns.tpl" provider="route53"}
        %}
        {% for provider in ["TransIP", "EuroDNS", "Hetzner", "GoDaddy", "OpenProvider", "OVHcloud", "INWX", "Cloudflare", "DigitalOcean"] %}
            {% button class="btn btn-default btn-sm" text=provider
                action={dialog_open title=_"DNS validation" template="_dialog_ssl_letsencrypt_dns.tpl"
                    provider=provider|lower}
            %}
        {% endfor %}
        {% for module_name in m.ssl_letsencrypt.dns_providers %}
            {% button class="btn btn-default btn-sm" text=module_name|escape
                action={dialog_open title=_"DNS validation" template="_dialog_ssl_letsencrypt_dns.tpl"
                    provider=module_name}
            %}
        {% endfor %}
    </div>
{% endif %}
