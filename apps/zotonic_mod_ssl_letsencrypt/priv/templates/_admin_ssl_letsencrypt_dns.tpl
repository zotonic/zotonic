{% if m.acl.is_admin %}
    <h4>{_ DNS validation _}</h4>
    <p>{_ Configure a DNS zone to request wildcard certificates. Other domains use HTTP validation. _}</p>
    {% if routes %}
        <p class="help-block">{_ Test DNS creates, checks and removes a temporary TXT record without requesting a certificate. _}</p>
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
        {% if route.zone == test.zone and route.provider == test.provider %}
            <div role="status" class="alert {% if test.check == `running` %}alert-info{% elseif test.check == `visible` and test.cleanup == `ok` %}alert-success{% else %}alert-warning{% endif %}">
                {% if test.check == `busy` %}
                    {_ Another DNS operation is in progress. Try again later. _}
                {% else %}
                    <code>{{ test.name|escape }}</code><br>
                    {% if test.check == `running` %}
                        {_ Testing a temporary TXT record. DNS propagation can take up to three minutes. _}
                    {% elseif test.check == `visible` %}
                        {_ Created the TXT record and verified its value in DNS. _}
                    {% elseif test.check == `timeout` %}
                        {_ The provider accepted the record, but its value was not visible in DNS within three minutes. _}
                    {% elseif test.check == `lookup_failed` %}
                        {_ Created the record, but the DNS lookup failed. _}
                    {% elseif test.check == `publish_failed` %}
                        {_ Could not confirm record creation. Check the zone, credentials and DNS permissions. _}
                    {% else %}
                        {_ The test was interrupted. Check for a leftover TXT record. _}
                    {% endif %}
                    {% if test.cleanup == `ok` %}
                        {_ The provider confirmed removal. _}
                    {% elseif test.cleanup == `failed` %}
                        <strong>{_ Cleanup failed. Check the provider and remove the temporary record if it remains. _}</strong>
                    {% endif %}
                {% endif %}
            </div>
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
