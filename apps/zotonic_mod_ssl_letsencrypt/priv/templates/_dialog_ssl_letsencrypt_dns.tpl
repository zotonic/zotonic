{% if m.acl.is_admin %}
    {% wire id=#form type="submit" postback={dns_save} delegate=`mod_ssl_letsencrypt` %}
    {% with %{
        transip: "https://www.transip.nl/knowledgebase/77-de-transip-rest-api-gebruiken/",
        eurodns: "https://docapi.eurodns.com/",
        openprovider: "https://support.openprovider.eu/hc/en-us/articles/360015453220-How-to-enable-API-access",
        inwx: "https://www.inwx.de/en/offer/api",
        ovhcloud: "https://docs.ovhcloud.com/en/guides/manage-and-operate/api/first-steps",
        cloudflare: "https://developers.cloudflare.com/fundamentals/api/get-started/create-token/",
        route53: "https://docs.aws.amazon.com/IAM/latest/UserGuide/id-credentials-access-keys-update.html",
        digitalocean: "https://docs.digitalocean.com/reference/api/create-personal-access-token/",
        hetzner: "https://docs.hetzner.com/cloud/api/getting-started/generating-api-token/",
        godaddy: "https://developer.godaddy.com/en/docs/api-users/auth/how-to"
    } as documentation %}
    <form id="{{ #form }}" method="post" action="postback" autocomplete="off">
        <div class="modal-body">
            <div class="form-group">
                <label for="{{ #zone }}">{_ DNS zone _}</label>
                <input class="form-control" id="{{ #zone }}" name="zone" value="{{ zone|escape }}"
                       placeholder="example.com" required {% if zone %}readonly{% endif %}>
            </div>
            {% if zone and documentation[provider] %}
                <p class="help-block">{_ Leave keys blank to keep the saved credentials. _}</p>
            {% endif %}
            {% if provider == "transip" %}
                <input type="hidden" name="provider" value="transip">
                <div class="form-group">
                    <label for="{{ #login }}">{_ TransIP login _}</label>
                    <input class="form-control" id="{{ #login }}" name="login" {% if not zone %}required{% endif %}>
                </div>
                <label for="{{ #pem }}">{_ TransIP private key (PEM) _}</label>
                <textarea class="form-control" rows="5" spellcheck="false" id="{{ #pem }}" name="private_key" {% if not zone %}required{% endif %}></textarea>
                <p class="help-block">{_ Allow this server’s IP address in TransIP. _}</p>
            {% elseif provider == "eurodns" %}
                <input type="hidden" name="provider" value="eurodns">
                <div class="form-group">
                    <label for="{{ #app }}">{_ EuroDNS application ID _}</label>
                    <input class="form-control" id="{{ #app }}" name="app_id" {% if not zone %}required{% endif %}>
                </div>
                <label for="{{ #key }}">{_ EuroDNS API key _}</label>
                <input class="form-control" type="password" autocomplete="new-password" id="{{ #key }}" name="api_key" {% if not zone %}required{% endif %}>
                <p class="help-block">{_ EuroDNS updates the whole zone. Avoid simultaneous DNS edits during validation. _}</p>
            {% elseif provider == "openprovider" or provider == "inwx" %}
                <input type="hidden" name="provider" value="{{ provider|escape }}">
                <div class="form-group">
                    <label for="{{ #username }}">{% if provider == "inwx" %}{_ INWX API username _}{% else %}{_ OpenProvider API username _}{% endif %}</label>
                    <input class="form-control" id="{{ #username }}" name="username" {% if not zone %}required{% endif %}>
                </div>
                <label for="{{ #password }}">{_ API password _}</label>
                <input class="form-control" type="password" autocomplete="new-password" id="{{ #password }}" name="password" {% if not zone %}required{% endif %}>
                {% if provider == "inwx" %}
                    <p class="help-block">{_ Use a DomRobot API account that can manage DNS without an interactive login. _}</p>
                {% endif %}
            {% elseif provider == "ovhcloud" %}
                <input type="hidden" name="provider" value="ovhcloud">
                <div class="form-group">
                    <label for="{{ #region }}">{_ OVHcloud API region _}</label>
                    <select class="form-control" id="{{ #region }}" name="region">
                        {% if zone %}<option value="">{_ Keep saved region _}</option>{% endif %}
                        <option value="eu">{_ Europe _}</option>
                        <option value="ca">{_ Canada _}</option>
                        <option value="us">{_ United States _}</option>
                    </select>
                </div>
                <div class="form-group">
                    <label for="{{ #ak }}">{_ Application key _}</label>
                    <input class="form-control" type="password" autocomplete="new-password" id="{{ #ak }}" name="application_key" {% if not zone %}required{% endif %}>
                </div>
                <div class="form-group">
                    <label for="{{ #appsecret }}">{_ Application secret _}</label>
                    <input class="form-control" type="password" autocomplete="new-password" id="{{ #appsecret }}" name="application_secret" {% if not zone %}required{% endif %}>
                </div>
                <label for="{{ #ck }}">{_ Consumer key _}</label>
                <input class="form-control" type="password" autocomplete="new-password" id="{{ #ck }}" name="consumer_key" {% if not zone %}required{% endif %}>
            {% elseif provider == "cloudflare" %}
                <input type="hidden" name="provider" value="cloudflare">
                <div class="form-group">
                    <label for="{{ #cfzone }}">{_ Cloudflare zone ID _}</label>
                    <input class="form-control" id="{{ #cfzone }}" name="cloudflare_zone_id" pattern="[0-9a-fA-F]{32}" {% if not zone %}required{% endif %}>
                </div>
                <label for="{{ #cftoken }}">{_ Cloudflare API token _}</label>
                <input class="form-control" type="password" autocomplete="new-password" id="{{ #cftoken }}" name="cloudflare_token" {% if not zone %}required{% endif %}>
                <p class="help-block">{_ Allow DNS edits for this zone. _}</p>
            {% elseif provider == "route53" %}
                <input type="hidden" name="provider" value="route53">
                <div class="form-group">
                    <label for="{{ #awszone }}">{_ Route 53 public hosted zone ID _}</label>
                    <input class="form-control" id="{{ #awszone }}" name="hosted_zone_id" placeholder="Z…" pattern="Z[A-Z0-9]{1,31}" {% if not zone %}required{% endif %}>
                </div>
                <div class="form-group">
                    <label for="{{ #awskey }}">{_ AWS access key ID _}</label>
                    <input class="form-control" type="password" autocomplete="new-password" id="{{ #awskey }}" name="access_key_id" {% if not zone %}required{% endif %}>
                </div>
                <label for="{{ #awssecret }}">{_ AWS secret access key _}</label>
                <input class="form-control" type="password" autocomplete="new-password" id="{{ #awssecret }}" name="secret_access_key" {% if not zone %}required{% endif %}>
                <p class="help-block">{_ Grant ListResourceRecordSets and ChangeResourceRecordSets for this hosted zone. _}</p>
            {% elseif provider == "digitalocean" %}
                <input type="hidden" name="provider" value="digitalocean">
                <label for="{{ #dotoken }}">{_ DigitalOcean personal access token _}</label>
                <input class="form-control" type="password" autocomplete="new-password" id="{{ #dotoken }}" name="digitalocean_token" {% if not zone %}required{% endif %}>
                <p class="help-block">{_ Allow creation and deletion of domain records. _}</p>
            {% elseif provider == "hetzner" or provider == "godaddy" %}
                <input type="hidden" name="provider" value="{{ provider|escape }}">
                <label for="{{ #token }}">{% if provider == "hetzner" %}{_ Hetzner Cloud API token _}{% else %}{_ GoDaddy personal access token _}{% endif %}</label>
                <input class="form-control" type="password" autocomplete="new-password" id="{{ #token }}" name="{{ provider|escape }}_token" {% if not zone %}required{% endif %}>
            {% else %}
                <input type="hidden" name="provider" value="{{ provider|escape }}">
                <p>{_ DNS provider _} <strong>{{ provider|escape }}</strong></p>
                <p class="help-block">{_ Configure access keys in the module handling this provider. _}</p>
            {% endif %}
            {% if documentation[provider] %}
                {% include "_ssl_letsencrypt_dns_help.tpl" provider=provider documentation_url=documentation[provider] %}
            {% endif %}
        </div>
        <div class="modal-footer">
            {% button class="btn btn-default" text=_"Cancel" action={dialog_close} %}
            <button type="submit" class="btn btn-primary">{_ Save _}</button>
        </div>
    </form>
    {% endwith %}
{% endif %}
