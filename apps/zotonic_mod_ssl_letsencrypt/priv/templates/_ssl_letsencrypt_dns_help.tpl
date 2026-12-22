<details style="margin-top: 1em">
    <summary class="clickable">{_ How to set up DNS access _}</summary>
    <ol>
        {% if provider == "transip" %}
            <li>{_ In the TransIP control panel, open your profile, choose My account → API and enable API access. _}</li>
            <li>{_ Allow this server’s outgoing IP address. Create a key pair for Zotonic with permission to add and remove DNS records. _}</li>
            <li>{_ Enter your account login and copy the entire unencrypted RSA private key, including the BEGIN and END lines. TransIP shows it only once. _}</li>
            {% include "_ssl_letsencrypt_dns_help_link.tpl" url="https://www.transip.nl/knowledgebase/77-de-transip-rest-api-gebruiken/" %}
        {% elseif provider == "eurodns" %}
            <li><a href="https://my.eurodns.com/apiusers" target="_blank" rel="noopener noreferrer">{_ Open EuroDNS API Users _} ↗</a> {_ Create an API user for Zotonic with permission to read, check and save the DNS zone. _}</li>
            <li>{_ Leave MCP access disabled. Zotonic uses the REST API directly. _}</li>
            <li>{_ Copy the application ID (X-APP-ID) and API key (X-API-KEY) into the fields above. _}</li>
        {% elseif provider == "openprovider" %}
            <li>{_ In the Openprovider Reseller Control Panel, open Account → Account Overview. Select the username and click Edit. _}</li>
            <li>{_ Enable API access and click Update contact. Allow this user to update the DNS zone and check that any IP restrictions allow this server. _}</li>
            <li>{_ Enter that user’s username and password. Zotonic requests the API token automatically. _}</li>
            {% include "_ssl_letsencrypt_dns_help_link.tpl" url="https://support.openprovider.eu/hc/en-us/articles/360015453220-How-to-enable-API-access" %}
        {% elseif provider == "inwx" %}
            <li>{_ In your INWX account, check that the zone is managed by INWX and choose a DomRobot login with permission to create and delete nameserver records. _}</li>
            <li>{_ Enter the username and password for that login. Zotonic cannot answer a one-time code prompt. If you need a separate API login, contact INWX support. _}</li>
            {% include "_ssl_letsencrypt_dns_help_link.tpl" url="https://www.inwx.de/en/offer/api" %}
        {% elseif provider == "ovhcloud" %}
            <li>{_ Follow the OVHcloud guide to open the token creation page for your account region. Sign in, name the application Zotonic and choose a validity period. _}</li>
            <li>{_ Add these three permissions, replacing example.org with your zone. _}
                <ul>
                    <li><code>POST /domain/zone/example.org/record</code></li>
                    <li><code>DELETE /domain/zone/example.org/record/*</code></li>
                    <li><code>POST /domain/zone/example.org/refresh</code></li>
                </ul>
            </li>
            <li>{_ Create the token. Select the same region above and copy the application key, application secret and consumer key. _}</li>
            {% include "_ssl_letsencrypt_dns_help_link.tpl" url="https://docs.ovhcloud.com/en/guides/manage-and-operate/api/first-steps" %}
        {% elseif provider == "cloudflare" %}
            <li>{_ In the Cloudflare dashboard, select the domain and copy its Zone ID from Overview. The Account ID is different. _}</li>
            <li>{_ Open My Profile → API Tokens → Create Token. Choose the Edit zone DNS template. _}</li>
            <li>{_ Grant Zone → DNS → Edit for this specific zone. Review the summary, create the token and copy it into the API token field. _}</li>
            {% include "_ssl_letsencrypt_dns_help_link.tpl" url="https://developers.cloudflare.com/fundamentals/api/get-started/create-token/" %}
        {% elseif provider == "route53" %}
            <li>{_ In Route 53 → Hosted zones, select the public zone and copy its hosted zone ID. _}</li>
            <li>{_ In IAM → Users, create a dedicated user. Grant _} <code>route53:ListResourceRecordSets</code> {_ and _} <code>route53:ChangeResourceRecordSets</code> {_ on _} <code>arn:aws:route53:::hostedzone/ZONE_ID</code>. {_ Replace ZONE_ID with the copied ID. Allow creation and deletion of TXT records. _}</li>
            <li>{_ Open the user’s Security credentials tab and choose Create access key. Copy the access key ID and secret access key before closing the page. _}</li>
            {% include "_ssl_letsencrypt_dns_help_link.tpl" url="https://docs.aws.amazon.com/IAM/latest/UserGuide/id-credentials-access-keys-update.html" %}
        {% elseif provider == "digitalocean" %}
            <li>{_ In the DigitalOcean control panel, open Account → API → Tokens and choose Generate New Token. _}</li>
            <li>{_ Name the token, set its expiration and choose Custom Scopes. Select _} <code>domain:create</code> {_ and _} <code>domain:delete</code>.</li>
            <li>{_ Generate the token and copy it immediately. DigitalOcean shows it only once. _}</li>
            {% include "_ssl_letsencrypt_dns_help_link.tpl" url="https://docs.digitalocean.com/reference/api/create-personal-access-token/" %}
        {% elseif provider == "hetzner" %}
            <li>{_ In Hetzner Console, open the project containing the DNS zone. Choose Security → API Tokens → Generate API Token. _}</li>
            <li>{_ Enter a description, select Read & Write and generate the token. Copy it before closing the dialog. Legacy DNS Console keys are unsupported. _}</li>
            {% include "_ssl_letsencrypt_dns_help_link.tpl" url="https://docs.hetzner.com/cloud/api/getting-started/generating-api-token/" %}
        {% elseif provider == "godaddy" %}
            <li>{_ Sign in to the GoDaddy Developer Portal. Open Personal Access Tokens and select Generate Token. _}</li>
            <li>{_ Name the token, choose an expiration date and grant _} <code>domains.dns:update</code>.</li>
            <li>{_ Choose Create Token and copy the personal access token. The v3 API requires this token instead of a classic key and secret. _}</li>
            {% include "_ssl_letsencrypt_dns_help_link.tpl" url="https://developer.godaddy.com/en/docs/api-users/auth/how-to" %}
        {% endif %}
    </ol>
    <p>
        {_ Save the zone, then use Test DNS to check access without requesting a certificate. Replace expiring credentials before renewal. _}
        {% if provider == "eurodns" %}
            <a href="https://docapi.eurodns.com/" target="_blank" rel="noopener noreferrer">{_ See the EuroDNS API documentation. _} ↗</a>
        {% endif %}
    </p>
</details>
