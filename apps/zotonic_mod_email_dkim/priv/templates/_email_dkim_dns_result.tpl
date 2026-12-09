{% if result == `ok` %}
    <p class="alert alert-success">{_ The authoritative DNS record matches this site's DKIM key. _}</p>
{% else %}
    <p class="alert alert-warning">
        {% if result[2] == `missing` %}
            {_ No DKIM TXT record was found. Add the DNS record shown above. _}
        {% elseif result[2] == `mismatch` %}
            {_ The DNS record does not match this site's DKIM key. Check the name and value shown above. _}
        {% elseif result[2] == `multiple` %}
            {_ More than one TXT record was found. Publish a single DKIM record for this selector. _}
        {% elseif result[2] == `eacces` %}
            {_ You do not have permission to check the DKIM configuration. _}
        {% else %}
            {_ The DNS check could not be completed. Please try again later. _}
        {% endif %}
    </p>
{% endif %}
