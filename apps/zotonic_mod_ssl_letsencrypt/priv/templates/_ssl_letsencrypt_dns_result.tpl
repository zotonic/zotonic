<div role="status" class="alert {% if test.check == `running` %}alert-info{% elseif test.check == `visible` and test.cleanup == `ok` %}alert-success{% else %}alert-warning{% endif %}">
    {% if test.checked_at %}
        <strong>{_ Daily DNS check failed _}</strong> &mdash; {{ test.checked_at|timesince }}<br>
    {% endif %}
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
