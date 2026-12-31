<option value="legacy" {% if selected == "legacy" %}selected{% endif %}>{_ Legacy storage location _}{% if not m.filestore.s3url %} ({_ not configured _}){% endif %}</option>
<option value="local" {% if selected == "local" %}selected{% endif %}>{_ Local disk only _}</option>
{% for loc in stores.locations %}
    <option value="{{ loc.name|escape }}" {% if selected == loc.name %}selected{% endif %}>{{ loc.name|escape }} — {{ loc.url|escape }}</option>
{% endfor %}
