<option value="">{_ Select a location _}</option>
{% if m.filestore.s3url %}<option value="legacy">{_ Legacy storage location _}</option>{% endif %}
{% for loc in stores.locations %}
    <option value="{{ loc.name|escape }}">{{ loc.name|escape }} — {{ loc.url|escape }}</option>
{% endfor %}
