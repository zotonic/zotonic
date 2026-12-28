<div class="widget">
    <h3 class="widget-header">{_ Storage locations _}</h3>
    <div class="widget-content">
        <p>{_ Each location has its own credentials and permissions. Existing files keep their recorded URL. Use separate buckets or non-overlapping directories. _}</p>

        {% for loc in stores.locations %}
            {% if loc.protected %}
                <p class="alert alert-info" role="status">
                    <strong>{{ loc.name|escape }}</strong>
                    {_ Uploads and deletions were disabled after a copy from production. Keep this location read-only while production uses it. _}
                </p>
            {% endif %}
            <details>
                <summary>
                    <strong>{{ loc.name|escape }}</strong>
                    <span class="text-muted">{{ loc.url|escape }}</span>
                    {% if loc.read %}<span class="label label-default">{_ Read _}</span>{% endif %}
                    {% if loc.upload %}<span class="label label-default">{_ Upload _}</span>{% endif %}
                    {% if loc.delete %}<span class="label label-default">{_ Delete _}</span>{% endif %}
                </summary>

                {% include "_filestore_location_form.tpl" location=loc credentials=m.filestore.location_credentials[loc.name] %}
            </details>
            <hr>
        {% endfor %}

        {% if not m.filestore.is_config_locked %}
            {% button text=_"Add storage location"
                      class="btn btn-primary"
                      action={dialog_open
                          title=_"Add storage location"
                          template="_filestore_location_form.tpl"
                      }
            %}
        {% endif %}

        <p class="help-block">{_ For existing locations, Test location uses the saved settings to upload, read and delete a temporary file. If a location restricts any of these operations, you can confirm an exception for this test only. _}</p>
    </div>
</div>
