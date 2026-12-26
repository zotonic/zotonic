<div class="row">
    <div class="col-md-6">
        <div class="widget">
            <h3 class="widget-header">{_ Storage locations _}</h3>
            <div class="widget-content">
                <p>{_ Each location has its own credentials and permissions. Existing files keep their recorded URL. Use separate buckets or non-overlapping directories. _}</p>
                {% if m.filestore.s3url %}
                    {% if stores.legacy_external %}
                        <p>{_ Legacy storage uses settings from configuration files and cannot be converted here. _}</p>
                    {% else %}
                        <details>
                            <summary><strong>{_ Convert legacy storage to a named location _}</strong></summary>
                            <p>{{ m.filestore.s3url|escape }}</p>
                            <p>{_ This transfers the saved credentials and replaces legacy in the media and backup defaults. Files stay in place. _}</p>
                            {% wire id="filestore-convert-legacy" type="submit" postback=`filestore_convert_legacy` delegate=`filestore_admin` %}
                            <form id="filestore-convert-legacy" method="post" action="postback">
                                <div class="form-group">
                                    <label for="legacy-name">{_ New location name _}</label>
                                    <input id="legacy-name" class="form-control" name="name" required maxlength="48" pattern="[a-z][a-z0-9_\-]*">
                                    <p class="help-block">{_ Start with a lowercase letter. Use lowercase letters, digits, hyphens and underscores. The names legacy and local are reserved. _}</p>
                                </div>
                                <button type="submit" class="btn btn-primary">{_ Convert legacy storage _}</button>
                            </form>
                        </details>
                        <hr>
                    {% endif %}
                {% endif %}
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
                        {% include "_filestore_location_form.tpl" location=loc %}
                        {% button text=_"Remove location" class="btn btn-danger btn-sm"
                            action={confirm text=_"Remove these credentials? Remote files will stay in place."
                                is_danger postback={filestore_remove name=loc.name} delegate=`filestore_admin`} %}
                    </details>
                    <hr>
                {% endfor %}
                <details>
                    <summary><strong>{_ Add storage location _}</strong></summary>
                    {% include "_filestore_location_form.tpl" %}
                </details>
                <p class="help-block">{_ Saving a location does not write a test file. Verify access before switching defaults. Site-wide read-only mode always blocks uploads and remote deletions. _}</p>
            </div>
        </div>
    </div>
    <div class="col-md-6">
        <div class="widget">
            <h3 class="widget-header">{_ Storage defaults _}</h3>
            <div class="widget-content">
                {% wire id="filestore-defaults" type="submit" postback=`filestore_defaults` delegate=`filestore_admin` %}
                <form id="filestore-defaults" method="post" action="postback">
                    <div class="form-group">
                        <label for="store-media">{_ New media _}</label>
                        <select id="store-media" name="media" class="form-control">
                            {% include "_filestore_options.tpl" selected=stores.media %}
                        </select>
                        <p class="help-block">{_ Automatic media uploads require both read and upload permission. Changing defaults does not move files. Pending uploads use the new default. _}</p>
                    </div>
                    <div class="form-group">
                        <label for="store-backup">{_ Backups _}</label>
                        <select id="store-backup" name="backup" class="form-control">
                            {% include "_filestore_options.tpl" selected=stores.backup %}
                        </select>
                        <p class="help-block">{_ Backups use the backup directory at this location. Allow uploads for publishing backups and reads for restoring them. _}</p>
                    </div>
                    {% include "_filestore_policy.tpl" %}
                    <button class="btn btn-primary" type="submit">{_ Save storage defaults _}</button>
                </form>
            </div>
        </div>
    </div>
</div>
{% if stores.locations %}
    {% include "_filestore_move.tpl" job=m.filestore.move_status %}
{% endif %}
