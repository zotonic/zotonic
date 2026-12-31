{% if not m.filestore.is_config_locked or stores.upload_disabled_globally %}
<div class="widget">
    <h3 class="widget-header">{_ Storage defaults _}</h3>
    <div class="widget-content">
        {% if stores.upload_disabled_globally %}
            <p class="alert alert-warning" role="status">
                {_ Media uploads are paused for all sites in the server configuration. The selected destination is saved. Queued uploads can resume when the server allows uploads again. Backups are unaffected. _}
            </p>
        {% endif %}
        {% if not m.filestore.is_config_locked %}
            {% wire id="filestore-defaults" type="submit" postback=`filestore_defaults` delegate=`filestore_admin` %}
            <form id="filestore-defaults" method="post" action="postback">
                <div class="form-group">
                    <label for="store-media" class="control-label">{_ New media _}</label>
                    <select id="store-media" name="media" class="form-control">
                        {% include "_filestore_options.tpl" selected=stores.media %}
                    </select>
                    <p class="help-block">{_ Choose Local disk only to keep media on this server. A remote location with read and upload permission enables automatic uploads. Pending uploads use the new destination. _}</p>
                </div>

                <div class="form-group">
                    <label for="store-backup" class="control-label">{_ Backups _}</label>
                    <select id="store-backup" name="backup" class="form-control">
                        {% include "_filestore_options.tpl" selected=stores.backup %}
                    </select>
                    <p class="help-block">{_ Backups use the backup directory at this location. Publishing backups requires read and upload permissions. Restoring backups requires read permission. _}</p>
                </div>

                {% include "_filestore_policy.tpl" %}

                <div class="form-group form-actions">
                    <button class="btn btn-primary" type="submit">{_ Save storage defaults _}</button>
                </div>
            </form>
        {% endif %}
    </div>
</div>
{% endif %}
