{% if m.acl.use.mod_backup or m.acl.use.mod_admin_config %}
    {% if m.backup.unreadable_host as storage_host %}
        <p class="alert alert-danger">{_ Transfer stopped. Configure read access to remote originals and previews on _} <strong>{{ storage_host|escape }}</strong> {_ before retrying. _}</p>
    {% endif %}
    {% if m.backup.last_transfer as stats %}
        <p>
            <strong>{_ Local media in the last successful transfer _}</strong> ({{ stats.finished|date:"Y-m-d H:i:s" }})<br>
            {_ Files reused _} {{ stats.reused_files }} ({{ stats.reused_bytes }} {_ bytes _})<br>
            {_ Files downloaded _} {{ stats.downloaded_files }} ({{ stats.downloaded_bytes }} {_ bytes _})
            {% if stats.is_move %}
                <br>{_ Security files installed _}
                {% if stats.security %}{{ stats.security|join:", "|escape }}{% else %}{_ None _}{% endif %}
            {% endif %}
        </p>
    {% endif %}
    <table class="table">
        <thead>
            <tr>
                <th width="100%">{_ Date _}</th>
            </tr>
        </thead>

        <tbody>
            {% for backup in m.backup.list_backups %}
                <tr>
                    <td>
                        <div class="pull-right">
                            {% if backup.is_running %}
                                <span class="label label-info">{_ this backup is in progress _}</span>
                            {% else %}
                                {% if backup.is_encrypted %}
                                    <span class="label label-info">{_ Encrypted _}</span>
                                {% endif %}

                                {% if m.backup.allow_backup_download %}
                                    {% if backup.is_files_present %}
                                        <a {% if backup.is_encrypted %}
                                               href="{% url backup_download star=backup.name++".tar.gz.enc" %}"
                                           {% else %}
                                                href="{% url backup_download star=backup.name++".tar.gz" %}"
                                           {% endif %}
                                           download class="btn btn-default btn-xs">{_ download files _}</a>
                                    {% endif %}

                                    {% if backup.is_database_present %}
                                        <a {% if backup.is_encrypted %}
                                               href="{% url backup_download star=backup.name++".sql.gz.enc" %}"
                                           {% else %}
                                               href="{% url backup_download star=backup.name++".sql.gz" %}"
                                           {% endif %}
                                           download class="btn btn-default btn-xs">{_ download database _}</a>
                                    {% endif %}
                                {% endif %}
                            {% endif %}
                        </div>

                        {{ backup.timestamp|date:_"Y-m-d H:i – l" }}

                        {% if backup.name|match:"-w[0-9]$" %}
                            <span class="text-muted">– {_ weekly backup _}</span>
                        {% endif %}

                        {% if backup.is_transfer_rollback %}
                            <span class="label label-info">{_ Local transfer recovery _}</span>
                            <p class="help-block">{_ Includes only media changes from the transfer. Keep the local archive and backup directory together for recovery. _}</p>
                        {% elseif is_filestore_enabled %}
                            <br>
                            {% if backup.is_filestore_uploaded %}
                                <span class="label label-success">
                                    {_ Uploaded to filestore _}
                                </span>
                            {% else %}
                                <span class="label label-warning">
                                    {_ Not uploaded to filestore _}
                                </span>
                            {% endif %}
                        {% endif %}
                    </td>
                </tr>
            {% empty %}
                <tr>
                    <td>
                        {_ No backups present. _}
                    </td>
                </tr>
            {% endfor %}
        </tbody>
    </table>
{% endif %}
