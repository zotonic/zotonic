{% extends "admin_base.tpl" %}

{% block title %} {_ Admin Backups _} {% endblock %}

{% block head_extra %}
    {% lib "css/admin-backup.css" %}
{% endblock %}

{% block content %}
    {% if m.admin.maintenance.holds.transfer as transfer %}
        {% include "_admin_backup_handover.tpl" transfer=transfer %}
    {% endif %}
    {% with m.acl.is_admin as is_editable %}
        <div class="admin-header">

            <h2>{_ Backups _}</h2>

            <p>
                {_ Backup and restore options for your content. _}
                {% if m.backup.directory as dir %}
                    <br>{_ Directory _}: <tt>{{ dir|escape }}</tt>
                {% endif %}
            </p>

        </div>

        <div class="row">
            <div class="col-lg-8 col-md-6">
                {% include "_admin_backup_widget_backup_now.tpl" %}

                <div class="widget">
                    <div class="widget-content">
                        {% live template="_admin_backup_list.tpl" topic="bridge/origin/model/backup/event/#"
                                is_filestore_enabled=is_filestore_enabled %}
                    </div>
                </div>
            </div>

            <div class="col-lg-4 col-md-6">
                {% if is_editable %}
                    {% if backup_config.ok and m.backup.allow_manual_backup %}
                        {% include "_admin_backup_transfer.tpl" %}
                    {% endif %}
                    {% include "_admin_backup_widget_config_export_panel.tpl" %}
                    {% include "_admin_backup_widget_config_backup_config.tpl" %}
                {% endif %}
            </div>
        </div>
    {% endwith %}
{% endblock %}
