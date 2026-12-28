{% extends "admin_base.tpl" %}

{% block title %}{_ Cloud File Store Configuration _}{% endblock %}

{% block content %}
    {% if m.filestore.is_read_only %}
        <p class="alert alert-info" role="status">
            {_ The cloud file store is read-only. Downloads are available; uploads, remote deletion and write-based settings tests are disabled. _}
        </p>
    {% endif %}

    {% if m.filestore.is_read_only and m.filestore.read_only_after_restore %}
        <p class="alert alert-warning" role="status">
            {_ A copy from production made the whole file store read-only because the shared locations could not be identified safely. Check legacy storage, credentials and queued operations before allowing writes. _}
        </p>
    {% endif %}

    {% include "_filestore_health.tpl" %}
    {% include "_filestore_prolonged_errors.tpl" %}

    <div class="admin-header">
        <h2>{_ Cloud File Store Configuration _}</h2>

        <p>{_ Zotonic can store uploaded and resized files in the cloud. Here you can configure the location and access keys for the cloud service. _}</p>

        <p>{_ Currently Zotonic supports FTP, WebDAV and services that are compatible with the S3 file services API. These include: _}</p>

        <ul>
            <li>
                <a target="_blank" href="https://european-alternatives.eu/alternative-to/amazon-s3">European Block Storage providers <span class="glyphicon glyphicon-new-window"></span></a>
            </li>
        </ul>

        <p>{_ If you use an FTP server then that server MUST support FTPS (secure ftp) _}</p>

        <p>{_ With WebDAV the username and password are transfered in the clear, so ensure that you use <tt>webdavs:</tt> URLs (which makes use of https). _}</p>
    </div>

    {% if m.acl.is_admin %}
        {% with m.filestore.locations as stores %}
            <div class="row">
                <div class="col-md-6">
                    {% include "_filestore_locations.tpl" stores=stores %}
                    {% include "_filestore_location_legacy.tpl" stores=stores %}
                </div>

                <div class="col-md-6">
                    {% include "_filestore_stats.tpl" %}
                    {% include "_filestore_storage_defaults.tpl" %}
                    {% include "_filestore_move.tpl" %}
                </div>
            </div>
        {% endwith %}
    {% else %}
        <p class="alert alert-danger">
            {_ You are not allowed to change these settings. _}
        </p>
    {% endif %}

{% endblock %}
