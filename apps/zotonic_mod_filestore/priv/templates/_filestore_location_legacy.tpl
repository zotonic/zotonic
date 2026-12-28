{% if m.filestore.is_config_locked %}
    <div class="widget">
        <h3 class="widget-header">{_ Legacy storage location _}</h3>
        <div class="widget-content">
            <p class="alert alert-info"><span class="glyphicon glyphicon-info-sign"></span> {_ The cloud file store uses a global Zotonic configuration. The configuration cannot be changed here. _}</p>
            <p>{_ The configuration is: _}</p>

            <table class="table table-compact">
                <tr>
                    <td>{_ Service _}</td>
                    <td><b>{{ m.filestore.service|escape }}</b></td>
                </tr>
                <tr>
                    <td>{_ S3 Cloud Location _}</td>
                    <td><b>{{ m.filestore.s3url|escape }}</b></td>
                </tr>
                {% if m.filestore.service == "s3" %}
                    <tr>
                        <td>{_ S3 region _}</td>
                        <td><b>{{ m.filestore.s3region|default:_"Not set (Signature V2)"|escape }}</b></td>
                    </tr>
                {% endif %}
                <tr>
                    <td>{_ Is upload enabled? _}</td>
                    <td><b>{{ m.filestore.is_upload_enabled|if:_"Yes":_"No" }}</b></td>
                </tr>
                <tr>
                    <td>{_ Keep local files? _}</td>
                    <td>
                        <b>
                            {% if m.filestore.is_local_keep %}
                                {_ Yes, keep local files after upload _}
                            {% else %}
                                {_ No, local files are deleted after upload _}
                            {% endif %}
                        </b>
                    </td>
                </tr>
                <tr>
                    <td>{_ Extra deletion delay _}</td>
                    <td>
                        <b>
                            {% if m.filestore.delete_interval == '0' %}
                                {_ Immediately _}
                            {% elseif not m.filestore.delete_interval %}
                                {_ Never _}
                            {% else %}
                                {{ m.filestore.delete_interval|escape }}
                            {% endif %}
                        </b>
                </tr>
            </table>

            {% include "_filestore_test_location.tpl" name="legacy" %}
        </div>
    </div>
{% else %}
    <div class="widget">
        <h3 class="widget-header">{_ Legacy storage location _}</h3>
        <div class="widget-content">
            {% wire id="admin_filestore"
                type="submit"
                postback=`admin_filestore`
                delegate=`filestore_admin`
            %}
            <form name="admin_filestore" id="admin_filestore" method="POST" action="postback" class="form">
                <div class="form-group">
                    <label class="control-label" for="s3url">{_ Base URL _}</label>
                    <input type="text" id="s3url" name="s3url"
                        value="{{ m.filestore.s3url|escape }}" class="form-control"
                        placeholder="https://mybucket.s3.amazonaws.com/mysite"
                    />
                    {% validate id="s3url" type={format pattern="^(davs?:|webdavs?:|https?:|ftps?:)//.*$"} %}

                    <p class="help-block">
                        {_ For S3 the URL must start with <b><tt>https:</tt></b> or <b><tt>http:</tt></b> _}<br>
                        {_ For FTP the URL must start with <b><tt>ftps:</tt></b> or <b><tt>ftp:</tt></b> _}<br>
                        {_ For WebDAV the URL must start with <b><tt>webdavs:</tt></b> or <b><tt>webdav:</tt></b> _}
                    </p>
                </div>

                <div class="form-group" id="s3region-group">
                    <label class="control-label" for="s3region">{_ S3 region _}</label>
                    <input type="text" id="s3region" name="s3region" value="{{ m.filestore.s3region|escape }}"
                        class="form-control" placeholder="eu-west-1" aria-describedby="s3region-help" />
                    <p class="help-block" id="s3region-help">
                        {_ Enter the region supplied by your storage provider to use Signature V4. Leave empty to use legacy Signature V2. _}
                    </p>
                </div>
                {% javascript %}
                    const filestoreUrl = document.getElementById("s3url");
                    const regionGroup = document.getElementById("s3region-group");
                    const updateRegionVisibility = () => {
                        regionGroup.hidden = !/^https?:\/\//.test(filestoreUrl.value.trim());
                    };
                    filestoreUrl.addEventListener("input", updateRegionVisibility);
                    updateRegionVisibility();
                {% endjavascript %}

                <div class="form-group">
                    <label class="control-label" for="s3key">{_ S3 API Key or FTP/WebDAV username_}</label>
                    <input type="text" id="s3key" name="s3key" value="{{ m.filestore.s3key|escape }}" class="form-control" />
                </div>

                <div class="form-group">
                    <label class="control-label" for="s3secret">{_ S3 API Secret or FTP/WebDAV password _}</label>
                    <div class="input-group">
                        <input type="password" id="s3secret" name="s3secret" value="{{ m.filestore.s3secret|escape }}" class="form-control" />
                        {% include "_password_visibility.tpl" target_id="s3secret" %}
                    </div>
                </div>

                <div class="form-group">
                    <label class="checkbox">
                        <input type="checkbox" id="is_create_bucket" name="is_create_bucket">
                        {_ Try to create a private S3 bucket if the S3 bucket does not exist _}
                    </label>
                    <p class="help-block">{_ With FTP and WebDAV the directories are always created automatically. _}</p>
                </div>

                <p class="help-block">
                    {% if m.filestore.is_read_only %}
                        {_ Settings are saved without a write test while the file store is read-only. Verify access by downloading an existing file. _}
                    {% else %}
                        {_ Before the settings are saved they will be checked by uploading (and removing) a small file. _}
                    {% endif %}
                </p>

                <p id="s3ok" class="alert alert-success" style="display:none">
                    {% if m.filestore.is_read_only %}{_ Settings saved without a write test. _}{% else %}{_ Settings are working fine and are saved. _}{% endif %}
                </p>
                <p id="s3error" class="alert alert-danger" style="display:none">
                    {_ Could not access the service, double check your settings and try again. Make sure that API key has access rights to create and remove a (temporary) <code>-zotonic-filestore-test-file-</code> file. _}
                </p>

                <div class="form-group form-actions">
                    <button class="btn btn-primary" type="submit">{_ Save Settings _}</button>
                    {% if m.filestore.s3url %}
                        {% include "_filestore_test_location.tpl" name="legacy" %}
                    {% endif %}
                </div>
            </form>

            {% if m.filestore.s3url %}
                <hr>
                {% if stores.legacy_external %}
                    <p class="text-muted">
                        <span class="glyphicon glyphicon-info-sign"></span> {_ Legacy storage uses settings from configuration files and cannot be converted to a named storage location. _}
                    </p>
                {% else %}
                    <details>
                        <summary><strong>{_ Convert legacy storage to a named location _}</strong></summary>
                        <p>
                            <pre>{{ m.filestore.s3url|escape }}</pre>
                        </p>
                        <p>
                            {_ This transfers the saved credentials and replaces legacy in the media and backup defaults. Files stay in place. This site will stop inheriting the server’s legacy connection. _}
                        </p>
                        {% wire id="filestore-convert-legacy" type="submit" postback=`filestore_convert_legacy` delegate=`filestore_admin` %}
                        <form id="filestore-convert-legacy" method="post" action="postback">
                            <div class="form-group">
                                <label for="legacy-name" class="control-label">{_ New location name _}</label>
                                <input id="legacy-name" class="form-control" name="name" required maxlength="48" pattern="[a-z][a-z0-9_\-]*">
                                <p class="help-block">
                                    {_ Start with a lowercase letter. Use lowercase letters, digits, hyphens and underscores. The names legacy and local are reserved. _}
                                </p>
                            </div>
                            <div class="form-group form-actions">
                                <button type="submit" class="btn btn-primary">{_ Convert legacy storage _}</button>
                            </div>
                        </form>
                    </details>
                {% endif %}
            {% endif %}
        </div>
    </div>
{% endif %}
