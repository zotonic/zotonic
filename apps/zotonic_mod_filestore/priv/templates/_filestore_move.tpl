<div class="widget">
    <h3 class="widget-header">{_ Move existing files _}</h3>
    <div class="widget-content">

        {% with m.filestore.move_status as job %}
            {% if job.phase != "idle" %}
                <p class="alert {% if job.failed or job.reason %}alert-warning{% else %}alert-info{% endif %}">
                    <strong>{{ job.from|escape }} → {{ job.to|escape }}</strong>
                    {% if job.phase == "running" %}{_ Running _}{% elseif job.phase == "finished" %}{_ Finished _}{% else %}{_ Stopped _}{% endif %}
                    · {_ Moved _} {{ job.moved }} / {{ job.total }} · {_ Failed _} {{ job.failed }}
                    {% if job.reason %}({{ job.reason|escape }}){% endif %}
                    <a href="{% url admin_filestore %}">{_ Refresh progress _}</a>
                </p>
            {% endif %}
        {% endwith %}

        <p id="s3error-queue" class="alert alert-danger" role="alert" style="display:none">{_ Could not access the media location. Check its settings and permissions. _}</p>
        <p id="s3ok-queue" class="alert alert-success" role="status" style="display:none">{_ Local files will be queued for upload. Check the upload queue in Statistics. _}</p>
        <p id="s3ok-queue-local" class="alert alert-success" role="status" style="display:none">{_ Remote files will be queued for download. Check the download queue in Statistics. _}</p>

        <ul class="nav nav-tabs">
            <li class="active"><a href="#{{ #between }}" data-toggle="tab">{_ Between locations _}</a></li>
            <li><a href="#{{ #remote }}" data-toggle="tab">{_ To remote _}</a></li>
            <li><a href="#{{ #local }}" data-toggle="tab">{_ To local _}</a></li>
        </ul>
        <div class="tab-content">
            <div class="tab-pane active" id="{{ #between }}">
                <p class="help-block">
                    {_ Move registered media and previews. Each copy is verified before switching the file. Backups and default locations stay unchanged. Set the new media default first to direct new uploads there. _}
                </p>

                {% wire id="filestore-move"
                        type="submit"
                        postback=`filestore_move`
                        delegate=`filestore_admin`
                %}
                <form id="filestore-move" method="post" action="postback">
                    <div class="row">
                        <div class="col-md-6 form-group">
                            <label for="move-from" class="control-label">{_ From _}</label>
                            <select id="move-from" class="form-control" name="from" required>
                                {% include "_filestore_move_options.tpl" %}
                            </select>
                        </div>
                        <div class="col-md-6 form-group">
                            <label for="move-to" class="control-label">{_ To _}</label>
                            <select id="move-to" class="form-control" name="to" required>
                                {% include "_filestore_move_options.tpl" %}
                            </select>
                        </div>
                    </div>
                    <div class="form-group">
                        <div class="checkbox">
                            <label>
                                <input type="checkbox" name="delete_source" value="1">
                                {_ Queue deletion of verified originals using the configured deletion delay. _}
                            </label>
                        </div>
                        <p class="help-block">
                            {_ Leave unchecked for storage shared between sites or servers. _}
                        </p>
                    </div>
                    <div class="form-group form-actions">
                        <button type="submit" class="btn btn-primary" {% if m.filestore.is_read_only %}disabled{% endif %}>{_ Start move _}</button>
                    </div>
                </form>
            </div>

            {% with m.filestore.is_local_keep as keep %}
                <div class="tab-pane" id="{{ #remote }}">
                    {% if stores.media == "local" or (stores.media == "legacy" and not m.filestore.s3url) %}
                        <p class="help-block">{_ Select a remote location for new media in Storage defaults first. _}</p>
                    {% else %}
                        <p class="help-block">
                            {_ Queue all local media and previews for upload to the current media default: _}
                            <strong>{% if stores.media == "legacy" %}{_ Legacy storage location _}{% else %}{{ stores.media|escape }}{% endif %}</strong>
                        </p>
                        <p class="help-block">
                            {% if keep %}
                                <span class="glyphicon glyphicon-info-sign"></span> {_ Local files will be kept after upload. _}
                            {% else %}
                                <span class="glyphicon glyphicon-warning-sign"></span> {_ After upload, local files move into the cache and may be evicted. _}
                            {% endif %}

                            {% if not stores.upload_enabled and not stores.upload_disabled_globally and not m.filestore.is_read_only %}
                                {_ The media location needs read and upload permission. _}
                            {% endif %}
                        </p>
                        <div class="form-group form-actions">
                            <button id="queue-all" type="button" class="btn btn-primary" {% if not stores.upload_enabled %}disabled{% endif %}>
                                {{ keep|if:_"Copy all local files to remote":_"Move all local files to remote" }}
                            </button>
                            {% wire id="queue-all"
                                    action={confirm
                                        text=keep|if:_"Copy all local files to the default media location?":_"Move all local files to the default media location?"
                                        ok=keep|if:_"Copy files":_"Move files"
                                        is_danger
                                        postback={admin_filestore_queue is_to_cloud}
                                        delegate=`filestore_admin`
                                    }
                            %}
                        </div>
                    {% endif %}
                </div>

                <div class="tab-pane" id="{{ #local }}">
                    <p class="help-block">
                        {_ Download files from all remote locations. Make sure the server has enough free disk space. _}
                    </p>

                    <p class="help-block">
                        {% if keep %}
                            <span class="glyphicon glyphicon-info-sign"></span> {_ Remote files will be kept after download. _}
                        {% else %}
                            <span class="glyphicon glyphicon-warning-sign"></span> {_ After download, remote files are marked for deletion. Check the deletion policy and permissions before proceeding. _}
                        {% endif %}
                    </p>

                    <div class="form-group form-actions">
                        <button id="queue-local" type="button" class="btn btn-primary">
                            {{ keep|if:_"Copy all remote files to local":_"Move all remote files to local" }}
                        </button>
                        {% wire id="queue-local"
                                action={confirm
                                    text=keep|if:_"Copy all remote files to the server disk?":_"Move all remote files to the server disk?"
                                    ok=keep|if:_"Copy files":_"Move files"
                                    is_danger
                                    postback={admin_filestore_queue is_to_local}
                                    delegate=`filestore_admin`
                                }
                        %}
                    </div>
                </div>
            {% endwith %}
        </div>
    </div>
</div>
