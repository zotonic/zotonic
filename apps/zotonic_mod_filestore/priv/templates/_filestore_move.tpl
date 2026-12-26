<div class="widget">
    <h3 class="widget-header">{_ Move existing files _}</h3>
    <div class="widget-content">
        {% if job.phase != "idle" %}
            <p class="alert {% if job.failed or job.reason %}alert-warning{% else %}alert-info{% endif %}">
                <strong>{{ job.from|escape }} → {{ job.to|escape }}</strong>
                {% if job.phase == "running" %}{_ Running _}{% elseif job.phase == "finished" %}{_ Finished _}{% else %}{_ Stopped _}{% endif %}
                · {_ Moved _} {{ job.moved }} / {{ job.total }} · {_ Failed _} {{ job.failed }}
                {% if job.reason %}({{ job.reason|escape }}){% endif %}
                <a href="{% url admin_filestore %}">{_ Refresh progress _}</a>
            </p>
        {% endif %}
        <p>{_ Move registered media and previews. Each copy is verified before switching the file. Backups and default locations stay unchanged. Set the new media default first to direct new uploads there. _}</p>
        {% wire id="filestore-move" type="submit" postback=`filestore_move` delegate=`filestore_admin` %}
        <form id="filestore-move" method="post" action="postback">
            <div class="row">
                <div class="col-md-6 form-group">
                    <label for="move-from">{_ From _}</label>
                    <select id="move-from" class="form-control" name="from" required>
                        {% include "_filestore_move_options.tpl" %}
                    </select>
                </div>
                <div class="col-md-6 form-group">
                    <label for="move-to">{_ To _}</label>
                    <select id="move-to" class="form-control" name="to" required>
                        {% include "_filestore_move_options.tpl" %}
                    </select>
                </div>
            </div>
            <div class="checkbox">
                <label><input type="checkbox" name="delete_source" value="1">
                    {_ Queue deletion of verified originals using the configured deletion delay. Leave unchecked for shared storage. _}
                </label>
            </div>
            <button type="submit" class="btn btn-primary" {% if m.filestore.is_read_only %}disabled{% endif %}>{_ Start move _}</button>
        </form>
    </div>
</div>
