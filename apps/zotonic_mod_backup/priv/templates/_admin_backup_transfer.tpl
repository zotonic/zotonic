<section class="widget backup-transfer" aria-labelledby="backup-transfer-title">
    <h3 class="widget-header" id="backup-transfer-title">{_ Copy or move a site _}</h3>
    <div class="widget-content">
        <p><strong>{_ Copy _}</strong> — {_ Refresh another site, such as acceptance. It keeps its own settings, security files, active modules, tasks and mail queue. _}</p>
        <p><strong>{_ Move _}</strong> — {_ Relocate this site to a new server. Both sites pause while the destination takes over settings, modules, tasks and pending mail. _}</p>

        {% if m.backup.allow_backup_download %}
            <div class="d-flex flex-wrap gap-2 mb-3">
                {% button class="btn btn-default" text=_"Create copy link…"
                    action={dialog_open title=_"Create a copy link" template="_dialog_backup_share.tpl"} %}
                {% button class="btn btn-default" text=_"Create move link…"
                    action={dialog_open title=_"Create a move link" template="_dialog_backup_share.tpl" is_move=true} %}
            </div>
        {% endif %}

        <details>
            <summary><strong>{_ Use a transfer link _}</strong></summary>
            {% if transfer_sources %}
                <form id="backup-pull" method="post" action="postback" autocomplete="off">
                    <p>{_ This server keeps its environment and configuration files. Only import a database from a trusted source. _}</p>
                    <div class="form-group">
                        <label for="backup-source">{_ Source site _}</label>
                        <select id="backup-source" name="source_host" class="form-control" required>
                            {% for host in transfer_sources %}
                                <option value="{{ host|escape }}">{{ host|escape }}</option>
                            {% endfor %}
                        </select>
                    </div>
                    <div class="form-group">
                        <label for="backup-link">{_ Transfer link _}</label>
                        <input id="backup-link" name="transfer_link" type="password" class="form-control" autocomplete="new-password" required>
                    </div>
                    <fieldset class="form-group">
                        <legend>{_ Choose the operation that matches the link _}</legend>
                        <div class="radio">
                            <label><input type="radio" name="transfer_mode" value="copy" checked>
                                <strong>{_ Copy _}</strong> — {_ Keep this site’s settings and storage. _}
                            </label>
                        </div>
                        <div class="radio">
                            <label><input type="radio" name="transfer_mode" value="move">
                                <strong>{_ Move _}</strong> — {_ Use the source settings and storage. _}
                            </label>
                        </div>
                        <div class="radio">
                            <label><input type="radio" name="transfer_mode" value="move_keep_storage">
                                <strong>{_ Move _}</strong> — {_ Use the source settings but keep this site’s named storage locations. _}
                            </label>
                        </div>
                    </fieldset>
                    <p class="backup-keep-storage">{_ This keeps local storage credentials, permissions and defaults for media and backups. _}</p>
                    <div class="backup-move-options">
                        <p class="alert alert-warning">{_ Move skips Copy safeguards, even across environments. Save this site’s original backup password separately for recovery. _}</p>
                        <details class="form-group">
                            <summary>{_ Security files to install _}</summary>
                            <p>{_ Only files shared by the source are available. Clear all options to keep this site’s keys. _}</p>
                            {% include "_backup_move_security.tpl" %}
                        </details>
                        <p>{_ Keep the source reachable until handover. Check mail routing before completing the move. Both queues can then send mail, including retries. The source stays read-only. _}</p>
                    </div>
                    <p>{_ Zotonic reuses unchanged originals and stored previews, downloads missing or changed files in parallel and regenerates resized images on demand. _}</p>
                    <p>{_ Remote files stay in place. If you keep this site’s storage settings, make sure it can read the source originals and previews. _}</p>
                    {% if has_remote_media %}
                        <p class="backup-copy-options">{_ When copying from production to another environment, Zotonic makes shared locations read-only. With legacy storage or missing location information, the whole file store becomes read-only. Check Cloud File Store after the copy. _}</p>
                    {% endif %}
                    <p class="alert alert-danger">{_ Zotonic backs up this site, then replaces its database, including users, and updates local media. Recovery covers only new and replaced files. Keep a separate full media backup. _}</p>
                    <div class="form-group">
                        <label for="confirm-site">{_ Type the destination site name _} <code>{{ m.site.site|escape }}</code></label>
                        <p id="backup-destination" class="help-block">{{ m.site.hostname|escape }} · {{ m.site.environment|escape }}</p>
                        <input id="confirm-site" name="confirm_site" class="form-control" aria-describedby="backup-destination" required>
                    </div>
                    <button class="btn btn-danger" type="submit">{_ Back up and replace this site _}</button>
                </form>
                {% wire id="backup-pull" type="submit" postback=`backup_pull` delegate=`controller_admin_backup` %}
            {% else %}
                <p>{_ To copy or move a site to this server using Admin, add the trusted source site’s hostname to _} <code>backup_transfer_sources</code>. {_ You can also use the command line. _}</p>
            {% endif %}
        </details>
    </div>
</section>
