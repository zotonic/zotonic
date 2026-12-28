<div class="widget">
    <div class="widget-content">
        <h3>{_ Copy or move a site _}</h3>
        <p><strong>{_ Copy _}</strong> — {_ Keep the destination’s database settings, active modules and scheduled tasks. Leave queued mail on the source. Use this to refresh acceptance from production. _}</p>
        <p><strong>{_ Move _}</strong> — {_ Take over the source settings, secrets, active modules, scheduled tasks and pending mail, including retries and attachments. Both sites pause automatically. Copy safeguards do not apply, even across environments. _}</p>
        <p>{_ Both operations keep this server’s environment and configuration files. Copy keeps all security files. Remote files stay in place. _}</p>
        <details>
            <summary>{_ How local media transfer works _}</summary>
            <p>{_ Zotonic reuses originals and stored previews when the path, size and SHA-256 checksum match. It downloads missing or changed files in parallel and regenerates resized images on demand. _}</p>
            <p>{_ The destination keeps a local recovery record of new and replaced files. It uses hard links for replaced files when possible. Keep a separate full media backup. _}</p>
        </details>
        {% if has_remote_media %}
            <p>{_ A copy from production to another environment protects shared storage locations. Legacy storage or missing location information makes the whole file store read-only. Check Cloud File Store after the copy. _}</p>
        {% endif %}
        {% if m.backup.allow_backup_download %}
            <p>{_ For a consistent copy, enable read-only mode on the source first. Share only with a trusted destination. _}</p>
            {% button class="btn btn-default" text=_"Create copy link" postback=`backup_share` delegate=`controller_admin_backup` %}
            <form id="backup-move-share" method="post" action="postback">
                <h4>{_ Create a move link _}</h4>
                <p>{_ Anyone with this link can download the selected private keys and secrets. Only share it with the trusted operator of the new server. _}</p>
                {% include "_backup_move_security.tpl" %}
                <button class="btn btn-warning" type="submit">{_ Create move link _}</button>
            </form>
            {% wire id="backup-move-share" type="submit" postback=`backup_share_move` delegate=`controller_admin_backup` %}
        {% endif %}

        {% if transfer_sources %}
            <hr>
            <form id="backup-pull" method="post" action="postback" autocomplete="off">
                <p>{_ Only import SQL from a trusted source. Choose the operation that matches the link. Zotonic backs up this site before replacing its database, including users, and updating local media. _}</p>
                <div class="form-group">
                    <label for="backup-mode">{_ Operation _}</label>
                    <select id="backup-mode" name="transfer_mode" class="form-control">
                        <option value="copy">{_ Copy — keep destination settings _}</option>
                        <option value="move">{_ Move — use source settings and storage _}</option>
                        <option value="move_keep_storage">{_ Move — keep destination named storage locations _}</option>
                    </select>
                    <p class="help-block">{_ Keeping storage preserves this site’s named locations, credentials, permissions and defaults for media and backups. Check access to the original files before moving. _}</p>
                </div>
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
                <div class="form-group">
                    <label for="confirm-site">{_ Type the destination site name _} <strong>{{ m.site.site|escape }}</strong> ({{ m.site.hostname|escape }}, {{ m.site.environment|escape }})</label>
                    <input id="confirm-site" name="confirm_site" class="form-control" required>
                </div>
                <details>
                    <summary>{_ Security files for Move _}</summary>
                    <p>{_ Clear all options to keep the destination’s security files. Only files authorized by the source are available. Copy ignores these options. _}</p>
                    {% include "_backup_move_security.tpl" %}
                </details>
                <p>{_ Before moving, keep the destination’s original backup password in a separate secure place for recovery. _}</p>
                <p>{_ For a move, verify the destination and check mail routing before completing the handover. Pending mail from both sites can then go out. Keep the source reachable until completion. It will stay read-only. _}</p>
                <button class="btn btn-danger" type="submit">{_ Back up and replace this site _}</button>
            </form>
            {% wire id="backup-pull" type="submit" postback=`backup_pull` delegate=`controller_admin_backup` %}
        {% else %}
            <p class="help-block">{_ To receive a copy here, configure trusted hostnames in the site configuration _} (<code>backup_transfer_sources</code>) {_ or use the command line. _}</p>
        {% endif %}
    </div>
</div>
