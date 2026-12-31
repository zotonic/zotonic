{% if m.acl.is_admin and m.backup.allow_backup_download %}
    <p>{_ Have the destination ready. The link can be used once and expires in 10 minutes. _}</p>
    {% if is_move %}
        <p>{_ Use this link to relocate the site to a new server. Creating the link leaves this site running. When the destination starts the move, both sites enter maintenance mode. _}</p>
        <p class="alert alert-warning">{_ Anyone with this link can download the database, including configuration secrets, local media, queued mail with attachments and the selected private keys. _}</p>
        <form id="backup-move-share" method="post" action="postback">
            <h4>{_ Security files to share _}</h4>
            {% include "_backup_move_security.tpl" %}
            <p>{_ On the new server, open Backups, choose “Use a transfer link” and select a Move option. Verify the destination before choosing “Complete move”. The source will stay read-only. _}</p>
            <div class="modal-footer">
                {% button class="btn btn-default" type="button" action={dialog_close} text=_"Cancel" %}
                <button class="btn btn-warning" type="submit">{_ Create move link _}</button>
            </div>
        </form>
        {% wire id="backup-move-share" type="submit" postback=`backup_share_move` delegate=`controller_admin_backup` %}
    {% else %}
        <p>{_ Use this link to refresh another site, such as acceptance. The destination keeps its settings, security files, active modules, scheduled tasks and mail queue. _}</p>
        <form id="backup-copy-share" method="post" action="postback">
            <div class="checkbox">
                <label><input type="checkbox" name="read_only" value="1" checked aria-describedby="copy-pause-help">
                    {_ Make this site read-only during the copy _}
                </label>
            </div>
            <p class="help-block" id="copy-pause-help">{_ Visitors can still browse. Changes, scheduled tasks and outgoing email pause when the download starts and resume automatically when it ends. Existing maintenance stays in place. If you clear this option, media may change during the copy. _}</p>
            <p class="alert alert-warning">{_ Anyone with this link can download the database, local originals and stored previews. _}</p>
            <p>{_ On the destination, open Backups, choose “Use a transfer link” and select Copy. Review the destination site name before replacing its database. _}</p>
            <div class="modal-footer">
                {% button class="btn btn-default" type="button" action={dialog_close} text=_"Cancel" %}
                <button class="btn btn-primary" type="submit">{_ Create copy link _}</button>
            </div>
        </form>
        {% wire id="backup-copy-share" type="submit" postback=`backup_share` delegate=`controller_admin_backup` %}
    {% endif %}
{% endif %}
