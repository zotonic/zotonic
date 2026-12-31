{% if m.acl.is_admin and transfer_link %}
    {% if is_move %}
        <p class="alert alert-warning">
            {_ This move link grants access to configuration secrets and pending email with attachments. _}
            {% if security %}{_ It also grants access to the selected security files. _}{% endif %}
        </p>
    {% endif %}
    <p>{_ This private link works once and expires in 10 minutes. Share it only with the destination operator. _}</p>
    <input class="form-control" readonly autocomplete="off" aria-label="{_ Transfer link _}" value="{{ transfer_link|escape }}">
    <ol class="mt-3">
        <li>{_ Copy the link. On the destination, open Backups and choose “Use a transfer link”, or use the command line. _}</li>
        {% if is_move %}
            <li>{_ Select the source site, paste the link and choose a Move option. Check the storage and security settings before confirming. _}</li>
            <li>{_ Keep the source reachable. Verify the destination and mail routing before completing the move. _}</li>
        {% else %}
            <li>{_ Select the source site, paste the link and choose Copy. Check the destination site name before confirming. _}</li>
        {% endif %}
    </ol>
    <div class="modal-footer">
        {% button class="btn btn-default" action={dialog_close} text=_"Close" %}
    </div>
{% endif %}
