{% if m.acl.is_admin and transfer_link %}
    {% if is_move %}
        <p class="alert alert-warning">{_ This move link includes database configuration secrets, scheduled tasks and pending email with attachments. Only use it to relocate this site. _}</p>
        {% if security %}<p>{_ This link also authorizes downloading the selected security files. _}</p>{% endif %}
    {% endif %}
    <p>{_ Copy this private link to the destination’s Backup page or CLI within 10 minutes. Anyone with the link can download the database, local originals and stored previews once. _}</p>
    <input class="form-control" readonly autocomplete="off" aria-label="{_ Transfer link _}" value="{{ transfer_link|escape }}">
{% endif %}
