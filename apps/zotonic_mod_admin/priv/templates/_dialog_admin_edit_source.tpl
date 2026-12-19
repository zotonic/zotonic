{% if id.is_visible and not id.is_authoritative %}
    <div class="modal-body">
        <p>{_ This page was imported from another website. _}</p>
        {% if id.uri|sanitize_url as uri %}
            <p class="admin-word-break">
                <a href="{{ uri|escape }}" target="_blank" rel="noopener noreferrer">
                    {{ uri|escape }} <span class="fa fa-external-link" aria-hidden="true"></span>
                </a>
            </p>
        {% endif %}
        {% if id.is_editable %}
            {% all include "_admin_rsc_import_status.tpl" id=id %}
        {% endif %}
    </div>
    <div class="modal-footer">
        {% button class="btn btn-default" text=_"Close" action={dialog_close} %}
        {% if id.is_editable %}
            <button type="button" class="btn btn-primary" id="{{ #refresh }}">{_ Fetch new version _}…</button>
            {% wire id=#refresh postback={import_options id=id} delegate=`z_admin_rsc_import` %}
        {% endif %}
    </div>
{% endif %}
