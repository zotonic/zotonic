{% with m.admin_note.rsc[id] as note %}
    {% if note %}
        <div class="alert alert-warning">
            <button type="button" id="rsc-note-btn" class="btn btn-default btn-xs pull-right">{_ Edit note _}</button>
            <small>
                {_ Admin note _} · {{ note.modified|date:"Y-m-d H:i" }}
                {% if note.modifier_id %}{_ by _} {% include "_name.tpl" id=note.modifier_id %}{% endif %}
            </small>
            <div>{{ note.note|escape_link }}</div>
        </div>
    {% else %}
        <button type="button" id="rsc-note-btn" class="btn btn-default btn-xs">+ {_ Admin note _}</button>
    {% endif %}
    {% wire id="rsc-note-btn"
        action={dialog_open
            title=note|if:_"Edit note":_"Add note"
            template="_dialog_admin_rsc_note.tpl"
            id=id
        }
    %}
{% endwith %}
