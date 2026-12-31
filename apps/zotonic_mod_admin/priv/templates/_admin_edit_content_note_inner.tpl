{% with m.admin_note.rsc[id].note|trim as note %}
    <button type="button" class="btn btn-default{% if note %} has-note{% endif %}" id="rsc-note-btn"
            aria-label="{% if note %}{_ Edit note _}{% else %}{_ Add note _}{% endif %}"
            {% if note %}aria-describedby="edit-note-text"{% endif %}
            title="{% if note %}{{ note|escape }}{% else %}{_ Add note _}{% endif %}">
        {% if not note %}
            <svg class="edit-note-add" width="18" height="18" viewBox="0 0 18 18" fill="none" stroke="currentColor" stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true" focusable="false">
                <path d="M14 7.5V5.5L10.5 2H4a1 1 0 0 0-1 1v12a1 1 0 0 0 1 1h4M10.5 2v3.5H14M5.5 8.5H9M5.5 11.5h2M13 10v6M10 13h6"/>
            </svg>
        {% else %}
            <span class="fa fa-file-text-o" aria-hidden="true"></span>
            <strong>{_ Admin note _}</strong>
            <span id="edit-note-text" dir="auto">{{ note|escape }}</span>
            <span class="fa fa-pencil" aria-hidden="true"></span>
        {% endif %}
    </button>
    {% if note %}
        <button type="button" class="edit-note-toggle" aria-expanded="false"
                aria-controls="edit-note-text" aria-label="{_ Show full note _}" hidden>
            <span class="fa fa-angle-down" aria-hidden="true"></span>
        </button>
    {% endif %}
    {% wire id="rsc-note-btn"
        action={dialog_open
            title=note|if:_"Edit note":_"Add note"
            template="_dialog_admin_rsc_note.tpl"
            id=id
        }
    %}
{% endwith %}
