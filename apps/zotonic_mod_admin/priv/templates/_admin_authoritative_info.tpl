{% if id.is_visible and not id.is_authoritative %}
    {% with id.uri|parse_url as source %}
        <button type="button" class="edit-source" id="non-authoritative" aria-haspopup="dialog"
                {% if source.host %}aria-label="{% trans "Imported from {host}" host=source.host|escape %}"{% endif %}
                title="{_ View the original page and import details _}">
            <span class="fa fa-globe" aria-hidden="true"></span>
            {% if source.host %}
                {{ source.host|escape }}
            {% else %}
                {_ Imported page _}
            {% endif %}
        </button>
        {% wire id="non-authoritative" action={dialog_open
            title=_"Imported page"
            template="_dialog_admin_edit_source.tpl"
            id=id
        } %}
    {% endwith %}
{% endif %}
