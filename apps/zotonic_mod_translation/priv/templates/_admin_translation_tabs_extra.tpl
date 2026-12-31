{# Called from _admin_translation_tabs.tpl - Appends to the language tabs on top of the edit window #}
{% if top or button %}
    {% if top %}
        <li class="tab-action">
            <a href="#" role="button" id="language-add" aria-label="{_ Add a new language or change languages. _}" title="{_ Add a new language or change languages. _}">
                {# The Font Awesome 4 translate icon is unreadable at this size #}
                <svg width="26" height="18" viewBox="0 0 35 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" style="vertical-align: middle" aria-hidden="true"><path d="M4 5h7M9 3v2c0 4.4-2.2 8-5 8M5 9c0 2.1 3 3.9 6.7 4M12 20l4-9 4 9M19.1 18h-6.2M29 4v8M25 8h8"/></svg>
            </a>
        </li>
    {% else %}
        <a class="btn btn-primary" href="#" role="button" id="language-add" aria-label="{_ Add a new language or change languages. _}" title="{_ Add a new language or change languages. _}">
            {_ Translate _}
        </a>
    {% endif %}

    {% javascript %}
        $('#language-add').on('click', (e) => {
            e.preventDefault();
            z_editor_save($('body'));

            const active = $('#rscform .language-tabs li.active').attr('lang');
            const enabled = [];
            const langs = $('input[name="language[]"]:checked');
            for (let i=0; i<langs.length; i++) {
                enabled.push(langs.get(i).value);
            }
            z_event("language-add", { language: active, enabled: enabled });
        });
    {% endjavascript %}

    {% wire name="language-add"
            action={dialog_open
                title=_"Translate"
                template="_dialog_rsc_language.tpl"
                id=id
            }
    %}

    {% if top %}
        <li class="tab-action">
            <a id="{{ #showtexts }}" href="{% url admin_translation_texts id=id close=1 qargs=%{"in": tree_id|default:q["in"]|default:((id.is_a.menu or id.is_a.collection)|if:id:undefined)} %}" target="_showtexts"
               aria-label="{_ Show translations _}" title="{_ Show all translated texts in a new tab. _}">
                <span class="translation-action-label">{_ Show translations _}</span> <span class="fa fa-external-link"></span>
            </a>
        </li>
    {% endif %}
{% endif %}
