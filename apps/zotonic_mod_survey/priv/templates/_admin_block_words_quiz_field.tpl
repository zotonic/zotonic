{# One field with correct words of a short or long answer, and its points. #}
<div class="survey-answer-option survey-words-field">
    {# push new entry #}
    <input type="hidden" name="blocks[].test_answers[]." value="">
    <a href="#delete-answer" class="btn btn-sm" aria-label="{_ Delete field _}"><span class="fa fa-trash"></span></a>
    <input type="number" min="0" step="1" class="form-control" name="blocks[].test_answers[].points_int" value="{{ ans.points_int }}" placeholder="1" aria-label="{_ Points _}">
    <div>
        {% for code,lang in widget_languages|default:m.translation.language_list_editable %}
            {% if lang.is_template %}<template class="edit-language-template" data-language="{{ code }}">{% endif %}
            <div class="widget-content-lang-{{ code }}" {% if code != edit_language %}style="display:none"{% endif %}>
                <input type="text" class="form-control" name="blocks[].test_answers[].words${{ code }}" value="{{ ans.words[code] }}" placeholder="{_ word, another word, a short phrase _} ({{ code }})" aria-label="{_ Words or phrases _} ({{ code }})">
            </div>
            {% if lang.is_template %}</template>{% endif %}
        {% endfor %}
    </div>
</div>
