{# Thurstone test answer #}
<tr id="{{ #r }}" class="survey-answer-option">
    <td>
        {# push new answer entry #}
        <input type="hidden" name="blocks[].answers[]." value="">
        <a href="#delete-answer" class="btn btn-sm" aria-label="{_ Delete answer _}"><span class="fa fa-trash"></span></a>
    </td>

    <td class="test-controls" {% if not blk.is_test %}style="display: none"{% endif %}>
        <label class="checkbox">
            <input type="checkbox" class="checkbox" aria-label="{_ Correct answer _}" value="1"
                   name="blocks[].answers[].is_correct"
                   {% if ans.is_correct %}checked{% endif %}>
            &nbsp;
        </label>
    </td>
    <td class="test-controls" {% if not blk.is_test %}style="display: none"{% endif %}>
        <input type="number" class="form-control" value="{{ ans.points_int }}"
               name="blocks[].answers[].points_int" style="width: 5ch">
    </td>
    <td>
        <input type="text" class="form-control" value="{{ ans.value|default:n }}" name="blocks[].answers[].value" placeholder="{{ n }}">
    </td>
    <td>
        {% for code,lang in widget_languages|default:m.translation.language_list_editable %}
            {% if lang.is_template %}<template class="edit-language-template" data-language="{{ code }}">{% endif %}
            <div class="widget-content-lang-{{ code }}" {% if code != edit_language %}style="display:none"{% endif %}>
                <textarea
                    rows="2"
                    class="form-control"
                    name="blocks[].answers[].option${{ code }}"
                    placeholder="{_ Answer _} ({{ code }})"
                >{{ ans.option[code] }}</textarea>
                <div class="test-controls" {% if not blk.is_test %}style="display: none"{% endif %}>
                    <textarea
                        rows="2"
                        class="form-control widget-content-lang-{{ code }}"
                        name="blocks[].answers[].feedback${{ code }}"
                           placeholder="{_ Feedback _} ({{ code }})"
                    >{{ ans.feedback[code] }}</textarea>
                </div>
            </div>
            {% if lang.is_template %}</template>{% endif %}
        {% endfor %}
    </td>
</tr>
