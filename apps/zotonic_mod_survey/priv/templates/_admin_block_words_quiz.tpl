{# The quiz settings of a short or long answer: the correct words with their points, the number of
   fields that must match, and the feedback. The points are the same for all languages. #}
{% with m.rsc[id].language|default:[z_language] as r_language %}
{% with edit_language|default:z_language as edit_language %}
{% with edit_language|member:r_language|if:edit_language:(r_language[1]) as edit_language %}
<div class="survey-quiz-area survey-words-quiz view-expanded">
    <div class="test-controls" {% if not blk.is_test %}style="display:none"{% endif %}>
        <h5 class="survey-words-title">{_ Correct answers _}</h5>
        <p class="help-block">{_ Put one or more words or phrases in a field, separated by commas. If the answer contains one of them, it gets the points of that field. Capital letters don’t matter. _}</p>
        <div class="survey-words-head" aria-hidden="true">
            <span></span><span>{_ Points _}</span><span>{_ Words or phrases _}</span>
        </div>
        <div id="{{ #words }}">
            {% for ans in blk.test_answers %}
                {% include "_admin_block_words_quiz_field.tpl" ans=ans %}
            {% empty %}
                {% include "_admin_block_words_quiz_field.tpl" ans=[] %}
            {% endfor %}
        </div>
        <p><a id="{{ #words_add }}" href="#" class="btn btn-default survey-add-action">{_ Add field _}</a></p>
        {% with _"At least {n} of these are needed for a correct answer."|split:"{n}" as parts %}
        <p class="survey-words-needed">
            <span>{{ parts[1] }}</span>
            {% with blk.test_matches_needed|default:"1" as needed %}
            <select class="form-control" name="blocks[].test_matches_needed" aria-label="{_ Number of fields needed for a correct answer _}">
                <option value="all" {% if needed == "all" %}selected{% endif %}>{_ All _}</option>
                {% for n in ["1","2","3","4","5","6","7","8","9","10"] %}
                    <option value="{{ n }}" {% if needed == n %}selected{% endif %}>{{ n }}</option>
                {% endfor %}
            </select>
            {% endwith %}
            <span>{{ parts[2] }}</span>
        </p>
        {% endwith %}
    </div>
    {% for lang_code,lang in widget_languages|default:m.translation.language_list_editable %}
        {% if lang.is_template %}<template class="edit-language-template" data-language="{{ lang_code }}">{% endif %}
        <div class="widget-content-lang-{{ lang_code }}" {% if lang_code != edit_language %}style="display:none"{% endif %}>
            {% include "_admin_block_test_feedback.tpl" %}
        </div>
        {% if lang.is_template %}</template>{% endif %}
    {% endfor %}
</div>
<div id="{{ #words_tpl }}" style="display:none">
    {% include "_admin_block_words_quiz_field.tpl" ans=[] nosubmit %}
</div>
{% endwith %}
{% endwith %}
{% endwith %}

{% javascript %}
    $('#{{ #words_tpl }}').find('input').prop('disabled', true);
    $('#{{ #words_add }}').on('click', function(e) {
        e.preventDefault();
        const $field = $($('#{{ #words_tpl }}').html().trim());
        $field.find('input').prop('disabled', false);
        $('#{{ #words }}').append($field);
        $field.find('input[type=text]:visible').first().trigger('focus');
    });
    $('#{{ #words }}').on('click', 'a[href="#delete-answer"]', function(e) {
        e.preventDefault();
        const field = this.closest('.survey-answer-option');
        if (window.z_survey_editor_tools?.pages.contains(field)) {
            window.z_survey_editor_tools.deleteItem(field);
        } else {
            field.remove();
        }
    });
{% endjavascript %}
