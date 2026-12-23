{% extends "admin_edit_widget_i18n.tpl" %}

{% block widget_title %}
{_ Content block _}
<div class="widget-header-tools"></div>
{% endblock %}

{% block widget_show_minimized %}false{% endblock %}
{% block widget_id %}edit-block-{{ name }}{% endblock %}
{% block widget_header %}{% endblock %}

{% block widget_content %}
    {% if id.is_editable %}
    <div class="form-group">
        <input class="form-control" type="text" id="block-{{name}}-prompt{{ lang_code_for_id }}" name="blocks[].prompt{{ lang_code_with_dollar }}" value="{{ blk.prompt|translation:lang_code  }}"
               placeholder="{_ Question with a short answer _} ({{ lang_code }})" />
    </div>

    <div class="form-group view-expanded survey-short-answer-explanation">
        <textarea class="form-control" id="block-{{name}}-explanation{{ lang_code_for_id }}" name="blocks[].explanation{{ lang_code_with_dollar }}" rows="2"
               placeholder="{_ Explanation _} ({{ lang_code }})" >{{ blk.explanation|translation:lang_code  }}</textarea>
       </div>

    <div class="form-group view-expanded survey-short-answer-placeholder">
        <input class="form-control" type="text" id="block-{{name}}-placeholder{{ lang_code_for_id }}" name="blocks[].placeholder{{ lang_code_with_dollar }}" value="{{ blk.placeholder|translation:lang_code  }}"
               placeholder="{_ Input value placeholder text _} ({{ lang_code }})" />
    </div>

    {% else %}
        <p>{{ blk.prompt|translation:lang_code  }}</p>
    {% endif %}
{% endblock %}

{% block widget_content_nolang %}
    {# Validation: language independent, shown in the left column under the placeholder. #}
    <div class="view-expanded survey-short-answer-validation">
    <div class="form-group question-validation">
        <label class="control-label" for="block-{{name}}-validation">{_ Validation _}</label>
        <div>
            <select class="form-control" id="block-{{name}}-validation" name="blocks[].validation">
                 <option value=""></option>
                 <option value="email" {% if blk.validation == "email" %}selected="selected"{% endif %}>{_ must be an email address _}</option>
                 <option value="numericality" {% if blk.validation == "numericality" %}selected="selected"{% endif %}>{_ must be a number _}</option>
                 <option value="phone" {% if blk.validation == "phone" %}selected="selected"{% endif %}>{_ must be a phone number _}</option>
                 <option value="date" {% if blk.validation == "date" %}selected="selected"{% endif %}>{_ must be a date _}</option>
            </select>
        </div>
    </div>

    {% javascript %}
        $('#block-{{name}}-validation').on('input', function(e) {
            switch ($(this).val()) {
                case 'numericality':
                case 'date':
                    $('#{{ #range }}').fadeIn();
                    $('#{{ #range }} input').removeClass('nosubmit');
                    break;
                default:
                    $('#{{ #range }}').hide();
                    $('#{{ #range }} input').addClass('nosubmit');
                    break;
            }
        });
    {% endjavascript %}

        <div {% if blk.validation != "numericality" and blk.validation != 'date' %}style="display: none"{% endif %} class="form-group survey-validation-range" id="{{ #range }}">
            {# Min and max on one line: a small text field for a number, a popup for a date. #}
            <div class="survey-minmax">
                <label class="control-label" for="block-{{name}}-minval">{_ Min _}</label>
                <input class="form-control" type="text" id="block-{{name}}-minval" name="blocks[].minval" value="{{ blk.minval }}">
                {% include "blocks/_admin_survey_date_limit.tpl" input=["block-",name,"-minval"]|join validation=["block-",name,"-validation"]|join side="min" label=_"Min" %}
                <label class="control-label" for="block-{{name}}-maxval">{_ Max _}</label>
                <input class="form-control" type="text" id="block-{{name}}-maxval" name="blocks[].maxval" value="{{ blk.maxval }}">
                {% include "blocks/_admin_survey_date_limit.tpl" input=["block-",name,"-maxval"]|join validation=["block-",name,"-validation"]|join side="max" label=_"Max" %}
            </div>
        </div>

        <div class="form-group question-prefill">
            <label class="control-label" for="block-{{name}}-prefill">{_ Pre-filling _}</label>
            <div>
                <select class="form-control" id="block-{{name}}-prefill" name="blocks[].prefill"
                        title="{_ Fill in this answer with what is known about the person who is logged on. _}">
                    {% include "blocks/_admin_survey_prefill_options.tpl" prefill=blk.prefill %}
                </select>
            </div>
        </div>
    </div>

    {% include "_admin_block_words_quiz.tpl" %}

    <section class="survey-question-options-section">
        <h4 class="survey-question-section-title">{_ Question options _}</h4>
        <div class="checkbox">
            <label>
                <input type="checkbox" value="1" name="blocks[].is_test" id="{{ #is_test }}" {% if blk.is_test %}checked{% endif %}>
                {_ Quiz or test question _}
            </label>
            {% include "_admin_block_test_toggle.tpl" check_id=#is_test %}
        </div>

    <div class="form-group view-expanded question-options">
        {% include "blocks/_admin_survey_question_options.tpl" is_answers_beside_option %}
    </div>
    </section>
{% endblock %}
