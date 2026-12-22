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
               placeholder="{_ Question with a long answer _} ({{ lang_code }})" />
    </div>
    <div class="form-group view-expanded">
        <textarea class="form-control" id="block-{{name}}-explanation{{ lang_code_for_id }}" name="blocks[].explanation{{ lang_code_with_dollar }}" rows="2"
               placeholder="{_ Explanation _} ({{ lang_code }})" >{{ blk.explanation|translation:lang_code  }}</textarea>
    </div>
    {% else %}
        <p>{{ blk.prompt|translation:lang_code  }}</p>
    {% endif %}
{% endblock %}

{% block widget_content_nolang %}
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
