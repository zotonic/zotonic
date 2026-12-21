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
               placeholder="{_ Please make a choice. _} ({{ lang_code }})" />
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
    <div class="form-group view-expanded">
        <label for="block-{{name}}-choices" class="control-label">{_ Choices _} ({_ one per line _})</label>
        <textarea class="form-control" id="block-{{name}}-choices" name="blocks[].choices" rows="4">{{ blk.choices }}</textarea>
    </div>


    <section class="survey-question-options-section">
        <h4 class="survey-question-section-title">{_ Question options _}</h4>
    <div class="form-group view-expanded question-options">
        <div class="checkbox">
            <label>
                <input type="checkbox" id="block-{{name}}-is_numeric" name="blocks[].is_numeric" value="1" {% if blk.is_numeric %}checked="checked"{% endif %} />
                {_ Numeric input, show totals for this field in the results. _}
            </label>
        </div>

        {# The menu next to the question, so questions can be stacked. #}
        <div class="checkbox">
            <label>
                {# An unticked box sends nothing and the old value would stay, so the hidden field always sends 1 or nothing. #}
                <input type="hidden" name="blocks[].is_answers_beside" value="{% if blk.is_answers_beside|last|to_boolean %}1{% endif %}">
                <input type="checkbox" class="nosubmit survey-answers-beside-check" {% if blk.is_answers_beside|last|to_boolean %}checked="checked"{% endif %}>
                {_ Answers next to question _}
            </label>
        </div>
        {% include "blocks/_admin_survey_question_options.tpl" %}
    </div>
    </section>
{% endblock %}
