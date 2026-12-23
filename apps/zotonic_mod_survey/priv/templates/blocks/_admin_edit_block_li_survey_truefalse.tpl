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
               placeholder="{_ True or false question _} ({{ lang_code }})">
    </div>
    <div class="form-group view-expanded">
        <div>
            <label class="radio-inline">
                <input type="radio" name="{{ name }}" class="nosubmit">
                <input type="text" id="block-{{name}}-yes{{ lang_code_for_id }}" name="blocks[].yes{{ lang_code_with_dollar }}"
                      class="col-md-6 form-control" value="{{ blk.yes|translation:lang_code  }}"
                      placeholder="{_ True _}">
            </label>
            <label class="radio-inline">
                <input type="radio" name="{{ name }}" class="nosubmit">
                <input type="text" id="block-{{name}}-no{{ lang_code_for_id }}" name="blocks[].no{{ lang_code_with_dollar }}"
                      class="col-md-6 form-control" value="{{ blk.no|translation:lang_code  }}"
                      placeholder="{_ False _}">
            </label>
        </div>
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
    <section class="survey-question-options-section">
        <h4 class="survey-question-section-title">{_ Question options _}</h4>

    <div class="form-group view-expanded question-options">
        <div class="checkbox">
            <label>
                <input type="checkbox" id="block-{{name}}-input_type" name="blocks[].input_type" value="submit" {% if blk.input_type == 'submit' %}checked="checked"{% endif %}>
                {_ Submit on clicking _}
            </label>
        </div>

        {% include "blocks/_admin_survey_question_options.tpl" is_answers_beside_option %}
    </div>
    </section>
{% endblock %}
