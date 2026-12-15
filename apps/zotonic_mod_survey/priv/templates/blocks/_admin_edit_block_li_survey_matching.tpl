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
                 placeholder="{_ Matching question _} ({{ lang_code }})" />
      </div>

      <div class="form-group view-expanded">
          <textarea class="form-control" id="block-{{name}}-explanation{{ lang_code_for_id }}" name="blocks[].explanation{{ lang_code_with_dollar }}" rows="2"
                 placeholder="{_ Explanation _} ({{ lang_code }})" >{{ blk.explanation|translation:lang_code  }}</textarea>
      </div>

      <div class="form-group view-expanded">
         <textarea class="form-control" id="block-{{name}}-matching{{ lang_code_for_id }}" name="blocks[].matching{{ lang_code_with_dollar }}" rows="4"
                placeholder="{_ Apple = Red _} ({{ lang_code }})" >{{ blk.matching|translation:lang_code  }}</textarea>

          {# An example under the field; "read more" unfolds how the pairs work, with more examples. #}
          <details class="help-block survey-matching-help">
              <summary>
                  <strong>{_ Example: _}</strong> <span class="survey-matching-help-first">{_ Banana = yellow _}</span>
                  <span class="survey-help-more">{_ read more… _}</span>
              </summary>
              <p>{_ Put one pair on each line: the item, an equals sign, and its answer. Respondents match each item with the right answer. _}</p>
              <p class="survey-matching-help-pairs">
                  {_ Banana = yellow _}<br>
                  {_ Strawberry = red _}<br>
                  {_ Blueberry = blue _}<br>
                  {_ Kiwi = green _}
              </p>
          </details>
      </div>

      {% include "_admin_block_test_feedback.tpl" %}

    {% else %}
        <p>{{ blk.narrative|translation:lang_code  }}</p>
    {% endif %}
{% endblock %}

{% block widget_content_nolang %}
    <section class="survey-question-options-section view-expanded">
        <h4 class="survey-question-section-title">{_ Question options _}</h4>
        <div class="survey-question-settings">
            <div class="checkbox">
                <label>
                    <input type="checkbox" id="block-{{name}}-is_random" name="blocks[].is_random" value="1" {% if blk.is_random %}checked="checked"{% endif %}>
                    {_ Randomize answers _}
                </label>
            </div>
            {% include "blocks/_admin_survey_question_options.tpl" %}
        </div>
    </section>
{% endblock %}
