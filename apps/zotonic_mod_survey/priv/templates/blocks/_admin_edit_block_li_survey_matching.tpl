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

      <div class="survey-quiz-area">
          <div class="test-controls" {% if not blk.is_test %}style="display:none"{% endif %}>
              <div class="survey-matching-test view-expanded">
                  <span>
                      <input type="number" min="1" step="1" class="form-control" id="block-{{ name }}-needed{{ lang_code_for_id }}" value="{{ blk.test_matches_needed|escape }}" placeholder="{_ All _}" data-matching-field="needed">
                      <label for="block-{{ name }}-needed{{ lang_code_for_id }}">{_ matches needed for correct answer _}</label>
                  </span>
                  <select class="form-control" aria-label="{_ Points _}" data-matching-field="points">
                      <option value="">{_ 1 point in total _}</option>
                      <option value="match" {% if blk.test_points_mode == "match" %}selected{% endif %}>{_ 1 point per correct match _}</option>
                  </select>
              </div>
          </div>
          {% include "_admin_block_test_feedback.tpl" %}
      </div>

    {% else %}
        <p>{{ blk.narrative|translation:lang_code  }}</p>
    {% endif %}
{% endblock %}

{% block widget_content_nolang %}
    <section class="survey-question-options-section view-expanded">
        <h4 class="survey-question-section-title">{_ Question options _}</h4>
        <div class="checkbox">
            <label>
                <input type="checkbox" value="1" name="blocks[].is_test" id="{{ #is_test }}" {% if blk.is_test %}checked{% endif %}>
                {_ Quiz or test question _}
            </label>
            {% include "_admin_block_test_toggle.tpl" check_id=#is_test %}
        </div>
        {# The matches needed and the points, the same for all languages. They are changed below the pairs. #}
        <input type="hidden" id="block-{{ name }}-test_matches_needed" name="blocks[].test_matches_needed" value="{{ blk.test_matches_needed|escape }}" data-matching-value="needed">
        <input type="hidden" id="block-{{ name }}-test_points_mode" name="blocks[].test_points_mode" value="{{ blk.test_points_mode|escape }}" data-matching-value="points">
        {% javascript %}
            (function() {
                const value = document.getElementById('block-{{ name }}-test_matches_needed');
                const block = value?.closest('li.block') || value?.closest('.widget');
                if (!block) return;
                // Copy a change to the saved field and to the same field of the other languages.
                const sync = event => {
                    const field = event.target.closest('[data-matching-field]');
                    if (!field) return;
                    const key = field.dataset.matchingField;
                    block.querySelectorAll(`[data-matching-field="${key}"]`).forEach(el => { if (el !== field) el.value = field.value; });
                    const saved = block.querySelector(`[data-matching-value="${key}"]`);
                    if (saved.value !== field.value) {
                        saved.value = field.value;
                        saved.dispatchEvent(new Event('change', {bubbles: true}));
                    }
                };
                block.addEventListener('input', sync);
                block.addEventListener('change', sync);
            })();
        {% endjavascript %}
        <div class="survey-question-settings">
            <div class="checkbox">
                <label>
                    <input type="checkbox" id="block-{{name}}-is_random" name="blocks[].is_random" value="1" {% if blk.is_random %}checked="checked"{% endif %}>
                    {_ Randomize answers _}
                </label>
            </div>
            {% include "blocks/_admin_survey_question_options.tpl" is_answers_beside_option %}
        </div>
    </section>
{% endblock %}
