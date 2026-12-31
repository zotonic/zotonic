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
        <input class="form-control" type="text" id="block-{{name}}-prompt{{ lang_code_for_id }}" name="blocks[].prompt{{ lang_code_with_dollar }}" value="{{ blk.prompt|translation:lang_code }}"
               placeholder="{_ Prompt _} ({{ lang_code }})" />
    </div>
    <div class="form-group view-expanded">
       <textarea class="form-control" id="block-{{name}}-explanation{{ lang_code_for_id }}" name="blocks[].explanation{{ lang_code_with_dollar }}" rows="2"
              placeholder="{_ Explanation _} ({{ lang_code }})" >{{ blk.explanation|translation:lang_code }}</textarea>
    </div>
    {% else %}
        <p>{{ blk.prompt|translation:lang_code }}</p>
    {% endif %}
{% endblock %}

{% block widget_content_nolang %}
    {# Under the explanation: the category on the left; how the answers work, aligned right as with Thurstone. #}
    <p class="survey-answers-footer survey-category-footer">
        <span class="survey-category-choice">
            <span class="survey-behavior-mini-wrap">
                <select class="survey-behavior-mini survey-category-select" id="block-{{name}}-category" name="blocks[].category"
                        aria-label="{_ Category _}">
                    <option value="" {% if not blk.category %}selected{% endif %}>{_ Choose category _}</option>
                    {% for c in m.category.tree_flat %}
                <option value="{{ c.id.name }}" data-indent="{{ c.indent }}" {% if blk.category == c.id.name %}selected="selected"{% endif %}>{{ c.id.title|default:c.id.name }}</option>
              {% endfor %}
                </select>
            </span>
        </span>
        <span class="survey-behavior-mini-wrap">
            <select class="survey-behavior-mini survey-answer-behavior" id="block-{{name}}-input_type" name="blocks[].input_type" aria-label="{_ Answer behavior _}">
                <option value="" {% if not blk.input_type %}selected{% endif %}>{_ Single answer possible _}</option>
                <option value="multi" {% if blk.input_type == "multi" %}selected{% endif %}>{_ Multiple answers possible _}</option>
                <option value="submit" {% if blk.input_type == "submit" %}selected{% endif %}>{_ Submit on clicking _}</option>
            </select>
        </span>
    </p>
    <section class="survey-question-options-section">
        <h4 class="survey-question-section-title">{_ Question options _}</h4>

<div class="row view-expanded">
    <div class="col-lg-6 col-md-6 question-options">
      <div class="form-group">
          {% include "blocks/_admin_survey_question_options.tpl" is_answers_beside_option %}
      </div>
    </div>

</div>
    </section>
{% javascript %}
(function() {
    // The category tree shows its indents only while the menu is open, so a closed menu has no gap.
    const select = document.getElementById("block-{{ name }}-category");
    if (!select) return;
    const indent = on => {
        for (const opt of select.options) {
            const text = opt.textContent.replace(/^[\s\u00a0]+/, "");
            opt.textContent = (on ? (opt.dataset.indent || "") : "") + text;
        }
    };
    select.addEventListener("mousedown", () => indent(true));
    select.addEventListener("keydown", () => indent(true));
    select.addEventListener("change", () => indent(false));
    select.addEventListener("blur", () => indent(false));
})();
{% endjavascript %}
{% endblock %}
