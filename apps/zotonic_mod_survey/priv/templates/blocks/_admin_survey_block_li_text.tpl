{% extends "blocks/_admin_edit_block_li_text.tpl" %}

{# A text in a survey: the general text block, with an options column on the right:
   Show as (also the width), Background color, a line, then Hide from results. #}
{% block widget_content_nolang %}
    <section class="survey-question-options-section">
        <h4 class="survey-question-section-title">{_ Question options _}</h4>
        {% include "blocks/_admin_survey_block_size_color.tpl" name=name blk=blk field="style" value=blk.style is_text %}
        <div class="form-group view-expanded question-options">
            <div class="checkbox">
                <label>
                    <input type="checkbox" id="block-{{ name }}-is_hide_result" name="blocks[].is_hide_result" value="1" {% if blk.is_hide_result %}checked="checked"{% endif %}>
                    {_ Hide from results _}
                </label>
            </div>
        </div>
    </section>
{% endblock %}
