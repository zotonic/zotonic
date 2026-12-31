{% extends "blocks/_admin_edit_block_li_page.tpl" %}

{# A connected page in a survey: "+ Connect a page" or the page on the left, with "Show as" and a small
   menu under it; Disconnect on the right. Hide from results and Disable question are in the options
   column. The links keep their classes: the block editor wires them. #}
{% block widget_content %}
{% lib "js/admin-block-undo.js" %}
<fieldset class="block-page survey-page-block" data-disconnected="{_ Page disconnected. _}" data-connection-restored="{_ Page connection restored. _}">
    <div class="survey-page-block-row">
        <div class="survey-page-block-main">
            <a class="survey-add-action page-connect" href="#connect" {% if blk.rsc_id %}hidden{% endif %}>{_ Connect a page _}</a>
            <div class="rsc-item-wrapper" id="{{ #wrap }}">
                {% if blk.rsc_id %}
                    {% catinclude "_rsc_block_item.tpl" blk.rsc_id %}
                {% endif %}
            </div>
            {# Under the page: how it shows. #}
            <div class="survey-page-show-as-line">
                <label for="block-{{name}}-style">{_ Show as _}</label>
                <span class="survey-behavior-mini-wrap">
                    <select class="survey-behavior-mini survey-page-show-as" id="block-{{name}}-style" name="blocks[].style">
                        <option value="inline">{_ Inline block _}</option>
                        <option value="info" {% if blk.style == "info" %}selected="selected"{% endif %}>{_ Info link with modal popup _}</option>
                        <option value="quote" {% if blk.style == "quote" %}selected="selected"{% endif %}>{_ Block quote _}</option>
                        <option value="aside" {% if blk.style == "aside" %}selected="selected"{% endif %}>{_ Aside _}</option>
                    </select>
                </span>
            </div>
        </div>
        <a href="#disconnect" class="btn btn-xs btn-default page-disconnect" {% if not blk.rsc_id %}hidden{% endif %}>{_ Disconnect _}</a>
    </div>
    <input type="hidden" id="block-{{name}}-rsc_id" name="blocks[].rsc_id" value="{{ blk.rsc_id }}" />
</fieldset>
{% endblock %}

{% block widget_content_nolang %}
    <section class="survey-question-options-section">
        <h4 class="survey-question-section-title">{_ Question options _}</h4>
        <div class="form-group view-expanded question-options">
            <div class="checkbox">
                <label>
                    <input type="checkbox" id="block-{{ name }}-is_hide_result" name="blocks[].is_hide_result" value="1" {% if blk.is_hide_result %}checked="checked"{% endif %}>
                    {_ Hide from results _}
                </label>
            </div>
            {% include "blocks/_admin_survey_question_disabled.tpl" %}
        </div>
    </section>
{% endblock %}
