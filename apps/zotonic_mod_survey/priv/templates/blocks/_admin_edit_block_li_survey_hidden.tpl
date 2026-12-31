{% extends "admin_edit_widget_i18n.tpl" %}

{% block widget_title %}
{_ Content block _}
<div class="widget-header-tools"></div>
{% endblock %}

{% block widget_show_minimized %}false{% endblock %}
{% block widget_id %}edit-block-{{ name }}{% endblock %}
{% block widget_header %}{% endblock %}

{% block widget_content %}
    <p class="help-block">
        {_ Hidden value, saved in the results but not shown in the form or in the feedback. If you choose "Hide from results", it is left out of the results too, also for earlier answers. _}
    </p>
    {% if id.is_editable %}
        <div class="form-group view-expanded">
            <input class="form-control" type="text" id="block-{{name}}-value{{ lang_code_for_id }}" name="blocks[].value{{ lang_code_with_dollar }}" value="{{ blk.value|translation:lang_code  }}"
                   placeholder="{_ Input value _} ({{ lang_code }})" />
        </div>
    {% else %}
        <p>{{ blk.value|translation:lang_code }}</p>
    {% endif %}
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

