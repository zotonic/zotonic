{% extends "admin_edit_widget_i18n.tpl" %}

{# Widget for editing abstract event date_start/date_end #}

{% block widget_title %}
{_ Date range _}
<div class="widget-header-tools">
    <a href="#" class="z-btn-help do_dialog" data-dialog="{{
            %{
                title: _"Date ranges",
                text: _"Every page can have a date range. For example if the page is an event or description of someone’s life."
            }|escape
        }}" title="{_ Need more help? _}"></a>
</div>
{% endblock %}

{% block widget_show_minimized %}{{ not ((id.date_start|in_past and id.date_end|in_future) or id.is_a.event or id.is_a.survey) }}{% endblock %}
{% block widget_id %}sidebar-date-range{% endblock %}

{% block widget_content %}
<fieldset>
    <div class="form-group label-floating">
        <input type="text" id="{{ #remarks }}{{ lang_code_for_id }}" name="date_remarks{{ lang_code_with_dollar }}"
            value="{{ is_i18n|if : id.translation[lang_code].date_remarks : id.date_remarks }}"
            {% if not id.is_editable %}disabled="disabled"{% endif %}
            {% include "_language_attrs.tpl" language=lang_code class="form-control" %}
            placeholder="{_ Remarks _} {_ e.g. might change _} {{ lang_code_with_brackets }}"
        />
        <label class="control-label">{_ Remarks _} {{ lang_code_with_brackets }}</label>
    </div>
</fieldset>
{% endblock %}

{% block widget_content_nolang_before %}
<div class="date-range">
    <div class="date-range-fields">
        <div class="input-group">
            <span class="input-group-text" title="{_ Start date _}"><span class="fa fa-calendar" aria-hidden="true"></span></span>
            {% include "_edit_date.tpl"
                date=id.date_start name="date_start" is_end=0
                date_is_all_day=id.date_is_all_day is_editable=id.is_editable timezone=id.tz
                class="form-control" date_label=_"Start date" time_label=_"Start time"
            %}
        </div>
        <div class="input-group">
            <span class="input-group-text">{_ to _}</span>
            {% include "_edit_date.tpl"
                date=id.date_end name="date_end" is_end=1
                date_is_all_day=id.date_is_all_day is_editable=id.is_editable timezone=id.tz
                class="form-control" date_label=_"End date" time_label=_"End time"
            %}
        </div>
    </div>

    <div class="date-range-options">
        <div class="form-check form-switch">
            <input class="form-check-input" type="checkbox" role="switch" name="date_is_all_day" id="{{ #all_day }}"
                {% if not id.is_editable %}disabled{% endif %} {% if id.date_is_all_day %}checked{% endif %}>
            <label class="form-check-label" for="{{ #all_day }}">{_ All day _}</label>
        </div>
        {% include "_admin_edit_timezone_line.tpl" %}
    </div>

    {% javascript %}
        $("#{{ #all_day }}").on('change', function() {
            const $times = $(this).closest('.date-range').find("input[type='time']");
            if ($(this).is(":checked"))
                $times.hide().val('').attr('disabled', 'disabled');
            else
                $times.show().removeAttr('disabled');
        });
    {% endjavascript %}
</div>
{% endblock %}
