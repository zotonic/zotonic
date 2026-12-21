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
{% with id.is_editable and m.modules.active.mod_l10n as can_set_timezone %}
    <p class="help-block" {% if not can_set_timezone and (not id.tz or id.tz == m.req.timezone) %}style="display:none"{% endif %}>
        {% if id.tz and id.tz /= m.req.timezone %}
            <i class="fa fa-exclamation-triangle" aria-hidden="true"></i>
        {% endif %}
        {_ Showing dates in _}:
        {% if can_set_timezone %}
            <button type="button" class="btn btn-link rsc-timezone" data-timezone-jump
                    aria-controls="edit-period" title="{_ Change time zone _}">{{ id.tz|default:m.req.timezone|escape }}</button>
        {% else %}
            <b class="rsc-timezone">{{ id.tz|escape }}</b>
        {% endif %}
    </p>
{% endwith %}

<div class="date-range">
    <fieldset>
        <div class="checkbox">
            <label>
                <input name="date_is_all_day" {% if not id.is_editable %}disabled{% endif %} id="{{ #all_day }}" type="checkbox" {% if id.date_is_all_day %}checked{% endif %}> {_ All day _}
            </label>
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
        <div class="row">
            <div class="col-sm-6">
                <label class="control-label">{_ Start date _}</label>
                <div>
                    {% include "_edit_date.tpl" date=id.date_start name="date_start" is_end=0 date_is_all_day=id.date_is_all_day is_editable=id.is_editable timezone=id.tz %}
                </div>
            </div>
            <div class="col-sm-6">
                <label class="control-label">{_ Till _}</label>
                <div>
                    {% include "_edit_date.tpl" date=id.date_end name="date_end" is_end=1 date_is_all_day=id.date_is_all_day  is_editable=id.is_editable timezone=id.tz %}
                </div>
            </div>
        </div>
    </fieldset>
</div>
{% endblock %}
