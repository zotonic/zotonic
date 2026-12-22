{% extends "admin_edit_widget_std.tpl" %}

{# Widget for editing the time zone used for the resource #}

{% block widget_title %}
{_ Time zone _}
<div class="widget-header-tools">
    {% include "_admin_edit_timezone_help.tpl" %}
</div>
{% endblock %}

{% block widget_show_minimized %}{{ not id.tz or id.tz == m.req.timezone }}{% endblock %}
{% block widget_id %}sidebar-timezone{% endblock %}

{% block widget_content %}
    <p class="help-block">
        <i class="fa fa-info-circle"></i>
        {_ Changing the time zone will in effect change the publication period and date range. _}
        {_ All dates are stored in UTC. _}
        {% if noheader %}{% include "_admin_edit_timezone_help.tpl" %}{% endif %}
    </p>
    <fieldset>
        <div class="form-group">
            <label class="control-label" for="rsc-tz">{_ Time zone for publication period and date range _}</label>
            <div>
                <select id="rsc-tz" name="tz" class="form-control">
                {% with id.tz|default:m.req.timezone as timezone %}
                    {% for tz in m.l10n.timezones %}
                        <option {% if timezone == tz %}selected{% endif %}>{{ tz }}</option>
                    {% endfor %}
                {% endwith %}
                </select>
            </div>
        </div>
    </fieldset>
    <p class="help-block">{_ Your time zone is _}: {{ m.req.timezone|escape }}</p>
    {% javascript %}
        $('#rsc-tz').on('change', function() {
            let tz = $(this).val();
            $(".rsc-timezone")
                .text(tz)
                .closest('p').show()
                .toggleClass('is-other-timezone', tz !== '{{ m.req.timezone|escapejs }}');
        });
    {% endjavascript %}
{% endblock %}
