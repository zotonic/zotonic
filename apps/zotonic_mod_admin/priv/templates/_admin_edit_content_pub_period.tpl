{% extends "admin_edit_widget_std.tpl" %}

{# Widget for editing rsc publication date_start/date_end #}

{% block widget_title %}
{_ Publication period _}
<div class="widget-header-tools">
    <a href="#" class="z-btn-help do_dialog" data-dialog="{{
            %{
                title: _"Publication date range",
                text: _"If a page has a publication date range then it will only be visible between the two dates. Note that if you are allowed to edit the page then you can always see it."
            }|escape
        }}" title="{_ Need more help? _}"></a>
</div>
{% endblock %}

{% block widget_show_minimized %}{{ id.publication_start|in_past and id.publication_end|in_future }}{% endblock %}
{% block widget_id %}sidebar-pub-period{% endblock %}

{% block widget_content %}
<fieldset>
    <div class="form-group">
        <label class="control-label">{_ Visible _}</label>
        <div class="date-range-fields">
            <div class="input-group">
                <span class="input-group-text" title="{_ Visible from _}"><span class="fa fa-calendar" aria-hidden="true"></span></span>
                {% include "_edit_date.tpl"
                    date=id.publication_start name="publication_start" is_end=0
                    is_editable=id.is_editable timezone=id.tz
                    class="form-control" date_label=_"Visible from" time_label=_"Start time"
                %}
            </div>
            <div class="input-group">
                <span class="input-group-text" title="{_ Visible till _}">{_ to _}</span>
                {% include "_edit_date.tpl"
                    date=id.publication_end name="publication_end" is_end=1
                    is_editable=id.is_editable timezone=id.tz
                    class="form-control" date_label=_"Visible till" time_label=_"End time"
                %}
            </div>
        </div>
    </div>

    {% block org_pubdate %}
        <div class="form-group">
            <label class="control-label">{_ Publication date of original article _}</label>
            <div class="date-range-fields">
                <div class="input-group">
                    <span class="input-group-text"><span class="fa fa-calendar" aria-hidden="true"></span></span>
                    {% include "_edit_date.tpl"
                        date=id.org_pubdate name="org_pubdate" is_end=0
                        is_editable=id.is_editable timezone=id.tz
                        class="form-control" date_label=_"Publication date of original article" time_label=_"Time"
                    %}
                </div>
            </div>
        </div>
    {% endblock %}
</fieldset>

{% include "_admin_edit_timezone_line.tpl" %}
{% endblock %}
