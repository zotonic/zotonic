{% if not id.is_a.meta %}
    {% with id.category_id.is_feature_prominent_dates|if_undefined:(id.is_a.event or id.is_a.survey or (id.date_start|in_past and id.date_end|in_future)) as prominent %}
        <details class="widget edit-dates" {% if prominent %}open data-prominent{% endif %}>
            <summary class="widget-header">
                <span class="widget-header-tools" aria-hidden="true">
                    <i class="z-icon z-icon-plus"></i>
                    <i class="z-icon z-icon-minus"></i>
                </span>
                <span data-date-label>{% if id.is_a.event %}{_ Event dates _}{% else %}{_ Dates _}{% endif %}</span>
                <span data-date-summary data-empty="{% if id.is_editable %}{_ Add dates _}{% endif %}" data-remarks="{_ Remarks _}" data-all-day="{_ All day _}" data-from="{_ From _}" data-until="{_ Until _}">
                    {% if not id.is_editable %}
                        {{ id.date_start|date:"Y-m-d":id.tz }}{% if id.date_end %} – {{ id.date_end|date:"Y-m-d":id.tz }}{% endif %}
                    {% endif %}
                </span>
            </summary>
            {% include "_admin_edit_content_date_range.tpl" noheader show_opened %}
        </details>
    {% endwith %}
{% endif %}
