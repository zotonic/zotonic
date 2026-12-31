{% with timezone|default:m.req.timezone as timezone %}
{% if is_editable %}
    {% with date_is_all_day|if:true:timezone as disp_tz %}
    <input
        type="date"
        name="dt:ymd:{{ is_end|if:1:0 }}:{{ name }}"
        value="{{ date|date:'Y-m-d':disp_tz }}"
        class="{{ class }} {{ date_class }}"
        {% if date_label %}aria-label="{{ date_label }}"{% endif %}
        {% if placeholder %}
            placeholder="{{ placeholder }}"
        {% endif %}
    >
    <input
        type="time"
        name="dt:hi:{{ is_end|if:1:0 }}:{{ name }}"
        value="{% if not date_is_all_day %}{{ date|date:'H:i':disp_tz }}{% endif %}"
        class="input-mini {{ class }} {{ time_class }}"
        {% if time_label %}aria-label="{{ time_label }}"{% endif %}
        {% if date_is_all_day %}
            style="display: none;"
            disabled="disabled"
        {% endif %}
    >
    {% endwith %}
{% else %}
    <span class="date">{{ date|date:'Y-m-d':date_is_all_day }} {% if not date_is_all_day %}{{ date|date:'H:i':timezone }}{% endif %}</span>
{% endif %}
{% endwith %}
