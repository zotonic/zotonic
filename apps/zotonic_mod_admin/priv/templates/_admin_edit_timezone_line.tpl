{# The time zone of the dates, with a pen that opens the time zone setting in the publication panel.
   The time zone widget updates the name and shows this paragraph after another time zone is selected. #}
{% with id.is_editable and m.modules.active.mod_l10n as can_set_timezone %}
    <p class="help-block edit-timezone-line{% if id.tz and id.tz /= m.req.timezone %} is-other-timezone{% endif %}" {% if not can_set_timezone and (not id.tz or id.tz == m.req.timezone) %}style="display:none"{% endif %}>
        <span class="edit-timezone-other" title="{_ Your time zone is _}: {{ m.req.timezone|escape }}"><i class="fa fa-exclamation-triangle" aria-hidden="true"></i></span>
        <svg class="edit-timezone-same" width="16" height="16" viewBox="0 0 20 20" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true" focusable="false">
            <path d="M16.4 7.6A7.2 7.2 0 1 0 8 16.1M2.3 6.8h13.6M2.3 11.4H8M9 1.9c-3 4-3 9.8-.8 13.6M9.3 1.9c1.2 1.6 1.9 3.5 2.1 5.4"/>
            <circle cx="14.2" cy="14.2" r="4.3"/>
            <path d="M14.2 12v2.3l1.5.9"/>
        </svg>
        {_ Time zone _}:
        {% if can_set_timezone %}
            <button type="button" class="btn btn-link" data-timezone-jump aria-controls="edit-timezone" title="{_ Change time zone _}"><span class="rsc-timezone">{{ id.tz|default:m.req.timezone|escape }}</span> <span class="fa fa-pencil" aria-hidden="true"></span></button>
        {% else %}
            <b class="rsc-timezone">{{ id.tz|escape }}</b>
        {% endif %}
        <span class="edit-timezone-other">({_ Different from your time zone _})</span>
    </p>
{% endwith %}
