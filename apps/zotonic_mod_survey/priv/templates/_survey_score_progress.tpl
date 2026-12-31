{% if done == total %}
    <p role="status">
        {% if total == 1 %}
            {% if is_undo %}{_ Restored 1 result. _}{% else %}{_ Recalculated and updated 1 result. _}{% endif %}
        {% elseif is_undo %}
            {% trans "Restored scores for {changed} of {total} results." total=total changed=changed %}
        {% else %}
            {% trans "Recalculated {total} results and updated {changed}." total=total changed=changed %}
        {% endif %}
    </p>
{% else %}
    <p>
        {% if total == 1 %}
            {% if is_undo %}{_ Restoring 1 result… _}{% else %}{_ Recalculating 1 result… _}{% endif %}
        {% elseif is_undo %}
            {% trans "Restoring {done} of {total} results…" done=done total=total %}
        {% else %}
            {% trans "Recalculating {done} of {total} results…" done=done total=total %}
        {% endif %}
    </p>
{% endif %}
<progress class="survey-score-bar" value="{{ done|escape }}" max="{{ total|escape }}" aria-label="{_ Score update progress _}"></progress>
{% if done == total %}
    <div class="modal-footer">
        {% button class="btn btn-primary" text=_"View results" action={reload} %}
    </div>
{% endif %}
