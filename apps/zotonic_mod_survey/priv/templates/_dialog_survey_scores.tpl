{% if id.is_editable and preview %}
    <p><strong>{{ id.title }}</strong></p>
    {% if is_undo %}
        <p>{_ This restores the scores and passing requirements from before the last recalculation. It leaves newer submissions alone. Older results without saved scoring settings will again use the current survey settings. _}</p>
    {% else %}
        <p>{_ All stored answers will be scored again using the saved survey’s correct answers, point values and passing percentage. This replaces the previous scores and passing requirements. _}</p>
        <ul>
            <li>{_ Removed and disabled questions no longer count. _}</li>
            <li>{_ New questions count towards the maximum, even for people who never saw them. Their percentages may drop. _}</li>
            <li>{_ A passing result can become a failure, or the other way around. _}</li>
        </ul>
        {% if preview.is_graded %}
            <p><strong>{% trans "Maximum score of {points}, with {pass}% needed to pass." points=preview.max_points pass=preview.pass_percentage %}</strong></p>
        {% else %}
            <p class="alert alert-warning">{_ There is no maximum score or passing requirement. Recalculation will remove percentages and pass/fail results. _}</p>
        {% endif %}
    {% endif %}
    <table class="table table-condensed">
        <caption>{_ Preview of results _}</caption>
        <tbody>
            <tr><th>{_ Same displayed percentage or still ungraded _}</th><td class="text-right">{{ preview.same }}</td></tr>
            <tr><th>{_ Higher percentage _}</th><td class="text-right">{{ preview.higher }}</td></tr>
            <tr><th>{_ Lower percentage _}</th><td class="text-right">{{ preview.lower }}</td></tr>
            {% if preview.graded %}<tr><th>{_ Newly graded _}</th><td class="text-right">{{ preview.graded }}</td></tr>{% endif %}
            {% if preview.ungraded %}<tr><th>{_ No longer graded _}</th><td class="text-right">{{ preview.ungraded }}</td></tr>{% endif %}
            <tr><th>{_ Passed to failed _}</th><td class="text-right">{{ preview.failed }}</td></tr>
            <tr><th>{_ Failed to passed _}</th><td class="text-right">{{ preview.passed }}</td></tr>
        </tbody>
    </table>
    <p>{_ Answers and submission dates stay unchanged. No emails will be sent. _}</p>
    {% if not preview.changed %}
        <p class="alert alert-info">{_ All scores and scoring settings are already up to date. _}</p>
    {% elseif is_undo %}
        <p>{_ Restoring the previous scores deletes the saved revision. _}</p>
    {% else %}
        <p>{_ You can undo only the latest recalculation, and only while the affected results remain unedited. _}</p>
    {% endif %}
    {% if preview.changed %}
        <div id="{{ #progress }}" class="survey-score-progress" role="status" aria-live="polite">
            {% include "_survey_score_progress.tpl" done=0 total=preview.total %}
        </div>
    {% endif %}
    <div class="modal-footer">
        {% button id=#cancel class="btn btn-default" text=_"Cancel" action={dialog_close} %}
        {% if preview.changed %}
            <button type="button" class="btn btn-primary" id="{{ #confirm }}">
                {% if is_undo %}
                    {% if preview.total == 1 %}{_ Restore 1 result _}{% else %}{% trans "Restore {count} results" count=preview.total %}{% endif %}
                {% else %}
                    {% if preview.total == 1 %}{_ Recalculate 1 result _}{% else %}{% trans "Recalculate {count} results" count=preview.total %}{% endif %}
                {% endif %}
            </button>
            {% wire id=#confirm
                    action={disable target=#confirm}
                    action={disable target=#cancel}
                    action={show target=#progress}
                    postback={confirm_scores id=id token=preview.token is_undo=is_undo progress=#progress}
                    delegate="survey_admin" %}
        {% endif %}
    </div>
{% endif %}
