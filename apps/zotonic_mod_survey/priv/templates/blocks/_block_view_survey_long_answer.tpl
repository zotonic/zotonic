{% include "_survey_block_name_check.tpl" %}

{% if is_survey_answer_view %}
    <div class="form-group survey-long-answer">
        <label class="control-label">{{ blk.prompt }}</label>
        {% if blk.explanation %}
                <p class="help-block">{{ blk.explanation|linebreaksbr }}</p>
        {% endif %}
        {% if blk.is_test %}
            {% include "blocks/_survey_words_result.tpl" answer=result.answers[blk.name].answer %}
        {% else %}
            <blockquote>{{ result.answers[blk.name].answer|force_escape|linebreaksbr }}</blockquote>
        {% endif %}
    </div>
{% else %}
    <div class="form-group survey-long-answer question-{{ nr }} {% if not blk.prompt %}noprompt{% endif %}">
        <label class="control-label" for="{{ #id }}">{{ blk.prompt }}</label>
        {% if blk.explanation %}
             <p class="help-block">{{ blk.explanation|linebreaksbr }}</p>
        {% endif %}
        <div>
            <textarea type="text" class="form-control do_autoheight" rows="4" name="{{ blk.name }}" id="{{ #id }}">{{ answers[blk.name]|escape }}</textarea>
        </div>
    </div>
    {% if blk.is_required %}
        {% validate id=#id name=blk.name type={presence} %}
    {% endif %}
{% endif %}
