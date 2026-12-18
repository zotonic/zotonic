{% include "_survey_block_name_check.tpl" %}
{% if is_survey_answer_view %}
    <div class="form-group survey-likert">
        <label class="control-label">{{ blk.prompt }}</label>
        {% if blk.explanation %}
                <p class="help-block">{{ blk.explanation|linebreaksbr }}</p>
        {% endif %}
        {% with result.answers[blk.name].answer as ans %}
        {% with blk.scale|to_integer|default:5 as scale %}
            <div class="controls">
                <span>
                    {{ blk.disagree|default:_"Strongly Disagree" }}
                </span>
                &nbsp;
                {% for a in 1|range:scale %}
                    {% if ans|to_integer == a %}<span>&#x25C9;</span>
                    {% else %}<span>&#x25EF;</span>
                    {% endif %}
                    &nbsp;
                {% endfor %}
                <span>
                    {{ blk.agree|default:_"Strongly Agree" }}
                </span>
            </div>
        {% endwith %}
        {% endwith %}
    </div>
{% else %}
    {% with answers[blk.name] as value %}
    <div class="form-group survey-likert question-{{ nr }} {% if not blk.prompt %}noprompt{% endif %}">
        <label class="control-label">{{ blk.prompt }}</label>
        {% if blk.explanation %}
             <p class="help-block">{{ blk.explanation|linebreaksbr }}</p>
        {% endif %}
        {# First the words on both sides, wrapped as narrow as they can be; then the points spread over
           the space between them, as large as that space allows. #}
        <div class="survey-likert-line">
            <span class="survey-likert-word survey-likert-word-start">
                {{ blk.disagree|default:_"Strongly Disagree" }}
            </span>
            {# 1 … the number of points (2 to 10, 5 when not set). #}
            {% with blk.scale|to_integer|default:5 as scale %}
            <span class="survey-likert-points" style="--survey-likert-n: {{ scale }}">
            {% for a in 1|range:scale %}
                <label class="survey-likert-point-choice"><input {% if a == 1 %}id="{{ #q1 }}"{% endif %} type="radio" name="{{blk.name}}" value="{{ a }}" {% if value|to_integer == a %}checked="checked"{% endif %} aria-label="{{ a }}" /></label>
            {% endfor %}
            </span>
            {% endwith %}
            <span class="survey-likert-word survey-likert-word-end">
                {{ blk.agree|default:_"Strongly Agree" }}
            </span>
        </div>
    </div>
    {% endwith %}
    {% if blk.is_required %}
        {% validate id=#q1 name=blk.name type={presence} %}
    {% endif %}
{% endif %}
