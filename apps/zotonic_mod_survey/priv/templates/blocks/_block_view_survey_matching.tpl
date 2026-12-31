{% include "_survey_block_name_check.tpl" %}

{% if is_survey_answer_view %}
    {% with blk|survey_prepare_matching as props %}
        <div class="form-group survey-matching">
            <label class="control-label">{{ blk.prompt }}</label>
            {% if blk.explanation %}
                <p class="help-block">{{ blk.explanation|linebreaksbr }}</p>
            {% endif %}
            {% if blk.is_test %}
                {% with result.answers|survey_matching_result:blk as r %}
                    <ul>
                        {% for item in r.items %}
                            {% if item.answer|is_defined %}
                                <li class="survey-test-feedback {% if item.is_correct %}survey-q-ok{% else %}survey-q-not-ok{% endif %}">
                                    <span class="survey-test-feedback-icon">
                                        {% if item.is_correct %}&#10004;{% else %}&#10006;{% endif %}
                                        {{ item.text|escape }} &ndash; <b>{{ item.answer|escape }}</b>
                                    </span>
                                </li>
                            {% else %}
                                <li>{{ item.text|escape }} &ndash;</li>
                            {% endif %}
                        {% endfor %}
                    </ul>
                    {% if r.is_answered and r.is_correct and blk.test_correct %}
                        <p class="help-block survey-test-feedback-correct">{{ blk.test_correct }}</p>
                    {% elseif r.is_answered and not r.is_correct and blk.test_wrong %}
                        <p class="help-block survey-test-feedback-wrong">{{ blk.test_wrong }}</p>
                    {% endif %}
                {% endwith %}
            {% else %}
            <ul>
                {% for val,item in props.items %}
                <li>
                    {% with result.answers[[blk.name, "_", val]|join|to_binary].answer as ans %}
                        {{ item|escape }} &ndash; <b>{{ props.options[ans]|escape }}</b>
                    {% endwith %}
                </li>
                {% endfor %}
            </ul>
            {% endif %}
        </div>
    {% endwith %}
{% elseif blk.is_test %}
    {% include "blocks/_block_view_survey_matching_test.tpl" %}
{% else %}
    {% with blk|survey_prepare_matching as props %}
    <div class="form-group survey-matching question-{{ nr }} {% if not blk.prompt %}noprompt{% endif %}">
        <label class="control-label">{{ blk.prompt }}</label>
        {% if blk.explanation %}
             <p class="help-block">{{ blk.explanation|linebreaksbr }}</p>
        {% endif %}
        <div class="controls">
        {% for val,item in props.items %}
            {% with forloop.counter as index %}
            {% with [blk.name, "_", val]|join|to_binary as nm %}
            {% with answers[nm] as ans %}
                <label for="{{ #match.index }}">{{ item|escape }}</label>
                <select id="{{ #match.index }}" name="{{ nm }}">
                    <option></option>
                    {% for v,opt in props.menu_options %}
                        <option value="{{ v|escape }}" {% if v == ans or (props.options[ans]|is_defined and props.options[ans] == opt) %}selected="selected"{% endif %}>{{ opt|escape }}</option>
                    {% endfor %}
                </select>
                {% if blk.is_required %}
                    {% validate id=#match.index name=nm type={presence} %}
                {% endif %}
            {% endwith %}
            {% endwith %}
            {% endwith %}
        {% endfor %}
        </div>
    </div>
    {% endwith %}
{% endif %}