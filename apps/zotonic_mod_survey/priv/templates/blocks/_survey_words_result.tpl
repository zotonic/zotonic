{# The answer of a short or long answer test question, with its feedback. #}
{% with answer|survey_words_result:blk as r %}
    <blockquote class="{% if r.is_answered %}survey-test-feedback {% if r.is_correct %}survey-q-ok{% else %}survey-q-not-ok{% endif %}{% endif %}">
        {% if r.is_answered %}<span class="survey-test-feedback-icon">{% if r.is_correct %}&#10004;{% else %}&#10006;{% endif %} {{ answer|force_escape|linebreaksbr }}</span>{% endif %}
    </blockquote>
    {% if r.is_answered and r.is_correct and blk.test_correct %}
        <p class="help-block survey-test-feedback-correct">{{ blk.test_correct }}</p>
    {% elseif r.is_answered and not r.is_correct and blk.test_wrong %}
        <p class="help-block survey-test-feedback-wrong">{{ blk.test_wrong }}</p>
    {% endif %}
{% endwith %}
