{# Personal results #}

{% with m.survey.did_survey_results[id] as result %}
    {# A form with a pass percentage but no questions with points is no test: show the answers #}
    {% if result.score %}
        {% with result.score.max_points as max_points %}
            {% with result.score.is_passed as is_passed %}
                <h2>
                    {{ result.score.percentage }}% &ndash;
                    {% if is_passed %}
                        {_ Passed _}
                    {% else %}
                        {_ Failed _}
                    {% endif %}
                </h2>

                <table class="table" style="width: auto">
                    <tr>
                        <td>{_ Points _}</td>
                        <th style="text-align: right">{{ result.points }} / {{ max_points }}</th>
                    </tr>
                    <tr>
                        <td>{_ Needed for pass _}</td>
                        <th style="text-align: right">{{ result.score.pass_percentage }}%</th>
                    </tr>
                    <tr>
                        <td>{_ Your result _}</td>
                        <th style="text-align: right">{{ result.score.percentage }}%</th>
                    </tr>
                </table>

                {% if (is_passed or id.survey_show_results /= 3) %}
                    {% for blk in id.blocks %}
                        {% if blk.is_hide_result or blk.type == 'survey_hidden' %}
                            {# nothing #}
                        {% elseif blk.name != 'survey_feedback' %}
                            {% optional include "blocks/_block_view_"++blk.type++".tpl" blk=blk is_survey_answer_view result=result %}
                        {% endif %}
                    {% endfor %}
                {% endif %}
            {% endwith %}
        {% endwith %}
    {% else %}
        {% for blk in id.blocks %}
            {% if blk.is_hide_result or blk.type == 'survey_hidden' %}
                {# nothing #}
            {% elseif blk.name != 'survey_feedback' %}
                {% optional include "blocks/_block_view_"++blk.type++".tpl" blk=blk is_survey_answer_view result=result %}
            {% endif %}
        {% endfor %}
    {% endif %}
{% endwith %}
