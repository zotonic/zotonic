<p class="help-block">
    {_ Click on “Edit” to see and change the entered data. _}
    {_ The result can be linked to an existing person or to a newly created person. _}<br>
    {_ The email address is shown if there is a question with label “email” or if there is a person with an email address that has been linked. _}
</p>

{% with m.rsc[q.id].id|default:id as id %}
{% if id.is_editable %}
    {% with m.survey.result_columns[id].html as columns %}
    {% with m.survey.list_results_page[id][page|default:q.page|default:1] as rs_page %}
    {% with rs_page.result as rs %}
    {% with rs|filter_by:"score" as scored_results %}
    {% if rs %}
        {% with m.survey.has_score_revision[id] as can_undo %}
            {% if scored_results or can_undo or id|survey_test_max_points or m.survey.has_points[id] %}
                <p>
                    {% button class="btn btn-default" text=_"Recalculate scores…"
                              postback={preview_scores id=id} delegate="survey_admin" %}
                    {% if can_undo %}
                        {% button class="btn btn-default" text=_"Undo recalculation…"
                                  postback={preview_scores id=id is_undo} delegate="survey_admin" %}
                    {% endif %}
                </p>
            {% endif %}
        {% endwith %}
        <table class="table table-striped">
            <tr>
                <th style="text-align:right">#</th>
                <th>{_ Date _}</th>
                <th>{_ Status _}</th>
                <th>{_ Person _}</th>
                <th>{_ Email _}</th>
                {% for col, colname in columns %}
                    <th>{{ colname }}</th>
                {% endfor %}
                {% if scored_results %}
                    <th style="text-align: right; width: 10%; min-width: 30px;">{_ Score _}</th>
                    <th style="text-align: right; width: 10%; min-width: 30px;">{_ Points _}</th>
                    <th style="width: 10%; min-width: 30px;">{_ Pass? _}</th>
                {% endif %}
                <th></th>
            </tr>
            {% for r in rs %}
            {% with r.id as r_id %}
            {% with r.props.answers as answers %}
                <tr class="do_clickable" id="survey-result-{{ r_id }}">
                    <td style="text-align:right"><span class="muted">{{ r.nr }}.</span></td>
                    <td>
                        {{ r.created|date:_"Y-m-d H:i" }}
                    </td>
                    {% include "_admin_survey_editor_result_status.tpl"
                        id=id
                        answer_id=r_id
                        result=r
                    %}
                    <td>
                        {% if r.user_id %}
                            <a href="{% url admin_edit_rsc id=r.user_id %}">
                                {% include "_name.tpl" id=r.user_id sudo %}
                            </a>
                            <a id="{{ #link.r_id }}" class="btn btn-default btn-xs">{_ Change _}</a>
                            {% if not r.is_anonymous and r.user_id %}
                                <span class="muted">({{ r.user_id }})</span>
                            {% endif %}
                            {% wire id=#link.r_id
                                    action={dialog_open
                                        template="_dialog_survey_link_person.tpl"
                                        id=id
                                        answer_id=r_id
                                        answers=answers
                                        title=_"Link with person"
                                    }
                            %}
                        {% else %}
                            <span>
                                {% if answers['name'].answer %}
                                    {{ answers['name'].answer|escape }}
                                {% elseif answers['Naam'].answer %}
                                    {{ answers['Naam'].answer|escape }}
                                {% else %}
                                    {{ answers['name_first'].answer|escape }}
                                    {{ answers['name_surname_prefix'].answer|escape }}
                                    {{ answers['name_surname'].answer|escape }}
                                {% endif %}
                            </span>
                            <a id="{{ #link.r_id }}" class="btn btn-default btn-xs">{_ Link with person _}</a>
                            {% wire id=#link.r_id
                                    action={dialog_open
                                        template="_dialog_survey_link_person.tpl"
                                        id=id
                                        answer_id=r_id
                                        answers=answers
                                        title=_"Link with person"
                                    }
                            %}
                        {% endif %}
                    </td>
                    <td>
                        {% if answers['email'].answer %}
                            <a href="mailto:{{ answers['email'].answer|urlencode }}">
                                {{ answers['email'].answer|escape }}
                            </a>
                        {% elseif answers['Email'].answer %}
                            <a href="mailto:{{ answers['Email'].answer|urlencode }}">
                                {{ answers['Email'].answer|escape }}
                            </a>
                        {% elseif r.user_id.email %}
                            <a href="mailto:{{ r.user_id.email }}">{{ r.user_id.email }}</a>
                        {% endif %}
                    </td>
                    {% with id|survey_result_column_values:r:columns:"html" as vs %}
                        {% for col,_ in columns %}
                            <td>
                                {{ vs[col] }}
                            </td>
                        {% endfor %}
                    {% endwith %}
                    {% if r.score %}
                        <td style="text-align: right">{{ r.score.percentage }}%</td>
                        <td style="text-align: right">{{ r.points }} / {{ r.score.max_points }}</td>
                        <td>
                            {% if r.score.is_passed %}
                                {_ Passed _}
                            {% else %}
                                {_ Failed _}
                            {% endif %}
                        </td>
                    {% elseif scored_results %}
                        <td></td><td></td><td></td>
                    {% endif %}
                    <td>
                        <div class="pull-right">
                            {% button class="btn btn-default" text=_"View answers"
                                      action={dialog_open
                                          template="_dialog_survey_result_view.tpl"
                                          id=id
                                          answer_id=r_id
                                          on_success={replace
                                              target=["survey-result-status-",r_id]|join
                                              template="_admin_survey_editor_result_status_update.tpl"
                                              id=id
                                              answer_id=r_id
                                          }
                                          title=_"Survey result"
                                          width="large"
                                      }
                            %}
                            {% button class="btn btn-default" text=_"Delete"
                                      postback={survey_remove_result_confirm id=id answer_id=r_id}
                                      delegate="mod_survey"
                            %}
                        </div>
                    </td>
                </tr>
            {% endwith %}
            {% endwith %}
            {% endfor %}
        </table>
        {% pager result=rs_page dispatch=`admin_survey_editor` id=id qargs hide_single_page %}
    {% else %}
        <p>{_ No results yet. _}</p>
    {% endif %}
    {% endwith %}
    {% endwith %}
    {% endwith %}
    {% endwith %}
{% endif %}
{% endwith %}
