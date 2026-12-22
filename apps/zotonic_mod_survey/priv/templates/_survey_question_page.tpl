{% block question_page %}
	{% if page_nr == 1 and id.survey_is_autostart %}
		{% block autostart_body %}
			{% include "_survey_autostart_body.tpl" %}
		{% endblock %}
	{% endif %}

    {% if id.survey_is_disabled and id.is_editable %}
		<p class="alert alert-info">{_ This form is disabled. Because you can edit, you can proceed for testing. _}</p>
    {% endif %}

	{% wire id=#q type="submit"
		postback={survey_next
			id=id
			page_nr=page_nr
			is_feedback_view=is_feedback_view
			feedback_submitter=feedback_submitter
			answers=answers
			answers_novalidate=answers_novalidate
			answer_user_id=answer_user_id
			history=history
			editing=editing
			element_id=element_id|default:"survey-question"
			viewer=viewer
			survey_session_nonce=survey_session_nonce
		}
		delegate="mod_survey"
	%}
	<form class="form-survey survey-{{ id.name }}" id="{{ #q }}" data-id="{{ id }}" method="post" action="postback">
		<fieldset>
			{% if not id.is_a.poll and pages > 1 %}
				{% with page_nr > 1 and id.is_survey_non_linear and id|survey_is_history_back:1 as show_back %}
	                {% if id.survey_progress == 'nr' %}
	                    <legend>
	                        {% if show_back %}
	                            <button class="btn btn-default btn-sm" name="z_survey_start" type="submit">{_ &lt; Back to start _}</button>
	                        {% endif %}
	                        {{ page_nr }}<span class="total">/{{ pages }}</span>
	                    </legend>
	                {% elseif id.survey_progress == 'bar' %}
	                    <div class="progress">
	                      <div class="bar" style="width: {{ page_nr * 100 / pages }}%;"></div>
	                    </div>
	                {% endif %}

	                {% if show_back and id.survey_progress /= 'nr' %}
	                    <button class="btn btn-default btn-sm" name="z_survey_start" type="submit">{_ &lt; Back to start _}</button>
	                {% endif %}
	            {% endwith %}
			{% endif %}

			{% block before_questions %}
			{% endblock %}

			{# Blocks with a width (25% to 75%) sit next to each other. #}
			<div class="survey-blocks">
			{% if is_feedback_view %}
				{% for blk in questions %}{% if blk.type /= "survey_hidden" %}
					{% with (blk.type == "text")|if:blk.style:blk.width as block_width %}<div class="survey-block-cell{% if block_width|match:"^w(25|33|50|66|75)$" %} survey-block-{{ block_width }}{% endif %}{% if blk.is_answers_beside|last|to_boolean %} survey-answers-beside-cell{% endif %}{% if blk.type /= "text" and blk.background_color|match:"^#([0-9a-fA-F]{3}){1,2}$" %} survey-block-bg" style="--survey-block-bg: {{ blk.background_color }}{% endif %}">{% include "_survey_block_edit_pen.tpl" %}
					{% optional include ["blocks/_block_view_",blk.type,".tpl"]|join
								id=id
								blk=blk
								result=feedback_result
	                            answer_user_id=answer_user_id|default:m.acl.user
								editing=editing
								nr=forloop.counter
								is_survey_answer_view
					%}
					</div>{% endwith %}
				{% endif %}{% endfor %}
			{% else %}
				{% with answers ++ answers_novalidate as answers_prefill %}
					{% for blk in questions %}
						{% with (blk.type == "text")|if:blk.style:blk.width as block_width %}<div class="survey-block-cell{% if block_width|match:"^w(25|33|50|66|75)$" %} survey-block-{{ block_width }}{% endif %}{% if blk.is_answers_beside|last|to_boolean %} survey-answers-beside-cell{% endif %}{% if blk.type /= "text" and blk.background_color|match:"^#([0-9a-fA-F]{3}){1,2}$" %} survey-block-bg" style="--survey-block-bg: {{ blk.background_color }}{% endif %}">{% include "_survey_block_edit_pen.tpl" %}
						{% if blk.is_editor_only and not id.is_editable %}
							<div class="survey-editor-only-answer">
								<span class="survey-editor-only-label">{_ Editor only _}</span>
								{% optional include ["blocks/_block_view_",blk.type,".tpl"]|join
										id=id
										blk=blk
										answers=answers_prefill
										result=readonly_result
					                            answer_user_id=answer_user_id|default:m.acl.user
										editing=editing
										nr=forloop.counter
										is_survey_answer_view
								%}
							</div>
						{% elseif blk.is_editor_only %}
							<div class="survey-editor-only-answer">
								<span class="survey-editor-only-label">{_ Editor only _}</span>
								{% optional include ["blocks/_block_view_",blk.type,".tpl"]|join
										id=id
										blk=blk
										answers=answers_prefill
					                            answer_user_id=answer_user_id|default:m.acl.user
										editing=editing
										nr=forloop.counter
								%}
							</div>
						{% else %}
							{% optional include ["blocks/_block_view_",blk.type,".tpl"]|join
									id=id
									blk=blk
									answers=answers_prefill
		                            answer_user_id=answer_user_id|default:m.acl.user
									editing=editing
									nr=forloop.counter
							%}
						{% endif %}
						</div>{% endwith %}
					{% endfor %}
				{% endwith %}
			{% endif %}
			</div>

			{% block after_questions %}
			{% endblock %}
		</fieldset>

		<div class="alert alert-danger z_invalid">
			{% if id.is_survey_non_linear and id|survey_is_history_back:history %}
				{_ Not all the required fields are filled in. You can go back to the previous page without saving your answers. _}
				<br>
				<br>
				<button class="btn btn-default" formnovalidate type="submit">{_ Back without saving _}</button>
			{% else %}
				{_ Please fill in all the required fields. _}
			{% endif %}
		</div>

		{% if editing and viewer == 'dialog' %}
			<div class="modal-footer modal-footer-sticky">
		{% else %}
			<div class="form-actions">
		{% endif %}

		{% if is_feedback_view %}
			<button class="btn btn-primary btn-lg survey-next" type="submit">{_ Continue _}</button>
		{% else %}
			{% with questions|survey_page_options as options %}

				{% if id|survey_is_history_back:history %}
					{% if id.is_survey_non_linear %}
						<button class="btn btn-default" name="z_survey_back" type="submit">{_ Back _}</button>
					{% else %}
						<button class="btn btn-default" formnovalidate type="submit">{_ Back _}</button>
					{% endif %}
				{% endif %}

				{% if not editing or pages > 1 %}
					{% if editing and viewer == 'dialog' %}
						<button id="{{ #close_without_saving }}" class="btn btn-default" type="button">
							{_ Close without saving _}
						</button>
						{% wire id=#close_without_saving action={dialog_close} %}
					{% elseif not id.survey_is_autostart or page_nr > 1 %}
						{% with (viewer == 'overlay')|if
									:{overlay_close}
									:(
										(viewer == 'dialog')|if
											:{dialog_close}
											:{redirect id=id}
									)
							as close_action
						%}
							{% if id|survey_is_save_intermediate %}
								{# Save the answers to the intermediate answers, and then show dialog if user wants to stop. #}
								<button id="{{ #save }}" class="btn btn-default" name="z_survey_save" formnovalidate type="submit" title="{_ Save your answers without submitting them yet so you can continue later. _}">
									{_ Continue later _}
								</button>
								{% wire name="survey-stop-confirm"
										action={confirm
											text=[
												_"Do you want to stop for now and continue later?",
												"<br>",
												_"Your answers will be saved so that you can return later to submit them."
											]
											ok=_"Stop and continue later"
											cancel=_"Cancel"
											action=close_action
										}
								%}
								{% wire name="survey-close" action=close_action %}
							{% else %}
								{# No intermediate answers saved, directly ask user if they want to stop. #}
								<button id="{{ #cancel }}" class="btn btn-default" type="button">{_ Stop _}</button>
								{% wire id=#cancel
										action={confirm
											text=_"Are you sure you want to stop without saving?"
											ok=_"Stop without saving"
											cancel=_"Cancel"
											action=close_action
										}
								%}
							{% endif %}
						{% endwith %}
					{% endif %}
				{% else %}
					<button id="{{ #cancel }}" class="btn btn-lg btn-default" type="button">{_ Close without saving _}</button>
					{% wire id=#cancel action={dialog_close} %}
				{% endif %}

				{% if editing %}
					<button type="submit" class="btn btn-primary btn-lg">{% if page_nr == pages %}{_ Save _}{% else %}{_ Next _}{% endif %}</button>
					{% if page_nr == pages %}
						<button type="submit" class="btn btn-primary btn-lg" name="submit-email">{_ Save &amp; Email _}</button>
					{% endif %}
				{% elseif not options.is_stop_page and not questions|survey_is_submit %}
					{% if page_nr == pages or questions|survey_is_pagebreak_submit %}
						<button type="submit" class="btn btn-primary btn-lg survey-submit">{_ Submit _}</button>
					{% else %}
						<button type="submit" class="btn btn-primary btn-lg survey-next">{_ Next _}</button>
					{% endif %}
				{% endif %}

			{% endwith %}
		{% endif %}
		{% if id.is_editable and not editing %}
			{# Used by the editor's side panel to open the page with a question. Keep this the last button. #}
			<button type="submit" name="z_survey_goto" value="" formnovalidate hidden></button>
		{% endif %}
		</div>
	</form>
	{% if id.is_editable %}
	{% javascript %}
		// The pen next to a question: inside the editor's side panel it shows the question in the
		// editor beside it, instead of opening a new page. A click anywhere else in a question
		// lets the editor follow.
		document.getElementById('{{ #q }}')?.addEventListener('click', function(event) {
			const pen = event.target.closest('.survey-edit-block');
			const name = (pen || event.target.closest('.survey-block-cell')?.querySelector('.survey-edit-block'))?.dataset.blockName;
			if (!name) return;
			let tools = null;
			try { tools = window.parent !== window && window.parent.z_survey_editor_tools; } catch (e) { tools = null; }
			if (!tools || !tools.goToBlockName) return;
			if (pen) {
				event.preventDefault();
				tools.goToBlockName(name);
			} else {
				tools.followBlockName?.(name);
			}
		});
	{% endjavascript %}
	{% endif %}

    {# Under the Next button: editors can test the survey without answering the required questions. #}
    {% if id.is_editable and not is_feedback_view %}
        <div class="survey-editor-skip" id="{{ #skip }}" data-survey-id="{{ id }}" data-form="{{ #q }}"
             data-required="{% for blk in questions %}{% if blk.is_required %}{{ forloop.counter }} {% endif %}{% endfor %}">
            <div class="checkbox">
                <label>
                    <input type="checkbox" class="nosubmit survey-editor-skip-required">
                    {_ Skipping required questions allowed _}
                </label>
            </div>
            <p class="help-block">{_ As you are allowed to edit this survey, you can skip the required questions to test it. A * is shown next to the required questions. _}</p>
        </div>
        {% javascript %}
            (function() {
                const box = document.getElementById('{{ #skip }}');
                const form = document.getElementById(box?.dataset.form);
                if (!box || !form) return;
                const check = box.querySelector('.survey-editor-skip-required');
                const key = 'survey-skip-required-' + box.dataset.surveyId;
                try { check.checked = sessionStorage.getItem(key) === '1'; } catch (e) { }
                // While skipping is on, a * is shown after the prompt of every required question.
                const showStars = () => form.classList.toggle('survey-show-required', check.checked);
                check.addEventListener('change', () => {
                    try { sessionStorage.setItem(key, check.checked ? '1' : ''); } catch (e) { }
                    showStars();
                });
                showStars();
                // Mark the required questions.
                box.dataset.required.trim().split(/\s+/).filter(Boolean).forEach(nr => {
                    form.querySelectorAll('.question-' + nr).forEach(q => q.classList.add('survey-question-required'));
                });
                // Skipping: on submit, empty fields are left out of the validation (and are not sent).
                // Fields with an answer are still checked, such as an email address.
                const isEmpty = el => {
                    if (el.type === 'radio' || el.type === 'checkbox') {
                        return !Array.from(form.elements).some(other => other.name === el.name && other.checked);
                    }
                    if (el.tagName === 'SELECT' && el.multiple) return el.selectedOptions.length === 0;
                    return String(el.value ?? '').trim() === '';
                };
                form.addEventListener('submit', event => {
                    if (!check.checked || event.submitter?.formNoValidate) return;
                    const skipped = [];
                    Array.from(form.elements).forEach(el => {
                        if (!el.name || el.disabled || !jQuery(el).data('z_postback_validation')) return;
                        if (!isEmpty(el)) return;
                        Array.from(form.elements)
                            .filter(other => other.name === el.name && !other.disabled)
                            .forEach(other => { other.disabled = true; skipped.push(other); });
                    });
                    if (skipped.length) setTimeout(() => skipped.forEach(el => { el.disabled = false; }), 1000);
                }, true);
            })();
        {% endjavascript %}
    {% endif %}
	{% javascript %}
		$('body').removeClass('survey-start').addClass('survey-question');

        {% if viewer == 'overlay' %}
            if ($(".overlay-content-wrapper").length > 0) {
            	$(".overlay-content-wrapper").get(0).scrollTo(0, 0);
            }
        {% elseif viewer == 'dialog' %}
        {% else %}
            var pos = $('#{{ #q }}').position();
            if (pos.top < $(window).scrollTop() + 100) {
                $(window).scrollTop(pos+100);
            }
        {% endif %}
	{% endjavascript %}

	{% if page_nr == 1 and id.survey_is_autostart %}
		{% block autostart_footer %}
			{% optional include "_survey_autostart_footer.tpl" %}
		{% endblock %}
	{% endif %}
{% endblock %}

{% block question_page_after %}
{% endblock %}
