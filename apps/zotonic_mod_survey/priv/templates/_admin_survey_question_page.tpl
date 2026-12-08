<li class="page" id="{{ #p }}">
    <header class="survey-page-header">
        <h3><button type="button" class="survey-page-toggle" aria-expanded="true">{_ Page _} <span class="survey-page-number"></span></button></h3>
        <div class="options btn-group">
            <a class="btn btn-default btn-sm dropdown-toggle" data-toggle="dropdown" href="#" aria-label="{_ Page actions _}">{_ Page actions _}</a>
		<ul class="dropdown-menu dropdown-menu-right" role="menu">
			<li><a tabindex="-1" href="#question-prepend">{_ Add question _}</a></li>
			<li class="divider"></li>
			<li><a tabindex="-1" href="#page-above">{_ Add page above _}</a></li>
			<li><a tabindex="-1" href="#page-below">{_ Add page below _}</a></li>
			<li class="divider"></li>
			<li><a tabindex="-1" href="#page-delete">{_ Delete page _}</a></li>
			<li class="divider"></li>
            <li><a tabindex="-1" href="#questions-expand-all" class="survey-questions-expand-all">{_ Expand all _}</a></li>
            <li><a tabindex="-1" href="#questions-collapse-all" class="survey-questions-collapse-all">{_ Collapse all _}</a></li>
            <li class="divider"></li>
			<li><a tabindex="-1" href="#outline-toggle">{_ Toggle outline view _}</a></li>
		</ul>
        </div>
    </header>

	<div class="questions">
		<ul class="question-list">
			{% for blk in qs %}
				{% include "_admin_survey_question_q.tpl" %}
			{% endfor %}
		</ul>
		<p class="survey-no-questions">{_ No questions _}</p>
		<ul class="survey-add-actions">
			<li><a href="#question-append" class="btn btn-default survey-add-action">{_ Add question _}</a></li>
		</ul>
	</div>

	{% with js|survey_page_options as options %}
	<div class="jumps">
		<div class="form-group survey-page-options">
            <h4 class="survey-page-options-heading">
                {_ Page options _}
            </h4>
            <p class="survey-page-options-description">{_ Navigation settings for this page. _}</p>
			{% block survey_page_options %}
				<label class="checkbox">
					<input type="checkbox" class="{% if nosubmit %}nosubmit{% endif %}" name="page-options-is_stop_page" {% if options.is_stop_page %}checked{% endif %}>
					{_ Remove "Next" button. No answers will be submitted unless you add a button jump to a next page. _}
				</label>
				<label class="checkbox">
					<input type="checkbox" class="{% if nosubmit %}nosubmit{% endif %}" name="page-options-is_no_back" {% if options.is_no_back %}checked{% endif %}>
					{_ No "Back" button to this page. If correct/wrong feedback is filled in, then show it directly after this page. _}
				</label>
			{% endblock %}
		</div>

		<ul class="jump-list">
			{% for blk in js %}
				{% if blk.target1 or blk.condition1 %}
					{% include "_admin_survey_question_j.tpl" target=blk.target1 condition=blk.condition1 %}
				{% endif %}
				{% if blk.target2 or blk.condition2 %}
					{% include "_admin_survey_question_j.tpl" target=blk.target2 condition=blk.condition2 %}
				{% endif %}
			{% endfor %}
		</ul>
		<ul class="survey-add-actions">
			<li><a href="#jump-add" class="btn btn-default survey-add-action">{_ Add page jump _}</a></li>
		</ul>
	</div>
	{% endwith %}
</li>
