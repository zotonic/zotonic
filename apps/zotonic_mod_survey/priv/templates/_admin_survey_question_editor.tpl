{% lib "js/admin_survey_editor_tools.js" %}
<div id="tinyinit" style="padding: 10px 10px 0 30px;">
	<div style="display: inline-block">
		{% lazy action={script script="z_editor_init();"} action={remove target="tinyinit"} %}
	</div>
	{_ Initializing... _}
</div>

{% with id.blocks|survey_as_pages as pages %}
	<div id="admin-survey-questions" data-survey-id="{{ id }}">
        {# A drawer on the left with the question types: drag one into the survey outline, or click it
           to add it under the selected question. The list is filled from the question types dialog
           (#modal-question) by ZSurveyEditor.prototype.drawer. #}
        <div class="survey-drawer" id="survey-drawer">
            <button type="button" class="survey-drawer-tab" id="survey-drawer-tab"
                    aria-expanded="false" aria-controls="survey-drawer-panel"
                    title="{_ Add questions _}" aria-label="{_ Add questions _}">
                <span aria-hidden="true">+</span>
            </button>
            <aside class="survey-drawer-panel" id="survey-drawer-panel" aria-labelledby="survey-drawer-title" hidden>
                <div class="survey-drawer-head">
                    <h3 class="survey-drawer-title" id="survey-drawer-title">{_ Add questions _}</h3>
                    <button type="button" class="survey-drawer-close" id="survey-drawer-close"
                            title="{_ Close _}" aria-label="{_ Close _}"><span aria-hidden="true">&times;</span></button>
                </div>
                <p class="survey-drawer-hint">{_ Drag a question type into the survey outline, or click it to add it under the selected question. _}</p>
                <div class="survey-drawer-list"></div>
            </aside>
            <div class="survey-drawer-drop" id="survey-drawer-drop" hidden></div>
        </div>
        {% include "_admin_survey_editor_tools.tpl" %}
        <section class="survey-question-column" aria-label="{_ Questions _}">
        <header class="survey-column-header">
            <h3>{_ Questions _}</h3>
        </header>
        <div class="survey-question-scroll" tabindex="0" aria-label="{_ Survey questions _}">
		<ol class="pages">
			{% for qs,js in pages %}
				{% include "_admin_survey_question_page.tpl" %}
			{% endfor %}
		</ol>
        <p class="survey-no-pages">{_ No question pages _}</p>
        </div>
		<ul class="survey-add-actions">
			<li><a href="#page-append" class="btn btn-default survey-add-action">{_ Add page _}</a></li>
		</ul>
        </section>
	</div>
{% endwith %}

<!-- Block select dialog -->

<div id="modal-question" class="modal fade" tabindex="-1" role="dialog" aria-labelledby="survey-add-title">
    <div class="modal-dialog modal-lg" role="document">
        <div class="modal-content">
            <div class="modal-header">
                <button type="button" class="close" data-dismiss="modal" aria-label="{_ Close _}"></button>
                <h3 id="survey-add-title">{_ Add a question or block _}</h3>
            </div>
            <div class="modal-body">
                <p class="help-block">{_ Choose a type to add it to this page. _}</p>
                <section class="survey-block-group">
                    <h4>{_ Questions _}</h4>
                    <div class="survey-block-choices">
                        <button type="button" class="survey-block-choice" data-block-type="survey_short_answer">
                            <strong>{_ Short answer _}</strong>
                            <span>{_ A single line of text, a number, email, phone number or date. _}</span>
                        </button>
                        <button type="button" class="survey-block-choice" data-block-type="survey_long_answer">
                            <strong>{_ Long answer _}</strong>
                            <span>{_ A longer response with multiple lines of text. _}</span>
                        </button>
                        <button type="button" class="survey-block-choice" data-block-type="survey_yesno">
                            <strong>{_ Yes or no _}</strong>
                            <span>{_ Choose between two answers. _}</span>
                        </button>
                        <button type="button" class="survey-block-choice" data-block-type="survey_thurstone">
                            <strong>{_ Multiple choice or quiz _}</strong>
                            <span>{_ Choose one or more answers from a list. _}</span>
                        </button>
                        <button type="button" class="survey-block-choice" data-block-type="survey_likert">
                            <strong>{_ 5-point scale _}</strong>
                            <span>{_ Rate agreement from disagree to agree. _}</span>
                        </button>
                        <button type="button" class="survey-block-choice" data-block-type="survey_matching">
                            <strong>{_ Matching _}</strong>
                            <span>{_ Match each item with an answer. _}</span>
                        </button>
                        <button type="button" class="survey-block-choice" data-block-type="survey_narrative">
                            <strong>{_ Fill in the gaps _}</strong>
                            <span>{_ Complete a sentence with text fields or choices. _}</span>
                        </button>
                        <button type="button" class="survey-block-choice" data-block-type="survey_country">
                            <strong>{_ Country _}</strong>
                            <span>{_ Choose a country from a list. _}</span>
                        </button>
                    </div>
                </section>
                <section class="survey-block-group">
                    <h4>{_ Content and navigation _}</h4>
                    <div class="survey-block-choices">
                        <button type="button" class="survey-block-choice" data-block-type="header">
                            <strong>{_ Heading _}</strong>
                            <span>{_ Introduce a section of the survey. _}</span>
                        </button>
                        <button type="button" class="survey-block-choice" data-block-type="text">
                            <strong>{_ Text, image, video _}</strong>
                            <span>{_ Add an introduction or explanation with rich text and media. _}</span>
                        </button>
                        <button type="button" class="survey-block-choice" data-block-type="survey_button">
                            <strong>{_ Button _}</strong>
                            <span>{_ Create a jump to another question or block. _}</span>
                        </button>
                    </div>
                </section>
                <section class="survey-block-group">
                    <h4>{_ Advanced _}</h4>
                    <div class="survey-block-choices">
                        <button type="button" class="survey-block-choice" data-block-type="survey_hidden">
                            <strong>{_ Hidden input _}</strong>
                            <span>{_ Store a value without showing an input to the respondent. _}</span>
                        </button>
                        {% if m.acl.use.mod_admin %}
                        <button type="button" class="survey-block-choice" data-block-type="survey_category">
                            <strong>{_ Options from a page category _}</strong>
                            <span>{_ Use pages in a category as answer options. _}</span>
                        </button>
                        <button type="button" class="survey-block-choice" data-block-type="survey_upload">
                            <strong>{_ File upload _}</strong>
                            <span>{_ Only on the last questions page. The file is attached to the result email. _}</span>
                        </button>
                        <button type="button" class="survey-block-choice" data-block-type="page">
                            <strong>{_ Existing page or media _}</strong>
                            <span>{_ Include another page, video or image. _}</span>
                        </button>
                        {% endif %}
                    </div>
                </section>
            </div>
            <div class="modal-footer">
                <button type="button" class="btn btn-default" data-dismiss="modal">{_ Cancel _}</button>
            </div>
        </div>
    </div>
</div>

<!-- Templates -->

<div id="page-template" class="hide">
	<ul>
		{% include "_admin_survey_question_page.tpl" qs=[] js=[] nosubmit %}
	</ul>
</div>

<div id="question-template" class="hide">
	<ul>
		<li class="block" id="{{ #s }}">
			<!-- The template _admin_survey_question_q.tpl will be inserted here -->
		</li>
	</ul>
</div>

<div id="jump-template" class="hide">
	<ul>
		{% include "_admin_survey_question_j.tpl" blk=[] nosubmit %}
	</ul>
</div>

{% javascript %}
    window.z_survey_editor_tools = new ZSurveyEditorTools(document.getElementById('admin-survey-questions'));
	$('#admin-survey-questions').on('click', '.block-page a.page-connect', function(event) {
	    window.zBlockConnectTrigger = this;
	    z_event("admin-q-block-connect", {});
	    event.preventDefault();
	});

    $('#admin-survey-questions').on('click', '.block-page a.page-disconnect', function(event) {
        event.preventDefault();
        zAdminDisconnectPage(this);
    });

	window.zAdminBlockConnectDone = function(v) {
        const block = $(window.zBlockConnectTrigger).closest('.block-page');
        const preview = block.find('.rsc-item-wrapper');
        const connected = !!v.object_id;
        block.find('input[name="blocks[].rsc_id"]').val(v.object_id);
        block.find('.page-connect').prop('hidden', connected);
        block.find('.page-disconnect').prop('hidden', !connected);
        preview.empty();
        if (connected) {
            z_notify("update", {z_delegate: 'mod_admin', id: v.object_id, z_target_id: preview.attr('id')});
        }
        block.closest('form').trigger('change').trigger('z:editorChange');
    };

	$('#admin-survey-questions').on('click', '.rsc-item h5 a', function(event) {
	    var rsc_id = $(this).attr('href').replace('#', '');
	    z_event("admin-edit-basics", {
	                        id: rsc_id,
	                        element_id: $(this).closest(".rsc-item").attr('id'),
	                        template: "_rsc_item.tpl",
	                        edit_dispatch: "{{ edit_dispatch }}"
	                });
	    event.preventDefault();
	});
{% endjavascript %}

{% wire name="admin-q-block-connect"
        action={dialog_open
        			intent="select"
                    subject_id=id
                    predicate=""
                    template="_action_dialog_connect.tpl"
                    title=_"Find page"
                    callback="window.zAdminBlockConnectDone"
                    autoclose
                    is_zlink
                    width="large"
                }
%}

{% wire name="admin-edit-basics" action={dialog_edit_basics template="_rsc_item.tpl"} %}
