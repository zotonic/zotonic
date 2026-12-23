{% lib "js/admin_survey_date_limit.js" "js/admin_survey_editor_tools.js" "js/admin_survey_languages.js" "js/admin_survey_question_languages.js" %}
<div id="tinyinit" style="padding: 10px 10px 0 30px;">
	<div style="display: inline-block">
		{% lazy action={script script="z_editor_init();"} action={remove target="tinyinit"} %}
	</div>
	{_ Initializing... _}
</div>

{# Only make fields for the languages in use, admin_survey_languages.js adds the others. #}
{% with id|survey_editor_languages as widget_languages %}
{% with id.blocks|survey_as_pages as pages %}
	<div id="admin-survey-questions" data-languages-label="{_ Language _}" data-survey-id="{{ id }}">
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
            {# With the survey outline folded away, its icons take the place of the title: open the
               outline, Add questions, the flow overview, expand, collapse, search, problems. #}
            <nav class="survey-outline-rail" id="survey-outline-rail" aria-label="{_ Survey outline _}" hidden>
                <button type="button" class="survey-rail-open" title="{_ Open outline _}" aria-label="{_ Open outline _}"><span class="fa fa-angle-double-left" aria-hidden="true"></span></button>
                <hr>
                <button type="button" class="survey-rail-add" title="{_ Add questions _}" aria-label="{_ Add questions _}"><span aria-hidden="true">+</span></button>
                <button type="button" class="survey-rail-flow" title="{_ Flow overview _}" aria-label="{_ Flow overview _}"><span class="fa fa-sitemap" aria-hidden="true"></span></button>
                <button type="button" class="survey-rail-expand" title="{_ Expand all _}" aria-label="{_ Expand all _}"><span class="fa fa-angle-double-down" aria-hidden="true"></span> <span aria-hidden="true">{_ Expand _}</span></button>
                <button type="button" class="survey-rail-collapse" title="{_ Collapse all _}" aria-label="{_ Collapse all _}"><span class="fa fa-angle-double-up" aria-hidden="true"></span> <span aria-hidden="true">{_ Collapse _}</span></button>
                <button type="button" class="survey-rail-search" title="{_ Search questions _}" aria-label="{_ Search questions _}" aria-expanded="false" aria-controls="survey-question-search"><span class="fa fa-search" aria-hidden="true"></span></button>
                {# Searches the questions below, not the outline. Escape or the X closes it. #}
                <div class="survey-question-search" id="survey-question-search" role="search" hidden>
                    <input type="search" class="form-control nosubmit" placeholder="{_ Search questions _}" aria-label="{_ Search questions _}" autocomplete="off">
                    <span class="survey-question-search-count" role="status"></span>
                    <button type="button" class="survey-question-search-step" data-step="-1" title="{_ Previous result _}" aria-label="{_ Previous result _}" disabled><span class="fa fa-angle-up" aria-hidden="true"></span></button>
                    <button type="button" class="survey-question-search-step" data-step="1" title="{_ Next result _}" aria-label="{_ Next result _}" disabled><span class="fa fa-angle-down" aria-hidden="true"></span></button>
                    <button type="button" class="survey-question-search-close" title="{_ Close search _}" aria-label="{_ Close search _}"><span aria-hidden="true">&times;</span></button>
                </div>
                <button type="button" class="survey-rail-problems" title="{_ Problems _}" aria-label="{_ Problems _}"><span class="fa fa-exclamation-triangle" aria-hidden="true"></span><span class="survey-rail-count" hidden></span></button>
                {# Shows or hides the grey options column of the questions. #}
                <button type="button" class="survey-rail-options" title="{_ Show or hide the question options _}" aria-pressed="true"><span class="fa fa-sliders" aria-hidden="true"></span> <span>{_ Options _}</span></button>
            </nav>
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
                            <strong>{_ Scale _}</strong>
                            <span>{_ Rate agreement from disagree to agree, on 2 to 10 points. _}</span>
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
    ZSurveyLanguages(document.getElementById('admin-survey-questions'));
    ZSurveyQuestionLanguages(document.getElementById('admin-survey-questions'));
    // The side panel: after a save it starts the survey again. Then it turns on skipping the
    // required questions and opens the page with the selected question. Without one
    // it goes to the question that was edited, or else to the question that was in view.
    (function() {
        const frame = document.querySelector('#admin-edit-preview iframe');
        const questions = document.getElementById('admin-survey-questions');
        if (!frame || !questions) return;
        const skipKey = 'survey-skip-required-{{ id }}';
        const nameOf = li => li?.querySelector('input.block-name')?.value || null;
        let edited = null, viewed = null, selected = null, pending = null, pendingAt = 0, loadCount = 0;
        // The question with the cursor. Save and the rest of the toolbar don't count as leaving it.
        const select = function(element) {
            if (element?.closest('#rscform .tab-content')) selected = element.closest('#admin-survey-questions li.block');
        };
        document.addEventListener('focusin', event => select(event.target));
        // A click in a text editor moves the focus into its iframe, without a focusin here.
        window.addEventListener('blur', () => setTimeout(function() {
            if (document.activeElement?.tagName === 'IFRAME') select(document.activeElement);
        }, 0));
        // A disabled question is not in the survey: use the nearest question on its page.
        const selectedName = function() {
            // The question with the blue line, also after a click beside its fields.
            const current = questions.offsetParent && questions.querySelector('li.block.survey-current');
            const chosen = current || selected;
            if (!chosen?.isConnected) return null;
            const enabled = li => !li.querySelector('input[name="blocks[].is_disabled"]:checked');
            for (const step of ['nextElementSibling', 'previousElementSibling']) {
                for (let li = chosen; li; li = li[step]) {
                    if (li.matches('.block') && enabled(li) && nameOf(li)) return nameOf(li);
                }
            }
            return null;
        };
        ['input', 'change'].forEach(function(type) {
            questions.addEventListener(type, function(event) {
                const name = nameOf(event.target.closest('li.block'));
                if (name) edited = name;
            }, true);
        });
        document.addEventListener('submit', function(event) {
            if (event.target.getAttribute('id') !== 'rscform' || document.getElementById('admin-edit-preview').hidden) return;
            pending = selectedName() || edited || viewed;
            pendingAt = Date.now();
            edited = null;
            // Without changes nothing is stored and the panel does not load again: go to the
            // question right away. With changes, only do so if the panel did not load.
            const loads = loadCount;
            const isChanged = event.target.hasAttribute('data-formdirty');
            setTimeout(function() { if (loads === loadCount) goToPending(); }, isChanged ? 4000 : 0);
        }, true);
        const sleep = ms => new Promise(resolve => setTimeout(resolve, ms));
        const waitFor = async function(test, ms) {
            for (let t = 0; t < (ms || 6000); t += 100) {
                const found = test();
                if (found) return found;
                await sleep(100);
            }
            return null;
        };
        // A page that just loaded can miss a click, so click again until it worked.
        const clickUntil = async function(button, test) {
            for (let i = 0; i < 6; i++) {
                button()?.click();
                const found = await waitFor(test, 2000);
                if (found) return found;
            }
            return null;
        };
        const goTo = async function(win, doc, name) {
            try { win.sessionStorage.setItem(skipKey, '1'); } catch (e) { }
            const pen = () => [...doc.querySelectorAll('.survey-edit-block')].find(p => p.dataset.blockName === name);
            const form = () => doc.querySelector('form.form-survey');
            if (!form()) {
                const start = () => doc.querySelector('.survey-start .btn-primary, .survey-start button[type="submit"]');
                if (!await waitFor(() => start() || form())) return;
                if (!form() && !await clickUntil(start, form)) return;
            }
            const found = pen() || await clickUntil(function() {
                const button = form()?.querySelector('button[name="z_survey_goto"]');
                if (button) button.value = name;
                return button;
            }, pen);
            if (!found) return;
            const skip = doc.querySelector('.survey-editor-skip-required');
            if (skip && !skip.checked) {
                skip.checked = true;
                skip.dispatchEvent(new Event('change', {bubbles: true}));
            }
            const cell = found.closest('.survey-block-cell') || found;
            cell.scrollIntoView({block: 'center', behavior: 'instant'});
            cell.classList.remove('survey-block-return');
            void cell.offsetWidth;
            cell.classList.add('survey-block-return');
        };
        // Go to the question in the page that is in the panel now. After the last page of the survey
        // there are no questions: load it again, which then goes to the question.
        const goToPending = function() {
            if (!pending || document.getElementById('admin-edit-preview').hidden) return;
            let win, doc;
            try { win = frame.contentWindow; doc = frame.contentDocument; } catch (e) { return; }
            if (!doc?.body || !/^https?:$/.test(win.location.protocol)) return;
            if (doc.querySelector('form.form-survey, .survey-start .btn-primary, .survey-start button[type="submit"]')) {
                goTo(win, doc, pending);
            } else {
                win.location.reload();
            }
        };
        // "Go to question in panel" under the three dots: show the question in the panel. When it is
        // not on the panel's current page, the panel starts the survey again and goes to it.
        $(questions).on('click', 'a[href="#question-panel"]', function(event) {
            event.preventDefault();
            const name = nameOf(this.closest('li.block'));
            if (!name) return;
            let win, doc;
            try { win = frame.contentWindow; doc = frame.contentDocument; } catch (e) { return; }
            if (!win || !/^https?:$/.test(win.location.protocol)) return;
            if ([...doc.querySelectorAll('.survey-edit-block')].some(p => p.dataset.blockName === name)) {
                goTo(win, doc, name);
                return;
            }
            pending = name;
            pendingAt = Date.now();
            win.location.reload();
        });
        frame.addEventListener('load', function() {
            let win, doc;
            try { win = frame.contentWindow; doc = frame.contentDocument; } catch (e) { return; }
            if (!doc?.body || !/^https?:$/.test(win.location.protocol)) return;
            loadCount++;
            // Remember the question at the top of the panel.
            let ticking = false;
            win.addEventListener('scroll', function() {
                if (ticking) return;
                ticking = true;
                win.requestAnimationFrame(function() {
                    ticking = false;
                    const pens = [...doc.querySelectorAll('.survey-edit-block')];
                    const top = pens.find(p => p.getBoundingClientRect().bottom > 40);
                    if (top) viewed = top.dataset.blockName;
                });
            }, {passive: true});
            // One save can load the panel more than once, so the question is kept for a moment.
            if (pending && Date.now() - pendingAt < 60000) {
                const name = pending;
                setTimeout(function() { if (pending === name) pending = null; }, 5000);
                // The panel itself goes back to its last scroll position when it loads: jump after that.
                setTimeout(function() { goTo(win, doc, name); }, 0);
            }
        });
    })();
    // "Answers next to question": the checkbox sets the hidden field before it to 1 or nothing.
    document.getElementById('admin-survey-questions')?.addEventListener('change', function(event) {
        const check = event.target.closest('.survey-answers-beside-check');
        const field = check?.previousElementSibling;
        if (field?.name === 'blocks[].is_answers_beside') field.value = check.checked ? '1' : '';
    });
    // Opened from the pen next to a question in the survey: show that question.
    (function() {
        const params = new URLSearchParams(window.location.search);
        const name = params.get('edit_block');
        if (!name) return;
        setTimeout(function() { window.z_survey_editor_tools.goToBlockName(name); }, 600);
        params.delete('edit_block');
        const query = params.toString();
        history.replaceState(history.state, '', window.location.pathname + (query ? '?' + query : '') + window.location.hash);
    })();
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
