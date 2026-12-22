{# Unnamed controls never participate in the resource form submission. #}
<aside class="survey-tools" hidden
       data-expand="{_ Expand page _}"
       data-disable-confirm-title="{_ Disable question? _}"
       data-disable-confirm="{_ Are you sure you want to disable this question? It won't be shown anymore, but the answers given so far stay in the results. _}"
       data-hide-result-confirm-title="{_ Hide from results? _}"
       data-hide-result-confirm="{_ Are you sure you want to hide this question from the results? Its answers are still stored, but they won't show in the results and exports. _}"
       data-editor-only-confirm-title="{_ Only editors can answer? _}"
       data-editor-only-confirm="{_ Are you sure only editors can answer this question? Everyone else sees the question and the editors' answer, but can't change it. _}"
       data-no-next-confirm-title="{_ Remove the Next button? _}"
       data-no-next-confirm="{_ Are you sure you want to remove the Next button from this page? People can only leave this page through a button question with a page jump. Without one, they get stuck and their answers aren't submitted. _}"
       data-no-back-confirm-title="{_ Remove the Back button? _}"
       data-no-back-confirm="{_ Are you sure you want to remove the Back button from this page? People can't go back from the next page to change their answers here. If a question has correct or wrong feedback, it shows right after this page. _}"
       data-dont-show-again="{_ Don't show this again _}"
       data-collapse="{_ Collapse page _}"
       data-page-jump="{_ Page jump _}"
       data-page="{_ Page _}"
       data-page-nr="{% trans "Page {n}" n="{n}" %}"
       data-page-options="{_ Page options _}"
       data-page-no-next="{_ No Next button _}"
       data-page-no-back="{_ No Back button _}"
       data-page-jump-if="{_ if _}"
       data-jump-builder-if="{_ If _}"
       data-jump-builder-then="{_ go to _}"
       data-jump-builder-question="{_ Choose a question _}"
       data-jump-builder-value="{_ Value _}"
       data-jump-builder-ok="{_ OK _}"
       data-jump-builder-query="{_ Query: _}"
       data-jump-builder-missing="{_ Choose a question and a destination first. _}"
       data-jump-builder-is="{_ is _}"
       data-jump-builder-is-not="{_ is not _}"
       data-jump-builder-less="{_ less than _}"
       data-jump-builder-at-most="{_ at most _}"
       data-jump-builder-more="{_ more than _}"
       data-jump-builder-at-least="{_ at least _}"
       data-questions-used="{_ Questions used: _}"
       data-conditions-from="{_ Conditions on: _}"
       data-incoming-condition-help="{_ Go to a condition that refers to this question. _}"
       data-jumps-from="{_ Jumps from: _}"
       data-rename-jumps-title="{_ Update question references? _}"
       data-rename-jumps-text="{_ Select which references to update to the new question name. Unchecked references will stay unchanged. _}"
       data-rename-duplicate-references="{_ This name is used by more than one question. References may belong to another occurrence. They will stay unchanged unless you select them below. _}"
       data-rename-jumps-targets="{_ Incoming jumps _}"
       data-rename-jumps-conditions="{_ Condition expressions _}"
       data-rename-jumps-update="{_ Update references _}"
       data-rename-jumps-keep="{_ Keep existing references _}"
       data-rename-jumps-done="{_ Question renamed and references updated. _}"
       data-rename-jumps-undone="{_ Question name and references restored. _}"
       data-incoming-jump-help="{_ Go to the source jump. Conditional jumps are included. _}"
       data-moved="{_ Item moved. _}"
       data-undone="{_ Move undone. _}"
       data-question-added="{_ Question added. _}"
       data-add-undone="{_ The new question is removed. _}"
       data-question-deleted="{_ Question deleted. _}"
       data-delete-referenced-title="{_ Delete referenced question? _}"
       data-delete-question="{_ Delete question _}"
       data-delete-cancel="{_ Cancel _}"
       data-delete-references="{_ Other parts of the survey refer to this question: _}"
       data-delete-conditions="{_ Choose another question to also update condition references. Review any expressions left unchanged after deletion. _}"
       data-choose-replacement="{_ Choose another question _}"
       data-delete-choose-valid-replacement="{_ Nothing was deleted. Please select an enabled replacement question before deleting. _}"
       data-delete-unchecked-conditions="{_ Some conditions could not be checked yet. They may refer to this question or page. Review them before continuing. _}"
       data-delete-unrewritable-conditions="{_ Nothing was deleted. The conditions below could not be updated safely. Choose a question name that can be used in expressions, edit these conditions, or retry with condition updates turned off. _}"
       data-delete-update-conditions="{_ Also update references in condition expressions _}"
       data-delete-redirect="{_ Redirect incoming jumps _}"
       data-delete-keep-targets="{_ Keep existing jump targets _}"
       data-delete-next="{_ Next enabled question _}"
       data-delete-previous="{_ Previous enabled question _}"
       data-delete-referenced-page-title="{_ Delete referenced question page? _}"
       data-delete-next-page="{_ First enabled question on the next available page _}"
       data-delete-previous-page="{_ First enabled question on the previous available page _}"
       data-delete-page="{_ Delete question page _}"
       data-delete-page-references="{_ Other parts of the survey refer to questions on this page: _}"
       data-delete-page-review="{_ Choose another question to also update condition references. References you do not update remain unchanged and need review after deletion. _}"
       data-jump-deleted="{_ Page jump deleted. _}"
       data-answer-deleted="{_ Answer option deleted. _}"
       data-page-deleted="{_ Page and its questions deleted. _}"
       data-restored="{_ Deleted item restored. _}"
       data-flow="{_ Survey flow _}"
       data-flow-viz-url="{% lib_url "js/viz.js" %}"
       data-flow-loading="{_ Drawing the graph… _}"
       data-flow-error="{_ The graph could not be drawn. You can still use the detailed overview. _}"
       data-flow-questions="{_ Questions and blocks _}"
       data-flow-edit="{_ Edit page _}"
       data-flow-button="{_ Button _}"
       data-flow-always="{_ Always _}"
       data-flow-next="{_ Continue _}"
       data-flow-otherwise="{_ Otherwise continue _}"
       data-flow-no-next="{_ Next button hidden; continuing requires a button or an answer that submits the page. _}"
       data-flow-no-back="{_ Back navigation to this page is disabled. _}"
       data-unnamed="{_ Unnamed question _}"
       data-disabled="{_ Disabled _}"
       data-choose-short="{_ Choose… _}"
       data-choose="{_ Choose destination _}"
       data-you-are-here="{_ You are here _}"
       data-clear="{_ No destination _}"
       data-clear-description="{_ Clear the destination; do not jump. _}"
       data-stop="{_ Stop survey _}"
       data-stop-description="{_ End the survey without submitting answers. _}"
       data-submit="{_ Submit survey _}"
       data-submit-description="{_ Submit the answers and finish the survey. _}"
       data-empty="{_ No matching questions _}"
       data-no-references="{_ No references to this question. _}"
       data-no-questions="{_ No questions _}"
       data-no-pages="{_ No question pages _}"
       data-duplicate-first="{_ Duplicate question name · First occurrence. References may be ambiguous; jumps go to this question. _}"
       data-duplicate-later="{_ Duplicate question name · Later occurrence. References may be ambiguous; jumps go to the first question with this name. _}"
       data-go-to-other="{_ Go to other _}"
       data-jump-stop="{_ You can't jump here. This will stop the survey. _}"
       data-jump-submit="{_ You can't jump here. This will submit the survey. _}"
       data-identifier-hint="{_ Only use letters, numbers and underscores (e.g. open_question_1) _}"
       data-duplicate-destination-first="{_ Duplicate name · First occurrence. The jump goes to this question. _}"
       data-duplicate-destination-later="{_ Duplicate name · Later occurrence. The jump goes to the first question with this name, not this one. _}"
       data-missing="{_ Destination does not exist. _}"
       data-missing-destination="{_ Choose a destination. _}"
       data-ambiguous="{_ More than one question matches this destination. _}"
       data-reserved-title="{_ Reserved question name _}"
       data-reserved="{_ The names “stop” and “submit” are reserved for survey actions. Please choose another question name. _}"
       data-quiz-no-correct="{_ No answer is checked as correct, so nobody can answer this question right. _}"
       data-quiz-no-words="{_ There are no correct words yet, so this question gives no points. _}"
       data-quiz-no-pairs="{_ There are no complete pairs yet, so this question gives no points. _}"
       data-syntax="{_ Invalid condition _}"
       data-unknown-filter="{_ Unknown filter _}"
       data-filter-arguments="{_ Filter does not accept these arguments _}"
       data-unknown-variable="{_ Not a question name; check that the site supplies this variable _}"
       data-unconditional="{_ Always jump to this destination. _}"
       data-shadowed="{_ An earlier unconditional jump skips this rule. _}"
       data-pending="{_ Checking conditions… _}"
       data-unavailable="{_ Condition validation is unavailable. Try checking again. _}"
       data-too-long="{_ Condition is too long to validate (maximum 4096 bytes). _}"
       data-valid="{_ Condition syntax is valid. _}"
       data-problems="{_ Problems _}">
    {# The buttons on the top line, the title below them. #}
    <div class="survey-outline-controls">
        <button type="button" class="btn btn-xs survey-add-questions" title="{_ Add questions _}" aria-label="{_ Add questions _}"
                aria-controls="survey-drawer-panel"><span aria-hidden="true">+</span></button>
        <button type="button" class="btn btn-default btn-xs survey-show-flow" title="{_ Flow overview _}"><span class="fa fa-sitemap" aria-hidden="true"></span> {_ Flow _}</button>
        <button type="button" class="btn btn-default btn-xs survey-expand-all" title="{_ Expand all _}"><span class="fa fa-angle-double-down" aria-hidden="true"></span> {_ Expand _}</button>
        <button type="button" class="btn btn-default btn-xs survey-collapse-all" title="{_ Collapse all _}"><span class="fa fa-angle-double-up" aria-hidden="true"></span> {_ Collapse _}</button>
        <button type="button" class="btn btn-default btn-xs survey-search-toggle" title="{_ Search _}" aria-label="{_ Search _}"
                aria-expanded="false" aria-controls="survey-outline-search-box"><span class="fa fa-search" aria-hidden="true"></span></button>
        {# On the right: the number of problems (opens the list), and folding the outline away. #}
        <button type="button" class="survey-outline-problems" title="{_ Problems _}" aria-label="{_ Problems _}" hidden><span class="fa fa-exclamation-triangle" aria-hidden="true"></span><span class="survey-outline-problem-count"></span></button>
        <button type="button" class="btn btn-default btn-xs survey-outline-options" title="{_ Show or hide the question options _}" aria-pressed="true"><span class="fa fa-sliders" aria-hidden="true"></span> {_ Options _}</button>
        <button type="button" class="survey-outline-collapse" title="{_ Collapse outline _}" aria-label="{_ Collapse outline _}"
                aria-controls="survey-outline-rail"><span class="fa fa-angle-double-right" aria-hidden="true"></span></button>
    </div>
    <header class="survey-column-header">
        <h3>{_ Survey outline _}</h3>
        <span class="survey-outline-count"></span>
    </header>
    {# Opens from the search button; Escape or the clear button closes it and clears the search. #}
    <div class="survey-outline-search" id="survey-outline-search-box" hidden>
        <span class="fa fa-search survey-outline-search-icon" aria-hidden="true"></span>
        <label class="sr-only" for="survey-outline-search">{_ Search questions _}</label>
        <input id="survey-outline-search" type="search" class="form-control"
               placeholder="{_ Search name, text, or page number _}" autocomplete="off">
        <button type="button" class="survey-outline-search-close" title="{_ Close search _}" aria-label="{_ Close search _}">
            <span aria-hidden="true">&times;</span>
        </button>
    </div>
    <p class="survey-outline-reorder-help help-block">{_ Drag pages or questions to reorder. Clear the search to enable dragging. _}</p>
    <nav class="survey-outline" aria-label="{_ Survey outline _}" tabindex="0"></nav>
    <details class="survey-problems">
        <summary><span class="fa fa-exclamation-triangle survey-problems-icon" aria-hidden="true"></span> {_ Problems _} <span class="survey-problem-count" aria-live="polite"></span></summary>
        <div class="survey-problems-body" tabindex="0" role="region" aria-label="{_ Problems _}">
            <p class="help-block">{_ These checks are advisory. Site-supplied variables and existing survey data are preserved. _}</p>
            <button type="button" class="btn btn-default survey-check">{_ Check conditions _}</button>
            <p class="survey-validation-status" role="status"></p>
            <ul class="survey-problem-list"></ul>
        </div>
    </details>
    <template class="survey-flow-template">
        <div class="survey-flow-view-controls" role="group" aria-label="{_ Flow view _}">
            <button type="button" class="btn btn-default survey-flow-list-view" aria-pressed="true">{_ Details _}</button>
            <button type="button" class="btn btn-default survey-flow-graph-view" aria-pressed="false">{_ Graph _}</button>
        </div>
        <p class="help-block">{_ Pages are shown in order. Arrows show button jumps, page conditions and the default continuation. Conditions are checked in order; the first matching page jump wins. _}</p>
        <p class="help-block">{_ This overview uses your current edits. Conditions are displayed, not evaluated. Select a destination to follow it here, or edit a page to return to the questions. _}</p>
        <div class="survey-flow-graph" hidden>
            <p class="help-block">{_ Select a page to see its details. Hover over an arrow for the full condition. _}</p>
            <p class="help-block">{_ Blue: page jumps. Purple: button jumps. Dashed: default continuation. Orange: warnings or skipped rules. _}</p>
            <p class="survey-flow-graph-status" role="status"></p>
            <div class="survey-flow-graph-canvas" tabindex="0" role="region" aria-label="{_ Survey flow graph _}"></div>
        </div>
        <div class="survey-flow-pages"></div>
        <footer class="modal-footer survey-flow-footer">
            <div class="survey-flow-graph-controls" hidden>
                <button type="button" class="btn btn-default survey-flow-zoom-in" aria-label="{_ Zoom in _}">+</button>
                <button type="button" class="btn btn-default survey-flow-zoom-out" aria-label="{_ Zoom out _}">−</button>
                <button type="button" class="btn btn-default survey-flow-fit">{_ Fit width _}</button>
            </div>
            <button type="button" class="btn btn-default" data-dismiss="modal">{_ Close _}</button>
        </footer>
    </template>
    <template class="survey-destination-template">
        <p class="help-block survey-destination-help">{_ Choose a question to jump to, or stop or submit the survey. The first matching question is used, searching from the start of the survey. Duplicate destinations are marked with a warning. _}</p>
        {# A rounded search bar: magnifier, then the field. #}
        <div class="survey-search-bar">
            <label for="survey-destination-search" class="sr-only">{_ Search questions _}</label>
            <span class="survey-search-bar-icon" aria-hidden="true"></span>
            <input id="survey-destination-search" type="search" autocomplete="off"
                   placeholder="{_ Search by name, text, or page number _}">
        </div>
        <div class="survey-destination-options"></div>
        <footer class="modal-footer survey-destination-footer">
            <button type="button" class="btn btn-default survey-destination-cancel" data-dismiss="modal">{_ Cancel _}</button>
        </footer>
    </template>
</aside>
