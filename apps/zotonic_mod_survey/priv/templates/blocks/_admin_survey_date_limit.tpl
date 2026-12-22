{# Min or Max of a short answer that must be a date: a button with a popup to choose the limit.
   input: id of the named text input, which keeps the value. validation: id of the validation menu.
   side: "min" or "max". label: the word before the field. See js/admin_survey_date_limit.js. #}
<div class="survey-date-limit" id="{{ input }}-limit" data-input="{{ input }}" data-validation="{{ validation }}"
     data-side="{{ side }}" data-none="{_ No limit _}" data-today="{_ Today _}">
    <button type="button" class="survey-date-limit-field" aria-haspopup="dialog" aria-expanded="false"
            aria-controls="{{ input }}-limit-pop" aria-describedby="{{ input }}-limit-value" aria-label="{{ label }}">
        <span id="{{ input }}-limit-value"></span>
    </button>
    <div class="survey-date-limit-pop" id="{{ input }}-limit-pop" role="dialog" aria-label="{{ label }}" hidden>
        <div role="radiogroup" aria-label="{{ label }}">
            <button type="button" role="radio" data-kind="none">{_ No limit _}</button>
            <button type="button" role="radio" data-kind="today">{_ Today _}</button>
            <button type="button" role="radio" data-kind="relative">{_ Counted from today _}</button>
            <button type="button" role="radio" data-kind="fixed">{_ Fixed date _}</button>
        </div>
        <div class="survey-date-limit-relative" data-for="relative" hidden>
            <button type="button" class="btn btn-default btn-sm" data-step="-1" title="{_ Less _}" aria-label="{_ Less _}"><span class="fa fa-minus" aria-hidden="true"></span></button>
            <output class="survey-date-limit-count" aria-live="polite"></output>
            <button type="button" class="btn btn-default btn-sm" data-step="1" title="{_ More _}" aria-label="{_ More _}"><span class="fa fa-plus" aria-hidden="true"></span></button>
            <select class="form-control nosubmit survey-date-limit-unit" aria-label="{_ Unit _}">
                <option value="day">{_ days _}</option>
                <option value="week">{_ weeks _}</option>
                <option value="month">{_ months _}</option>
                <option value="year">{_ years _}</option>
            </select>
            <select class="form-control nosubmit survey-date-limit-sign" aria-label="{_ Before or after today _}">
                <option value="-">{_ before today _}</option>
                <option value="+">{_ after today _}</option>
            </select>
        </div>
        <div class="survey-date-limit-calendar" data-for="fixed" hidden>
            <div class="survey-date-limit-nav">
                <button type="button" data-months="-12" title="{_ Previous year _}" aria-label="{_ Previous year _}"><span class="fa fa-angle-double-left" aria-hidden="true"></span></button>
                <button type="button" data-months="-1" title="{_ Previous month _}" aria-label="{_ Previous month _}"><span class="fa fa-angle-left" aria-hidden="true"></span></button>
                <span class="survey-date-limit-month" aria-live="polite"></span>
                <button type="button" data-months="1" title="{_ Next month _}" aria-label="{_ Next month _}"><span class="fa fa-angle-right" aria-hidden="true"></span></button>
                <button type="button" data-months="12" title="{_ Next year _}" aria-label="{_ Next year _}"><span class="fa fa-angle-double-right" aria-hidden="true"></span></button>
            </div>
            <div class="survey-date-limit-days"></div>
        </div>
    </div>
</div>
{% javascript %}window.zSurveyDateLimit?.('{{ input }}-limit');{% endjavascript %}
