{% extends "admin_edit_widget_i18n.tpl" %}

{% block widget_title %}
{_ Content block _}
<div class="widget-header-tools"></div>
{% endblock %}

{% block widget_show_minimized %}false{% endblock %}
{% block widget_id %}edit-block-{{ name }}{% endblock %}
{% block widget_header %}{% endblock %}

{% block widget_content %}
    {% if id.is_editable %}
    {# Floating labels: the field name is in the empty field, and moves above it once there is text. #}
    <div class="form-group label-floating survey-button-text">
        {# The button itself, in its style: click it and type the button text. #}
        <input type="text" id="block-{{name}}-prompt{{ lang_code_for_id }}"
               name="blocks[].prompt{{ lang_code_with_dollar }}"
               class="btn {{ blk.style|default:"btn-default" }} survey-button-text-input" value="{{ blk.prompt|translation:lang_code }}"
               placeholder="{_ Button text _} ({{ lang_code }})">
        <label for="block-{{name}}-prompt{{ lang_code_for_id }}">{_ Button text _} ({{ lang_code }})</label>
        {# A dot in the button color; click it for the 7 colors. #}
        <span class="survey-color-dot-wrap">
            <button type="button" class="btn {{ blk.style|default:"btn-default" }} survey-color-dot" aria-haspopup="true" aria-expanded="false" title="{_ Button color _}" aria-label="{_ Button color _}"></button>
            <span class="survey-color-pop" role="radiogroup" aria-label="{_ Button color _}" hidden>
                <button type="button" role="radio" class="btn btn-default survey-swatch" data-value="btn-default" title="{_ Default _}" aria-label="{_ Default _}"></button>
                <button type="button" role="radio" class="btn btn-primary survey-swatch" data-value="btn-primary" title="{_ Primary _}" aria-label="{_ Primary _}"></button>
                <button type="button" role="radio" class="btn btn-info survey-swatch" data-value="btn-info" title="{_ Informational _}" aria-label="{_ Informational _}"></button>
                <button type="button" role="radio" class="btn btn-success survey-swatch" data-value="btn-success" title="{_ Success _}" aria-label="{_ Success _}"></button>
                <button type="button" role="radio" class="btn btn-warning survey-swatch" data-value="btn-warning" title="{_ Warning _}" aria-label="{_ Warning _}"></button>
                <button type="button" role="radio" class="btn btn-danger survey-swatch" data-value="btn-danger" title="{_ Danger _}" aria-label="{_ Danger _}"></button>
                <button type="button" role="radio" class="btn btn-inverse survey-swatch" data-value="btn-inverse" title="{_ Inverse _}" aria-label="{_ Inverse _}"></button>
            </span>
        </span>
    </div>

    <div class="form-group label-floating survey-button-explanation">
        <textarea class="form-control" id="block-{{name}}-explanation{{ lang_code_for_id }}"
                  name="blocks[].explanation{{ lang_code_with_dollar }}" rows="2"
                  placeholder="{_ Explanation _} ({{ lang_code }})" >{{ blk.explanation|translation:lang_code }}</textarea>
        <label for="block-{{name}}-explanation{{ lang_code_for_id }}">{_ Explanation _} ({{ lang_code }})</label>
    </div>

    {% else %}
        <p>{{ blk.prompt|translation:lang_code }}</p>
    {% endif %}
{% endblock %}

{% block widget_content_nolang %}
    {# Next to the button text: where the button goes. Clicking the field opens the destination picker. #}
    <div class="form-group survey-button-goto">
        {# Stop survey and Submit survey (chosen in the destination dialog, or the legacy destination
           "stop" or "submit") show as a sentence in place of the field; click it to choose again.
           The behavior is saved along with it, so the survey does a real stop or submit. #}
        {% with blk.target|trim|lower as legacy %}
        <input type="hidden" id="block-{{name}}-behavior" name="blocks[].behavior"
               value="{% if legacy == "submit" or legacy == "stop" %}{{ legacy }}{% else %}jump{% endif %}">
        {% endwith %}
        <div class="survey-goto-field label-floating">
            <input class="form-control" type="text" id="block-{{name}}-target" name="blocks[].target" value="{{ blk.target }}" placeholder="{_ Go to _}" />
            <label for="block-{{name}}-target">{_ Go to _}</label>
            <button type="button" class="survey-behavior-note" data-behavior="submit" hidden>{_ Submit the results up to here. _}</button>
            <button type="button" class="survey-behavior-note" data-behavior="stop" hidden>{_ Stop without submitting. _}</button>
        </div>
    </div>
    <p class="help-block survey-button-help">{_ The first matching question is used, searching from the start of the survey. _}</p>

    {# The button style that is saved; the color dot next to the button sets it. #}
    <select class="survey-button-style-select" hidden aria-hidden="true" tabindex="-1" id="block-{{name}}-style" name="blocks[].style">
                <option value="btn-default">{_ Default _}</option>
                <option value="btn-primary" {% if blk.style == "btn-primary" %}selected="selected"{% endif %}>{_ Primary _}</option>
                <option value="btn-info" {% if blk.style == "btn-info" %}selected="selected"{% endif %}>{_ Informational _}</option>
                <option value="btn-success" {% if blk.style == "btn-success" %}selected="selected"{% endif %}>{_ Success _}</option>
                <option value="btn-warning" {% if blk.style == "btn-warning" %}selected="selected"{% endif %}>{_ Warning _}</option>
                <option value="btn-danger" {% if blk.style == "btn-danger" %}selected="selected"{% endif %}>{_ Danger _}</option>
                <option value="btn-inverse" {% if blk.style == "btn-inverse" %}selected="selected"{% endif %}>{_ Inverse _}</option>
            </select>

    <section class="survey-question-options-section">
        <h4 class="survey-question-section-title">{_ Question options _}</h4>



{% javascript %}
(function () {
    const select = document.getElementById('block-{{name}}-style');
    const block = select.closest('li.block') || select.closest('.widget');
    const swatches = block.querySelectorAll('.survey-swatch');
    const sync = function () {
        // The button text fields (one per language) are the button: they take the chosen style.
        block.querySelectorAll('.survey-button-text-input').forEach(function (input) {
            input.className = 'btn ' + select.value + ' survey-button-text-input';
        });
        block.querySelectorAll('.survey-color-dot').forEach(function (dot) {
            dot.className = 'btn ' + select.value + ' survey-color-dot';
        });
        swatches.forEach(function (swatch) {
            swatch.setAttribute('aria-checked', swatch.dataset.value === select.value ? 'true' : 'false');
        });
    };
    swatches.forEach(function (swatch) {
        swatch.addEventListener('click', function () {
            select.value = swatch.dataset.value;
            select.dispatchEvent(new Event('change', {bubbles: true}));
        });
    });
    select.addEventListener('change', sync);
    sync();

    // The color dot next to the button opens a small picker; a color or a click next to it closes it.
    const closePops = function () {
        block.querySelectorAll('.survey-color-pop').forEach(function (pop) { pop.hidden = true; });
        block.querySelectorAll('.survey-color-dot').forEach(function (dot) { dot.setAttribute('aria-expanded', 'false'); });
    };
    block.querySelectorAll('.survey-color-dot').forEach(function (dot) {
        dot.addEventListener('click', function () {
            const pop = dot.parentNode.querySelector('.survey-color-pop');
            const open = pop.hidden;
            closePops();
            pop.hidden = !open;
            dot.setAttribute('aria-expanded', open ? 'true' : 'false');
        });
    });
    block.querySelectorAll('.survey-color-pop .survey-swatch').forEach(function (swatch) {
        swatch.addEventListener('click', closePops);
    });
    document.addEventListener('click', function (e) {
        if (!e.target.closest('.survey-color-dot-wrap') || !block.contains(e.target)) {
            if (block.querySelector('.survey-color-pop:not([hidden])')) {
                e.preventDefault();
                e.stopPropagation();
                closePops();
            }
        }
    }, true);
    block.addEventListener('keydown', function (e) {
        if (e.key === 'Escape') closePops();
    });

    // Stop and Submit show as a sentence in place of the destination field; the sentence opens the
    // destination dialog again. The hidden behavior follows the destination.
    const behavior = document.getElementById('block-{{name}}-behavior');
    const target = document.getElementById('block-{{name}}-target');
    const showGoto = function () {
        const current = target.value.trim().toLowerCase();
        const value = (current === 'submit' || current === 'stop') ? current : 'jump';
        behavior.value = value;
        target.hidden = value !== 'jump';
        block.querySelectorAll('.survey-button-help').forEach(function (el) {
            el.hidden = value !== 'jump';
        });
        block.querySelectorAll('.survey-behavior-note').forEach(function (el) {
            el.hidden = el.dataset.behavior !== value;
        });
    };
    block.querySelectorAll('.survey-behavior-note').forEach(function (note) {
        note.addEventListener('click', function () { target.click(); });
    });
    target.addEventListener('change', showGoto);
    target.addEventListener('input', showGoto);
    showGoto();
})();
{% endjavascript %}

        {% include "blocks/_admin_survey_block_size_color.tpl" name=name blk=blk field="width" value=blk.width %}
        <div class="form-group question-options">
    {% include "blocks/_admin_survey_question_disabled.tpl" %}
    <div class="checkbox">
        <label>
            <input type="checkbox" id="block-{{name}}-is_hide_result" name="blocks[].is_hide_result" value="1" {% if blk.is_hide_result %}checked="checked"{% endif %} />
            {_ Hide from results _}
        </label>
    </div>
</div>

    </section>
{% endblock %}

