{% extends "blocks/_admin_edit_block_li_header.tpl" %}

{# A header in a survey: the general header block, with an options column on the right. #}
{% block widget_content_nolang %}
    {# The header size, once for all languages. The script puts it next to the word "Header". #}
    {% with blk.header_level|to_integer|default:2 as level %}
    <span class="survey-behavior-mini-wrap survey-header-level-wrap" id="block-{{ name }}-header-level-wrap">
        <select class="survey-behavior-mini" id="block-{{ name }}-header_level" name="blocks[].header_level" aria-label="{_ Header size _}">
            <option value="1" {% if level == 1 %}selected="selected"{% endif %}>{_ Header 1 _}</option>
            <option value="2" {% if level != 1 and level != 3 and level != 4 %}selected="selected"{% endif %}>{_ Header 2 _}</option>
            <option value="3" {% if level == 3 %}selected="selected"{% endif %}>{_ Header 3 _}</option>
            <option value="4" {% if level == 4 %}selected="selected"{% endif %}>{_ Header 4 _}</option>
        </select>
    </span>
    {% endwith %}
{% javascript %}
(function () {
    const wrap = document.getElementById('block-{{ name }}-header-level-wrap');
    const block = wrap.closest('li.block') || wrap.closest('.widget');
    // The menu takes the place of the label of the language that shows: "Header 2 (en)" while
    // closed; open, the options are just "Header 1" to "Header 4".
    const select = wrap.querySelector('select');
    let lang = '';
    const options = select.querySelectorAll('option');
    options.forEach(function (option) { option.dataset.text = option.textContent; });
    const showLang = function () {
        options.forEach(function (option) {
            option.textContent = option.dataset.text + (option.selected && lang ? ' (' + lang + ')' : '');
        });
    };
    const hideLang = function () {
        options.forEach(function (option) { option.textContent = option.dataset.text; });
    };
    select.addEventListener('mousedown', hideLang);
    select.addEventListener('keydown', function (e) {
        if (e.key === ' ' || e.key === 'Enter' || e.key === 'ArrowDown' || e.key === 'ArrowUp') hideLang();
    });
    select.addEventListener('change', showLang);
    select.addEventListener('blur', showLang);
    const place = function () {
        const pane = block.querySelector(':scope .tab-content > .tab-pane.active');
        const label = (pane && pane.querySelector('.form-group.label-floating > label'))
            || block.querySelector('.widget-content:not(.nolang) .form-group.label-floating > label');
        if (!label) return;
        if (wrap.parentNode !== label) label.appendChild(wrap);
        const match = label.firstChild && label.firstChild.nodeType === 3
            ? label.firstChild.textContent.match(/\(([^)]*)\)/) : null;
        lang = match ? match[1] : '';
        if (document.activeElement !== select) showLang();
    };
    place();
    // Follow the language tab; the editor switches the pane a moment after the tab event.
    $(block).on('shown.bs.tab', '.language-tabs a', function () { setTimeout(place, 0); });
    const panes = new MutationObserver(place);
    block.querySelectorAll('.tab-pane').forEach(function (pane) {
        panes.observe(pane, {attributes: true, attributeFilter: ['class']});
    });
})();
{% endjavascript %}
    <section class="survey-question-options-section">
        <h4 class="survey-question-section-title">{_ Question options _}</h4>
        {% include "blocks/_admin_survey_block_size_color.tpl" name=name blk=blk field="width" value=blk.width %}
        <div class="form-group view-expanded question-options">
            <div class="checkbox">
                <label>
                    <input type="checkbox" id="block-{{ name }}-is_hide_result" name="blocks[].is_hide_result" value="1" {% if blk.is_hide_result %}checked="checked"{% endif %}>
                    {_ Hide from results _}
                </label>
            </div>
        </div>
    </section>
{% endblock %}
