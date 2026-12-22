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
    <div class="form-group">
        <input class="form-control" type="text" id="block-{{name}}-prompt{{ lang_code_for_id }}" name="blocks[].prompt{{ lang_code_with_dollar }}" value="{{ blk.prompt|translation:lang_code  }}"
               placeholder="{_ Question with a scale _} ({{ lang_code }})" />
    </div>

    <div class="form-group view-expanded">
       <textarea class="form-control"
                 id="block-{{name}}-explanation{{ lang_code_for_id }}"
                 name="blocks[].explanation{{ lang_code_with_dollar }}"
                 rows="2"
                 placeholder="{_ Explanation _} ({{ lang_code }})"
        >{{ blk.explanation|translation:lang_code  }}</textarea>
    </div>

    <div class="form-group view-expanded">
        {# The two labels share all the space next to the range button. #}
        <div class="row survey-likert-row">
            <div class="col-md-4">
                <input type="text" id="block-{{name}}-disagree{{ lang_code_for_id }}" name="blocks[].disagree{{ lang_code_with_dollar }}"
                      class="form-control" value="{{ blk.disagree|translation:lang_code  }}"
                      placeholder="{_ Strongly Disagree _}">
            </div>
            <div class="col-md-4">
                {# All points, with the first and the highest number. Click it to change the number of points. #}
                <div class="survey-likert-scale">
                    <button type="button" class="survey-likert-range" aria-haspopup="true" aria-expanded="false"
                            title="{_ Change the number of points _}">
                        <span class="survey-likert-point">1</span>
                        <span class="survey-likert-dots" aria-hidden="true">{% for a in 3|range:(blk.scale|to_integer|default:5) %}<i></i>{% endfor %}</span>
                        <span class="survey-likert-point survey-likert-max">{{ blk.scale|to_integer|default:5 }}</span>
                        {# A pen, so it is clear the range can be changed. #}
                        <svg class="survey-likert-pen" viewBox="0 0 24 24" width="16" height="16" aria-hidden="true" focusable="false">
                            <path d="M4 20h4L18.5 9.5a2.1 2.1 0 0 0-4-4L4 16v4z M13.5 6.5l4 4" fill="none" stroke="currentColor"
                                  stroke-width="2" stroke-linecap="round" stroke-linejoin="round"/>
                        </svg>
                    </button>
                    <div class="survey-likert-menu" hidden>
                        <label class="control-label">{_ Number of points _}</label>
                        <input type="number" class="form-control nosubmit survey-likert-input" min="2" max="10" step="1"
                               value="{{ blk.scale|to_integer|default:5 }}">
                        <p class="help-block">{_ From 2 to 10. _}</p>
                    </div>
                </div>
            </div>
            <div class="col-md-4">
                <input type="text" id="block-{{name}}-agree{{ lang_code_for_id }}" name="blocks[].agree{{ lang_code_with_dollar }}"
                      class="form-control" value="{{ blk.agree|translation:lang_code  }}"
                      placeholder="{_ Strongly Agree _}">
            </div>
        </div>
    </div>

    {% else %}
        <p>{{ blk.prompt|translation:lang_code  }}</p>
    {% endif %}
{% endblock %}

{% block widget_content_nolang %}
    {# The number of points, the same for all languages. If there are results then a change must be confirmed. #}
    <input type="hidden" id="block-{{ name }}-scale" name="blocks[].scale" value="{{ blk.scale|to_integer|default:5 }}"
           {% if blk.name and id.blocks|filter_by:"name":"eq":blk.name and m.survey.results_count[id] %}
           data-confirm-title="{_ Change the number of points? _}"
           data-confirm-text="{% trans "This survey already has results. Changing the number of points from {from} to {to} changes the meaning of those results: the answers given so far stay the same, but are then read on a different scale." from="{from}" to="{to}" %}"
           data-confirm-lower="{% trans "Answers higher than {to} are no longer shown in the charts." to="{to}" %}"
           data-confirm-ok="{_ Change _}"
           {% endif %}>
    {% javascript %}
        (function() {
            const value = document.getElementById('block-{{ name }}-scale');
            const block = value?.closest('li.block') || value?.closest('.widget');
            if (!block) return;
            const texts = value.dataset;
            const isConfirm = !!texts.confirmText;
            const inputOf = menu => menu.querySelector('.survey-likert-input');
            const read = input => {
                const n = parseInt(input.value, 10);
                return Number.isFinite(n) ? Math.min(10, Math.max(2, n)) : null;
            };
            const show = n => {
                block.querySelectorAll('.survey-likert-max').forEach(el => { el.textContent = n; });
                block.querySelectorAll('.survey-likert-dots').forEach(el => {
                    el.replaceChildren(...Array.from({length: n - 2}, () => document.createElement('i')));
                });
            };
            const set = (n, input) => {
                if (String(n) !== value.value) {
                    value.value = String(n);
                    value.dispatchEvent(new Event('change', {bubbles: true}));
                }
                show(n);
                block.querySelectorAll('.survey-likert-input').forEach(el => { if (el !== input) el.value = n; });
            };
            const confirmSet = (from, to) => {
                const fill = text => text.replaceAll('{from}', from).replaceAll('{to}', to);
                const escape = text => jQuery('<span>').text(text).html();
                window.z_dialog_confirm({
                    title: escape(texts.confirmTitle),
                    text: `<p>${escape(fill(texts.confirmText))}</p>`
                        + (to < from ? `<p>${escape(fill(texts.confirmLower))}</p>` : ''),
                    ok: escape(texts.confirmOk),
                    on_confirm: () => { if (value.isConnected) set(to); }
                });
            };
            // Close the menu. With results, the new number is only used after it is confirmed.
            const finish = (menu, isCancel) => {
                if (menu.hidden) return;
                const from = Number(value.value);
                const to = isCancel ? null : read(inputOf(menu));
                menu.hidden = true;
                menu.parentElement.querySelector('.survey-likert-range')?.setAttribute('aria-expanded', 'false');
                inputOf(menu).value = from;
                show(from);
                if (isConfirm && to !== null && to !== from) confirmSet(from, to);
            };
            const finishAll = () => block.querySelectorAll('.survey-likert-menu').forEach(menu => finish(menu));
            block.addEventListener('click', event => {
                const range = event.target.closest('.survey-likert-range');
                if (!range || !block.contains(range)) return;
                const menu = range.parentElement.querySelector('.survey-likert-menu');
                const open = menu.hidden;
                finishAll();
                if (open) {
                    menu.hidden = false;
                    range.setAttribute('aria-expanded', 'true');
                    const input = inputOf(menu);
                    input.value = value.value;
                    input.focus();
                    input.select();
                }
            });
            block.addEventListener('input', event => {
                if (!event.target.matches('.survey-likert-input')) return;
                const n = read(event.target);
                if (n === null) return;
                if (isConfirm) show(n);
                else set(n, event.target);
            });
            block.addEventListener('keydown', event => {
                if (!event.target.matches('.survey-likert-input')) return;
                if (event.key === 'Enter' || event.key === 'Escape') {
                    event.preventDefault();
                    const menu = event.target.closest('.survey-likert-menu');
                    // Hide first, so that moving the focus does not finish it a second time.
                    finish(menu, event.key === 'Escape');
                    if (!document.querySelector('.modal.in')) {
                        menu.parentElement.querySelector('.survey-likert-range')?.focus();
                    }
                }
            });
            // Leaving the menu with the Tab key.
            block.addEventListener('focusout', event => {
                const menu = event.target.closest('.survey-likert-menu');
                if (menu && event.relatedTarget && !menu.parentElement.contains(event.relatedTarget)) finish(menu);
            });
            // A click next to the open menu only closes it.
            document.addEventListener('pointerdown', event => {
                const open = Array.from(block.querySelectorAll('.survey-likert-menu:not([hidden])'));
                if (!open.length || open.some(menu => menu.parentElement.contains(event.target))) return;
                event.preventDefault();
                event.stopPropagation();
                document.addEventListener('click', e => { e.preventDefault(); e.stopPropagation(); }, {capture: true, once: true});
                finishAll();
            }, true);
        })();
    {% endjavascript %}
    <section class="survey-question-options-section">
        <h4 class="survey-question-section-title">{_ Question options _}</h4>

    <div class="form-group view-expanded question-options">
        {% include "blocks/_admin_survey_question_options.tpl" is_answers_beside_option %}
    </div>
    </section>
{% endblock %}
