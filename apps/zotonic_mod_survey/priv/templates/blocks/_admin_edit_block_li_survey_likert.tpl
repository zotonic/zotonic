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
                {# The range: 1 … highest point. Click it to change the number of points. #}
                <div class="survey-likert-scale">
                    <button type="button" class="survey-likert-range" aria-haspopup="true" aria-expanded="false"
                            title="{_ Change the number of points _}">
                        <span class="survey-likert-point">1</span>
                        <span class="survey-likert-dots" aria-hidden="true"><i></i><i></i><i></i></span>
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
    {# The number of points, the same for all languages. #}
    <input type="hidden" id="block-{{ name }}-scale" name="blocks[].scale" value="{{ blk.scale|to_integer|default:5 }}">
    {% javascript %}
        (function() {
            const value = document.getElementById('block-{{ name }}-scale');
            const block = value?.closest('li.block') || value?.closest('.widget');
            if (!block) return;
            const close = menu => {
                menu.hidden = true;
                menu.parentElement.querySelector('.survey-likert-range')?.setAttribute('aria-expanded', 'false');
            };
            const apply = input => {
                let n = parseInt(input.value, 10);
                if (!Number.isFinite(n)) return;
                n = Math.min(10, Math.max(2, n));
                if (String(n) !== value.value) {
                    value.value = String(n);
                    value.dispatchEvent(new Event('change', {bubbles: true}));
                }
                block.querySelectorAll('.survey-likert-max').forEach(el => { el.textContent = n; });
                block.querySelectorAll('.survey-likert-input').forEach(el => { if (el !== input) el.value = n; });
            };
            block.addEventListener('click', event => {
                const range = event.target.closest('.survey-likert-range');
                if (!range || !block.contains(range)) return;
                const menu = range.parentElement.querySelector('.survey-likert-menu');
                const open = menu.hidden;
                block.querySelectorAll('.survey-likert-menu').forEach(close);
                if (open) {
                    menu.hidden = false;
                    range.setAttribute('aria-expanded', 'true');
                    const input = menu.querySelector('.survey-likert-input');
                    input.value = value.value;
                    input.focus();
                    input.select();
                }
            });
            block.addEventListener('input', event => {
                if (event.target.matches('.survey-likert-input')) apply(event.target);
            });
            block.addEventListener('keydown', event => {
                if (!event.target.matches('.survey-likert-input')) return;
                if (event.key === 'Enter' || event.key === 'Escape') {
                    event.preventDefault();
                    apply(event.target);
                    const menu = event.target.closest('.survey-likert-menu');
                    close(menu);
                    menu.parentElement.querySelector('.survey-likert-range')?.focus();
                }
            });
            // A click next to the open menu only closes it.
            document.addEventListener('pointerdown', event => {
                const open = Array.from(block.querySelectorAll('.survey-likert-menu:not([hidden])'));
                if (!open.length || open.some(menu => menu.parentElement.contains(event.target))) return;
                event.preventDefault();
                event.stopPropagation();
                document.addEventListener('click', e => { e.preventDefault(); e.stopPropagation(); }, {capture: true, once: true});
                open.forEach(menu => {
                    const input = menu.querySelector('.survey-likert-input');
                    input.value = value.value;
                    close(menu);
                });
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
