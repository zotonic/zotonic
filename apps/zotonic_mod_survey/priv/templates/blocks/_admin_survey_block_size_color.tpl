{# Width and background color of a survey block, in its options column.
   field: the form field for the width ("style" for a text block, "width" for a question).
   value: its current value. is_text: also offer Block quote and Aside. #}
        <div class="view-expanded survey-block-show-as">
            <div class="form-group">
                {# The menu and the color circle on one line. #}
                <div class="survey-show-as-row">
                <select class="form-control" id="block-{{ name }}-{{ field }}" name="blocks[].{{ field }}" aria-label="{_ Show as _}">
                    <option value="{% if is_text %}inline{% endif %}">{_ Full width block _}</option>
                    <option value="w75" {% if value == "w75" %}selected{% endif %}>{_ 75% width block _}</option>
                    <option value="w66" {% if value == "w66" %}selected{% endif %}>{_ 66% width block _}</option>
                    <option value="w50" {% if value == "w50" %}selected{% endif %}>{_ 50% width block _}</option>
                    <option value="w33" {% if value == "w33" %}selected{% endif %}>{_ 33% width block _}</option>
                    <option value="w25" {% if value == "w25" %}selected{% endif %}>{_ 25% width block _}</option>
                    {% if is_text %}
                    <option disabled></option>
                    <option value="quote" {% if value == "quote" %}selected{% endif %}>{_ Block quote _}</option>
                    <option value="aside" {% if value == "aside" %}selected{% endif %}>{_ Aside _}</option>
                    {% endif %}
                </select>
                {# Background color: a small circle; clicking it opens a popover with a color code and
                   color squares. The editor shows the color. #}
                <div class="form-group survey-block-color" id="block-{{ name }}-color">
                    <button type="button" class="survey-block-color-dot" aria-haspopup="true" aria-expanded="false"
                            aria-controls="block-{{ name }}-color-pop"
                            title="{_ Background color _}" aria-label="{_ Background color _}"></button>
                    <div class="survey-block-color-pop" id="block-{{ name }}-color-pop" hidden>
                    <label class="control-label" for="block-{{ name }}-background">{_ Background color _}</label>
                    <input type="text" class="form-control" id="block-{{ name }}-background"
                           name="blocks[].background_color" value="{{ blk.background_color|escape }}"
                           placeholder="#fff3c4" maxlength="7" pattern="#([0-9a-fA-F]{3}){1,2}"
                           aria-describedby="block-{{ name }}-background-help">
                    <p class="sr-only" id="block-{{ name }}-background-help">{_ A color code, like #fff3c4. Leave empty for no color. _}</p>
                    <div class="survey-block-swatches">
                        {% for color, title in [
                                ["#fff3c4", _"Yellow"],
                                ["#e3f2fb", _"Blue"],
                                ["#e8f5e0", _"Green"],
                                ["#fde4e4", _"Red"],
                                ["#eeeeee", _"Gray"]
                            ] %}
                            <button type="button" class="survey-block-swatch" data-color="{{ color }}"
                                    style="background-color: {{ color }}" title="{{ title }}" aria-label="{{ title }}"></button>
                        {% endfor %}
                        <button type="button" class="survey-block-swatch is-none" data-color=""
                                title="{_ No color _}" aria-label="{_ No color _}"></button>
                    </div>
                    </div>
                </div>
                </div>
            </div>

            {% javascript %}
                (function() {
                    const box = document.getElementById('block-{{ name }}-color');
                    const input = document.getElementById('block-{{ name }}-background');
                    if (!box || !input) return;
                    const valid = value => /^#([0-9a-fA-F]{3}){1,2}$/.test(value);
                    const dot = box.querySelector('.survey-block-color-dot');
                    const pop = box.querySelector('.survey-block-color-pop');
                    const setOpen = open => {
                        pop.hidden = !open;
                        dot.setAttribute('aria-expanded', String(open));
                    };
                    dot.addEventListener('click', () => {
                        setOpen(pop.hidden);
                        if (!pop.hidden) input.focus();
                    });
                    box.addEventListener('keydown', event => {
                        if (event.key === 'Escape' && !pop.hidden) { setOpen(false); dot.focus(); }
                        if (event.key === 'Enter' && event.target === input) { event.preventDefault(); setOpen(false); dot.focus(); }
                    });
                    // A click next to the open popover only closes it.
                    document.addEventListener('pointerdown', event => {
                        if (pop.hidden || box.contains(event.target)) return;
                        event.preventDefault();
                        event.stopPropagation();
                        document.addEventListener('click', e => { e.preventDefault(); e.stopPropagation(); }, {capture: true, once: true});
                        setOpen(false);
                    }, true);
                    const show = () => {
                        const value = input.value.trim();
                        dot.style.backgroundColor = valid(value) ? value : '';
                        dot.classList.toggle('is-none', !valid(value));
                        box.querySelectorAll('.survey-block-swatch').forEach(swatch => {
                            swatch.setAttribute('aria-pressed', String(swatch.dataset.color.toLowerCase() === value.toLowerCase()));
                        });
                        // A text block shows the color in its editor; a question on its card.
                        const block = box.closest('li.block');
                        if (block && !block.querySelector('.z-tiptap, .tox-tinymce')) {
                            block.style.setProperty('--survey-block-bg', valid(value) ? value : '');
                            block.classList.toggle('survey-question-has-bg', valid(value));
                        }
                        block?.querySelectorAll('.z-tiptap, .tox-tinymce').forEach(editor => {
                            editor.style.setProperty('--survey-block-bg', valid(value) ? value : '');
                            editor.classList.toggle('survey-block-has-bg', valid(value));
                        });
                    };
                    box.addEventListener('click', event => {
                        const swatch = event.target.closest('.survey-block-swatch');
                        if (!swatch) return;
                        input.value = swatch.dataset.color;
                        input.dispatchEvent(new Event('input', {bubbles: true}));
                        input.dispatchEvent(new Event('change', {bubbles: true}));
                        setOpen(false);
                        dot.focus();
                    });
                    input.addEventListener('input', show);
                    show();
                    // The editor may start after this script.
                    setTimeout(show, 500);
                    setTimeout(show, 2000);
                })();
            {% endjavascript %}
        </div>
