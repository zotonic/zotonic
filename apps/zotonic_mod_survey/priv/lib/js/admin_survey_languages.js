/* Survey editor: make the input fields of a language when it is added to the survey.
 *
 * The page only has fields for the languages in use. Every group of fields also has an inert
 * <template class="edit-language-template"> with the empty fields of one unused language.
 */
(function () {
    'use strict';

    const TEMPLATES = 'template.edit-language-template';

    window.ZSurveyLanguages = function (questions) {
        const bar = document.querySelector('#translation-tabs .language-tabs') || document.querySelector('.language-tabs');
        if (!questions || !bar) return;

        const barItem = code => [...bar.children].find(li => li.getAttribute('lang') === code);

        // Change the fields of the template language into those of the new language.
        const translate = (root, from, to) => {
            const direction = barItem(to)?.getAttribute('dir');
            const walker = document.createTreeWalker(root, NodeFilter.SHOW_ELEMENT | NodeFilter.SHOW_TEXT);
            const suffix = (value, separator) => value.endsWith(separator + from)
                ? value.slice(0, -from.length) + to : value;
            const label = value => value.split('(' + from + ')').join('(' + to + ')');
            for (let node = walker.nextNode(); node; node = walker.nextNode()) {
                if (node.nodeType === Node.TEXT_NODE) {
                    if (node.data.includes('(' + from + ')')) node.data = label(node.data);
                    continue;
                }
                for (const attr of [...node.attributes]) {
                    switch (attr.name) {
                        case 'name': attr.value = suffix(attr.value, '$'); break;
                        case 'id':
                        case 'for': attr.value = suffix(attr.value, '-'); break;
                        case 'class': attr.value = attr.value.split(/\s+/).map(name => suffix(name, '-')).join(' '); break;
                        case 'placeholder':
                        case 'title':
                        case 'aria-label': attr.value = label(attr.value); break;
                        case 'lang':
                            if (attr.value !== from) break;
                            attr.value = to;
                            if (direction) node.setAttribute('dir', direction);
                            else node.removeAttribute('dir');
                            break;
                    }
                }
            }
        };

        // The tab of the new fields, in the order of the tabs at the top of the page.
        const addTab = (widget, pane, code) => {
            const tabs = widget?.querySelector(':scope > .language-tabs');
            const source = barItem(code);
            if (!tabs || !source || [...tabs.children].some(li => li.getAttribute('lang') === code)) return;
            const tab = source.cloneNode(true);
            tab.classList.remove('active');
            tab.style.display = '';
            tab.querySelector('a').setAttribute('href', '#' + pane.id);
            tab.querySelector('a').removeAttribute('aria-expanded');
            const index = Number(source.dataset.index);
            tabs.insertBefore(tab, [...tabs.children].find(li => !li.dataset.index || Number(li.dataset.index) > index) || null);
        };

        const addFields = (template, code) => {
            const from = template.dataset.language;
            const parent = template.parentElement;
            const isPresent = [...parent.children].some(el => el.classList.contains('edit-language-' + code)
                || el.classList.contains('widget-content-lang-' + code));
            if (isPresent) return;
            const fields = template.content.firstElementChild.cloneNode(true);
            const root = document.createDocumentFragment();
            root.append(fields);
            if (code !== from) translate(root, from, code);
            // The answer row that is copied by "Add answer" is disabled, as it is not part of the survey.
            const isDisabled = parent.querySelector('textarea, input')?.disabled || false;
            fields.querySelectorAll('textarea, input').forEach(input => { input.disabled = isDisabled; });
            template.before(root);
            if (fields.classList.contains('tab-pane')) {
                fields.classList.remove('active');
                addTab(parent.closest('.translations'), fields, code);
            } else {
                fields.style.display = barItem(code)?.classList.contains('active') ? '' : 'none';
            }
            // Quiz fields follow the "Quiz or test question" checkbox of the question.
            const isTest = fields.closest('.block-options')?.querySelector('input[name="blocks[].is_test"]')?.checked;
            fields.querySelectorAll('.test-controls').forEach(el => { el.style.display = isTest ? '' : 'none'; });
        };

        const add = (codes, root = questions) => {
            const templates = [...root.querySelectorAll(TEMPLATES)];
            codes.forEach(code => templates.forEach(template => addFields(template, code)));
        };

        const visibleLanguages = () => [...bar.children]
            .filter(li => li.getAttribute('lang') && li.style.display !== 'none')
            .map(li => li.getAttribute('lang'));

        // The checkboxes are changed by mod_translation, which then opens and fills the new fields.
        // Its jQuery event reaches the document before that.
        jQuery(document).on('change.surveyLanguages', 'input[name="language[]"]', function () {
            if (this.checked) add([this.value]);
        });

        // New and copied questions, in a survey with a language that has not been saved yet.
        new MutationObserver(records => {
            for (const record of records) {
                for (const node of record.addedNodes) {
                    if (node.nodeType === Node.ELEMENT_NODE && node.querySelector(TEMPLATES)) add(visibleLanguages(), node);
                }
            }
        }).observe(questions, {childList: true, subtree: true});

        add(visibleLanguages());
    };
})();
