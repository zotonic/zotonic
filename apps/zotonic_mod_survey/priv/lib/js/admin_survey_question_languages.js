/* Survey editor: language tabs to the right of every question name.
 *
 * They mirror the language tabs at the top of the page and switch the language of the whole page.
 * With a single language there are no tabs. The language tabs of the email text also follow this.
 */
(function () {
    'use strict';

    window.ZSurveyQuestionLanguages = function (questions) {
        const bar = document.querySelector('#translation-tabs .language-tabs') || document.querySelector('.language-tabs');
        if (!questions || !bar) return;
        const label = questions.dataset.languagesLabel || '';

        const languages = () => [...bar.children]
            .filter(li => li.getAttribute('lang') && li.style.display !== 'none')
            .map(li => ({
                code: li.getAttribute('lang'),
                name: li.textContent.trim(),
                active: li.classList.contains('active')
            }));

        const button = lang => {
            const el = document.createElement('button');
            el.type = 'button';
            el.dataset.surveyLanguage = lang.code;
            el.textContent = lang.name;
            return el;
        };

        const sync = () => {
            const list = languages();
            const codes = list.map(lang => lang.code).join(' ');
            document.querySelector('#edit-survey-email-text > .language-tabs')
                ?.classList.toggle('has-languages', list.length > 1);
            questions.querySelectorAll('.survey-question-heading').forEach(heading => {
                let tabs = heading.querySelector('.survey-question-languages');
                if (list.length < 2) {
                    tabs?.remove();
                    return;
                }
                if (!tabs) {
                    tabs = document.createElement('div');
                    tabs.className = 'survey-question-languages';
                    tabs.setAttribute('role', 'group');
                    tabs.setAttribute('aria-label', label);
                    heading.querySelector('.survey-question-name').after(tabs);
                }
                if (tabs.dataset.codes !== codes) {
                    tabs.dataset.codes = codes;
                    tabs.replaceChildren(...list.map(button));
                }
                list.forEach((lang, i) => tabs.children[i].setAttribute('aria-pressed', String(lang.active)));
            });
        };

        let timer;
        const schedule = () => {
            clearTimeout(timer);
            timer = setTimeout(sync, 0);
        };

        questions.addEventListener('click', event => {
            const chosen = event.target.closest('[data-survey-language]');
            if (!chosen) return;
            // This question stays in place while the texts above it change (admin-edit-language-scroll.js).
            const heading = chosen.closest('.survey-question-heading');
            heading.dataset.languageAnchor = '';
            [...bar.children].find(li => li.getAttribute('lang') === chosen.dataset.surveyLanguage)
                ?.querySelector('a').click();
            delete heading.dataset.languageAnchor;
        });

        // Another language, or a language added or removed.
        new MutationObserver(schedule).observe(bar, {subtree: true, attributes: true, attributeFilter: ['class', 'style']});
        // New and copied questions.
        new MutationObserver(records => {
            if (records.some(record => [...record.addedNodes].some(node => node.nodeType === 1
                && (node.matches('.survey-question-heading') || node.querySelector('.survey-question-heading'))))) {
                schedule();
            }
        }).observe(questions, {childList: true, subtree: true});
        sync();
    };
})();
