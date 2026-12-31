{# "Quiz or test question": show or hide the quiz settings of the block; settings that appear get a short yellow highlight.
   The settings are there for every language, almost 200 elements. Change them all in one go: jQuery's toggle and
   slideToggle measure the page for each element, and that freezes a long survey for a minute. #}
{% wire id=check_id
        action={script script="
            const controls = [...this.closest('.block').querySelectorAll('.test-controls')];
            const areas = new Set(controls.map(el => el.closest('.survey-quiz-area') || el));
            const flash = on => areas.forEach(el => el.classList.toggle('survey-quiz-flash', on));
            controls.forEach(el => { el.style.display = this.checked ? '' : 'none'; });
            flash(this.checked);
            if (this.checked) setTimeout(() => flash(false), 2000);
        "}
%}
