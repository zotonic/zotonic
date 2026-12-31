<div class="short-answer-date" id="{{ #date }}" data-empty="{% if blk.placeholder %}{{ blk.placeholder|escape }}{% else %}{_ Choose a date _}{% endif %}">
    {% if blk.is_required %}
        {% validate id=#id name=blk.name type={presence} %}
    {% endif %}

    <input id="{{ #id }}" type="date" name="{{ blk.name }}" value="{% if answers[blk.name]|is_defined %}{{ answers[blk.name]|escape }}{% else %}{{ blk|survey_prefill:answer_user_id }}{% endif %}"
        {% if blk.minval|survey_date_limit as min_date %}min="{{ min_date }}"{% endif %}
        {% if blk.maxval|survey_date_limit as max_date %}max="{{ max_date }}"{% endif %}
    >
    <span class="short-answer-date-text" aria-hidden="true"></span>
</div>
{% javascript %}
    /* The browser decides how a date input looks (mm/dd/yyyy). Show the date over it as
       "15 May 1965" in all languages: day, month name in the language of the page, year. */
    (function() {
        const box = document.getElementById('{{ #date }}');
        const input = box?.querySelector('input');
        if (!input) return;
        const text = box.querySelector('.short-answer-date-text');
        const lang = box.closest('[lang]')?.lang || undefined;
        const month = function(date, length) {
            const options = {calendar: 'gregory', month: length};
            // As in a full date: some languages use another form of the name there.
            const name = new Intl.DateTimeFormat(lang, {...options, day: 'numeric', year: 'numeric'})
                .formatToParts(date).find(part => part.type === 'month').value;
            return /^\p{N}+$/u.test(name) ? new Intl.DateTimeFormat(lang, options).format(date) : name;
        };
        const show = function() {
            const value = /^(\d{4,})-(\d\d)-(\d\d)$/.exec(input.value);
            const write = function(length) {
                text.textContent = value
                    ? `${Number(value[3])} ${month(new Date(2000, Number(value[2]) - 1, 1), length)} ${Number(value[1])}`
                    : box.dataset.empty;
            };
            write('long');
            // Too narrow, like on a phone: 30 Sep 1965.
            if (text.scrollWidth > text.clientWidth) write('short');
            box.classList.toggle('is-empty', !value);
        };
        const typing = is_typing => box.classList.toggle('is-typing', is_typing);
        input.addEventListener('input', show);
        input.addEventListener('change', show);
        // A click opens the date picker. Whoever types sees the browser's own field while typing.
        input.addEventListener('click', function() {
            try { input.showPicker(); } catch (e) { typing(true); }
        });
        input.addEventListener('keydown', function(event) {
            if (/^\d$/.test(event.key) || /^Arrow/.test(event.key)) typing(true);
        });
        input.addEventListener('blur', () => typing(false));
        box.classList.add('is-formatted');
        show();
        new ResizeObserver(show).observe(input);
    })();
{% endjavascript %}
