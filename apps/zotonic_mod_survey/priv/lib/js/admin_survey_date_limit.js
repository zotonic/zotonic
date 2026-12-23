/* Min and Max of a short answer that must be a date: chosen in a popup, never typed.
   The named text input stays the source of truth. It keeps the notations that
   z_datetime:to_datetime/1 reads: "today", "-5 years", "+2 weeks" and "2026-12-22". */
(function () {
    'use strict';

    const units = ['day', 'week', 'month', 'year'];
    const pad = (n, size) => String(n).padStart(size, '0');
    const iso = date => `${pad(date.getFullYear(), 4)}-${pad(date.getMonth() + 1, 2)}-${pad(date.getDate(), 2)}`;

    // A date of the calendar in local time, or null if it does not exist (31 February).
    function makeDate(year, month, day) {
        const date = new Date(2000, 0, 1);
        date.setFullYear(year, month - 1, day);
        return date.getMonth() === month - 1 && date.getDate() === day ? date : null;
    }

    function parse(text) {
        const value = text.trim();
        if (!value) return {kind: 'none'};
        if (value === 'today' || value === 'now') return {kind: 'today'};
        if (value === 'tomorrow') return {kind: 'relative', count: 1, unit: 'day', sign: '+'};
        if (value === 'yesterday') return {kind: 'relative', count: 1, unit: 'day', sign: '-'};
        let match = /^([+-])\s*(?:(\d+)\s+)?(day|week|month|year)[a-z]*$/.exec(value);
        if (match) {
            const count = match[2] === undefined ? 1 : Number(match[2]);
            return count ? {kind: 'relative', count, unit: match[3], sign: match[1]} : {kind: 'today'};
        }
        let date = null;
        if ((match = /^(\d{4})[-/](\d{1,2})[-/](\d{1,2})$/.exec(value))) {
            date = makeDate(Number(match[1]), Number(match[2]), Number(match[3]));
        } else if ((match = /^(\d{1,2})[-/](\d{1,2})[-/](\d{4})$/.exec(value))) {
            date = makeDate(Number(match[3]), Number(match[2]), Number(match[1]));
        }
        // Anything else is kept as it is until another limit is chosen.
        return date ? {kind: 'fixed', date} : {kind: 'unknown', text: value};
    }

    function format(limit) {
        switch (limit.kind) {
            case 'today': return 'today';
            case 'relative': return `${limit.sign}${limit.count} ${limit.unit}${limit.count === 1 ? '' : 's'}`;
            case 'fixed': return iso(limit.date);
            case 'unknown': return limit.text;
            default: return '';
        }
    }

    function label(limit, lang, text) {
        switch (limit.kind) {
            case 'today': return text.today;
            case 'relative':
                return new Intl.RelativeTimeFormat(lang, {numeric: 'always'})
                    .format(limit.sign === '-' ? -limit.count : limit.count, limit.unit);
            case 'fixed': return new Intl.DateTimeFormat(lang, {dateStyle: 'long'}).format(limit.date);
            case 'unknown': return limit.text;
            default: return text.none;
        }
    }

    // The days of a month with empty places before the first; the week starts on Monday.
    function monthDays(year, month) {
        const lead = (makeDate(year, month, 1).getDay() + 6) % 7;
        const last = new Date(2000, 0, 1);
        last.setFullYear(year, month, 0);
        return [...Array(lead).fill(null), ...Array.from({length: last.getDate()}, (_, i) => i + 1)];
    }

    if (typeof module !== 'undefined' && module.exports) {
        module.exports = {parse, format, label, monthDays};
        return;
    }

    // Repeat while the mouse button is held down, for larger numbers and years far away.
    function repeat(button, action) {
        let timer;
        const stop = () => clearTimeout(timer);
        button.addEventListener('pointerdown', event => {
            if (event.button !== 0) return;
            const again = () => { action(); timer = setTimeout(again, 80); };
            stop();
            timer = setTimeout(again, 450);
        });
        ['pointerup', 'pointerleave', 'pointercancel'].forEach(type => button.addEventListener(type, stop));
        button.addEventListener('click', action);
    }

    function init(root) {
        if (!root || root.dataset.ready) return;
        root.dataset.ready = '1';
        const lang = document.documentElement.lang || undefined;
        const input = document.getElementById(root.dataset.input);
        const button = root.querySelector('.survey-date-limit-field');
        const pop = root.querySelector('.survey-date-limit-pop');
        const choices = [...pop.querySelectorAll('[role="radio"]')];
        const count = pop.querySelector('.survey-date-limit-count');
        const unit = pop.querySelector('.survey-date-limit-unit');
        const sign = pop.querySelector('.survey-date-limit-sign');
        const days = pop.querySelector('.survey-date-limit-days');
        const title = pop.querySelector('.survey-date-limit-month');
        const text = {none: root.dataset.none, today: root.dataset.today};
        const isMin = root.dataset.side === 'min';
        let limit = parse(input.value);
        // What the popup offers first, before something is chosen.
        let relative = {kind: 'relative', count: 1, unit: 'year', sign: isMin ? '-' : '+'};
        let shown = new Date();

        const show = () => {
            if (limit.kind === 'relative') relative = limit;
            button.querySelector('span').textContent = label(limit, lang, text);
            choices.forEach(choice => {
                const checked = choice.dataset.kind === limit.kind;
                choice.setAttribute('aria-checked', String(checked));
                choice.tabIndex = checked || (limit.kind === 'unknown' && choice === choices[0]) ? 0 : -1;
            });
            pop.querySelectorAll('[data-for]').forEach(part => { part.hidden = part.dataset.for !== limit.kind; });
            count.textContent = new Intl.NumberFormat(lang).format(relative.count);
            unit.value = relative.unit;
            sign.value = relative.sign;
            showMonth();
        };
        const showMonth = () => {
            title.textContent = new Intl.DateTimeFormat(lang, {month: 'long', year: 'numeric'}).format(shown);
            const year = shown.getFullYear(), month = shown.getMonth() + 1;
            const chosen = limit.kind === 'fixed' ? iso(limit.date) : '';
            const today = iso(new Date());
            // 1 January 2001 was a Monday.
            const weekdays = [1, 2, 3, 4, 5, 6, 7].map(day => {
                const cell = document.createElement('span');
                cell.className = 'is-weekday';
                cell.setAttribute('aria-hidden', 'true'); // the days have their full date as label
                cell.textContent = new Intl.DateTimeFormat(lang, {weekday: 'short'}).format(makeDate(2001, 1, day));
                return cell;
            });
            days.replaceChildren(...weekdays, ...monthDays(year, month).map(day => {
                const cell = document.createElement(day ? 'button' : 'span');
                if (!day) return cell;
                const date = makeDate(year, month, day);
                cell.type = 'button';
                cell.textContent = day;
                cell.dataset.day = day;
                cell.setAttribute('aria-label', new Intl.DateTimeFormat(lang, {dateStyle: 'full'}).format(date));
                cell.setAttribute('aria-pressed', String(iso(date) === chosen));
                if (iso(date) === today) cell.classList.add('is-today');
                return cell;
            }));
        };
        const move = months => () => {
            const next = makeDate(shown.getFullYear(), shown.getMonth() + 1, 1);
            next.setMonth(next.getMonth() + months);
            if (next.getFullYear() < 1 || next.getFullYear() > 9999) return;
            shown = next;
            showMonth();
        };
        const save = next => {
            limit = next;
            const value = format(limit);
            if (input.value !== value) {
                input.value = value;
                input.dispatchEvent(new Event('input', {bubbles: true}));
                input.dispatchEvent(new Event('change', {bubbles: true}));
            }
            show();
            place();
        };
        // Keep the popup inside the window.
        const place = () => {
            if (pop.hidden) return;
            pop.style.left = '0';
            const over = pop.getBoundingClientRect().right - document.documentElement.clientWidth + 8;
            if (over > 0) pop.style.left = `${-over}px`;
        };
        const setOpen = (open, focus) => {
            pop.hidden = !open;
            button.setAttribute('aria-expanded', String(open));
            if (open) {
                if (limit.kind === 'fixed') shown = limit.date;
                show();
                place();
                choices.find(choice => choice.tabIndex === 0)?.focus({preventScroll: true});
                pop.scrollIntoView({block: 'nearest'});
            } else if (focus) {
                button.focus();
            }
        };
        const choose = kind => {
            if (kind === 'relative') save(relative);
            else if (kind === 'fixed') save({kind, date: limit.kind === 'fixed' ? limit.date : shown});
            else save({kind});
        };

        button.addEventListener('click', () => setOpen(pop.hidden, true));
        choices.forEach((choice, index) => {
            choice.addEventListener('click', () => {
                choose(choice.dataset.kind);
                if (choice.dataset.kind === 'none' || choice.dataset.kind === 'today') setOpen(false, true);
            });
            choice.addEventListener('keydown', event => {
                const step = {ArrowDown: 1, ArrowRight: 1, ArrowUp: -1, ArrowLeft: -1}[event.key];
                if (!step) return;
                event.preventDefault();
                const next = choices[(index + step + choices.length) % choices.length];
                choose(next.dataset.kind);
                next.focus();
            });
        });
        const add = step => () => {
            const next = relative.count + step;
            if (next >= 1 && next <= 999) save({...relative, count: next});
        };
        repeat(pop.querySelector('[data-step="-1"]'), add(-1));
        repeat(pop.querySelector('[data-step="1"]'), add(1));
        pop.querySelectorAll('[data-months]').forEach(nav => repeat(nav, move(Number(nav.dataset.months))));
        unit.addEventListener('change', () => save({...relative, unit: units.includes(unit.value) ? unit.value : 'day'}));
        sign.addEventListener('change', () => save({...relative, sign: sign.value}));
        days.addEventListener('click', event => {
            const day = event.target.closest('[data-day]');
            if (!day) return;
            save({kind: 'fixed', date: makeDate(shown.getFullYear(), shown.getMonth() + 1, Number(day.dataset.day))});
            setOpen(false, true);
        });
        // The menus in the popup are not fields of the survey; only the named input is.
        ['input', 'change'].forEach(type => pop.addEventListener(type, event => event.stopPropagation()));
        root.addEventListener('keydown', event => {
            if (event.key !== 'Escape' || pop.hidden) return;
            event.preventDefault();
            event.stopPropagation();
            setOpen(false, true);
        });
        root.addEventListener('focusout', event => {
            if (!pop.hidden && event.relatedTarget && !root.contains(event.relatedTarget)) setOpen(false);
        });
        // A click next to the open popup only closes it.
        document.addEventListener('pointerdown', event => {
            if (pop.hidden || root.contains(event.target)) return;
            event.preventDefault();
            event.stopPropagation();
            const swallow = e => { e.preventDefault(); e.stopPropagation(); };
            document.addEventListener('click', swallow, {capture: true, once: true});
            setTimeout(() => document.removeEventListener('click', swallow, true), 1000);
            setOpen(false);
        }, true);

        // A number and a date each keep their own limit when the validation changes.
        const validation = document.getElementById(root.dataset.validation);
        const kept = {};
        let mode = validation.value;
        validation.addEventListener('input', () => {
            if (validation.value === mode) return;
            const last = mode;
            mode = validation.value;
            if (last === 'date' || last === 'numericality') kept[last] = input.value;
            if (mode !== 'date' && mode !== 'numericality') return;
            const fits = mode === 'date' ? parse(input.value).kind !== 'unknown' : /^\s*-?\d*\s*$/.test(input.value);
            const value = kept[mode] ?? (fits ? input.value : '');
            input.value = value;
            limit = parse(value);
            show();
        });
        show();
    }

    window.zSurveyDateLimit = id => init(document.getElementById(id));
})();
