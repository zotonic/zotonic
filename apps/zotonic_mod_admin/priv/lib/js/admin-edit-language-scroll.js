/* Preserve the visible field across synchronized edit-language tabs and editor initialization. */
(function ($) {
    'use strict';

    const selector = '.language-tabs > li > a[data-toggle="tab"]';
    const visible = element => element?.isConnected && element.getClientRects().length > 0;
    let pending;

    function stop() {
        if (!pending) return;
        cancelAnimationFrame(pending.frame);
        clearTimeout(pending.timer);
        pending.observer?.disconnect();
        pending = null;
    }

    function restore() {
        const state = pending;
        if (!state || !visible(state.target)) return;
        const delta = state.target.getBoundingClientRect().top - state.top;
        if (Math.abs(delta) > 0.5) state.scroller.scrollBy({top: delta, behavior: 'instant'});
    }

    function schedule() {
        if (!pending) return;
        cancelAnimationFrame(pending.frame);
        pending.frame = requestAnimationFrame(restore);
    }

    $(document).on('show.bs.tab.adminLanguageScroll', selector, function (event) {
        const form = document.getElementById('rscform');
        if (!form || !this.closest('#rscform, #translation-tabs')) return;
        const language = this.closest('li').getAttribute('lang');
        const previous = event.relatedTarget?.closest('li').getAttribute('lang');
        if (!previous || previous === language || pending?.language === language) return;
        stop();

        let top = window.visualViewport?.offsetTop || 0;
        document.querySelectorAll('.navbar-fixed-top, #translation-tabs').forEach(header => {
            if (!visible(header)) return;
            const style = getComputedStyle(header);
            if (style.position === 'fixed' || style.position === 'sticky') {
                top = Math.max(top, header.getBoundingClientRect().bottom);
            }
        });
        // Prefer the smallest field/block crossing the unobscured top of the viewport.
        const candidates = Array.from(form.querySelectorAll('.form-group, .block, .widget'))
            .filter(visible)
            .map(element => ({element, rect: element.getBoundingClientRect()}))
            .filter(({rect}) => rect.bottom > top && rect.top < window.innerHeight)
            .sort((a, b) => Math.max(0, a.rect.top - top) - Math.max(0, b.rect.top - top)
                || a.rect.height - b.rect.height);
        // Language tabs inside the form keep their own place: they mark it with data-language-anchor.
        const anchor = form.querySelector('[data-language-anchor]') || candidates[0]?.element;
        if (!anchor) return;
        let target = anchor;
        const pane = anchor.closest('.tab-pane');
        if (pane?.classList.contains('edit-language-' + previous)) {
            const nextPane = Array.from(pane.parentElement.children)
                .find(element => element.classList.contains('edit-language-' + language));
            if (!nextPane) return;
            const field = anchor.querySelector('[id][name]');
            const suffix = '--' + previous;
            const nextField = field?.id.endsWith(suffix)
                && document.getElementById(field.id.slice(0, -suffix.length) + '--' + language);
            const groups = Array.from(pane.querySelectorAll('.form-group'));
            target = nextField?.closest('.form-group')
                || nextPane.querySelectorAll('.form-group')[groups.indexOf(anchor)] || nextPane;
        }
        let scroller = window;
        for (let parent = anchor.parentElement; parent && parent !== document.body; parent = parent.parentElement) {
            if (/(auto|scroll)/.test(getComputedStyle(parent).overflowY)) {
                scroller = parent;
                break;
            }
        }
        pending = {language, target, scroller, top: anchor.getBoundingClientRect().top};
    });

    $(document).on('shown.bs.tab.adminLanguageScroll', selector, function () {
        if (!pending || !this.closest('#rscform, #translation-tabs')) return;
        if (!pending.observer) {
            pending.observer = new ResizeObserver(schedule);
            const form = document.getElementById('rscform');
            pending.observer.observe(form);
            form.querySelectorAll('.widget').forEach(element => pending.observer.observe(element));
            pending.timer = setTimeout(stop, 2000);
        }
        schedule();
    });

    // Never compete with intentional scrolling, typing, or another interaction.
    ['wheel', 'touchstart', 'pointerdown', 'keydown'].forEach(type => {
        document.addEventListener(type, stop, {capture: true, passive: true});
    });
})(jQuery);
