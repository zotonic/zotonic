/* Copyright 2026 Marc Worrell. Licensed under the Apache License, Version 2.0. */

// Reveal errors only after submission, not while the user is typing.
document.addEventListener('z:validation-failed', event => {
    const field = event.detail.fields.find(element => element.type !== 'hidden');
    if (!field) return;

    const ancestors = [];
    for (let parent = field.parentElement; parent; parent = parent.parentElement) {
        ancestors.unshift(parent);
    }
    const focus = () => {
        if (field.getClientRects().length) {
            field.focus({ preventScroll: true });
            field.scrollIntoView({ block: 'center', behavior: 'auto' });
        }
    };

    ancestors.forEach(element => {
        const widget = $(element).data('z-adminwidget');
        if (widget) widget.show(true);

        if (element.classList.contains('tab-pane') && !element.classList.contains('active')) {
            const tab = Array.from(document.querySelectorAll('[data-toggle="tab"], [data-bs-toggle="tab"]'))
                .find(link => (link.getAttribute('data-target') || link.getAttribute('data-bs-target') || link.getAttribute('href')) === '#' + element.id);
            if (tab) {
                $(tab).one('shown.bs.tab', focus).tab('show');
            }
        }
    });
    requestAnimationFrame(focus);
});
