/* Shared admin undo banner. Editors own the operation and retained DOM nodes.
 * show({message, undone, undo, discard}) replaces the previous operation.
 * undo returns false when restoration is no longer possible; discard releases
 * retained resources on dismissal, expiry, replacement, or failed restoration.
 */
(function () {
    'use strict';
    let banner, status, undoButton, dismissButton, pending, timer;
    const pause = () => clearTimeout(timer);
    const dismiss = () => {
        pause();
        const previous = pending;
        pending = null;
        previous?.discard?.();
        if (banner) banner.hidden = true;
    };
    const expire = () => {
        pause();
        if (!banner.matches(':hover') && !banner.contains(document.activeElement)) {
            timer = setTimeout(dismiss, pending ? 15000 : 4000);
        }
    };
    const initialize = () => {
        if (banner) return;
        banner = document.getElementById('admin-undo-template').content.firstElementChild.cloneNode(true);
        status = banner.querySelector('[role="status"]');
        undoButton = banner.querySelector('.admin-undo-action');
        dismissButton = banner.querySelector('.admin-undo-dismiss');
        undoButton.addEventListener('click', () => {
            if (!pending) return;
            const operation = pending;
            if (operation.undo() === false) { dismiss(); return; }
            pending = null;
            status.textContent = operation.undone;
            if (document.activeElement === undoButton) dismissButton.focus({preventScroll: true});
            undoButton.hidden = true;
            expire();
        });
        dismissButton.addEventListener('click', dismiss);
        banner.addEventListener('mouseenter', pause);
        banner.addEventListener('focusin', pause);
        banner.addEventListener('mouseleave', expire);
        banner.addEventListener('focusout', () => queueMicrotask(expire));
        document.body.append(banner);
    };
    window.zAdminUndo = {
        show(operation) {
            initialize();
            dismiss();
            pending = operation;
            status.textContent = operation.message;
            undoButton.hidden = false;
            banner.hidden = false;
            expire();
        },
        dismiss
    };
})();
