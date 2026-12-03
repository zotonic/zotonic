/* dialog js
 ----------------------------------------------------------

 @package:      Zotonic 2009, 2012, 2015
 @Author:       Tim Benniks <tim@timbenniks.nl>

 Copyright 2009 Tim Benniks
 Copyright 2012 Arjan Scherpenisse
 Copyright 2015, 2016 Arthur Clemens

 Licensed under the Apache License, Version 2.0 (the "License");
 you may not use this file except in compliance with the License.
 You may obtain a copy of the License at

 http://www.apache.org/licenses/LICENSE-2.0

 Unless required by applicable law or agreed to in writing, software
 distributed under the License is distributed on an "AS IS" BASIS,
 WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 See the License for the specific language governing permissions and
 limitations under the License.

 ---------------------------------------------------------- */

(function($) {

    const placementObservers = new WeakMap();
    const dialogs = new Map();
    let bodyStyle;

    function lockScroll() {
        if (bodyStyle) return;
        const body = document.body;
        bodyStyle = { overflow: body.style.overflow, paddingRight: body.style.paddingRight,
            modalOpen: body.classList.contains('modal-open') };
        const scrollbar = window.innerWidth - document.documentElement.clientWidth;
        if (scrollbar > 0) {
            body.style.paddingRight = (parseFloat(getComputedStyle(body).paddingRight) + scrollbar) + 'px';
        }
        body.style.overflow = 'hidden';
        body.classList.add('modal-open');
    }

    function unlockScroll() {
        if (dialogs.size || !bodyStyle) return;
        Object.assign(document.body.style, { overflow: bodyStyle.overflow, paddingRight: bodyStyle.paddingRight });
        if (!bodyStyle.modalOpen) document.body.classList.remove('modal-open');
        bodyStyle = undefined;
    }

    // Keep Bootstrap's cancellable lifecycle for existing wires and widgets.
    // Native close events themselves cannot be cancelled.
    function closeDialog(dialog) {
        const state = dialogs.get(dialog);
        if (!state) return true;
        if (state.closing) return false;
        state.closing = true;
        const event = $.Event('hide.bs.modal');
        $(dialog).trigger(event);
        if (event.isDefaultPrevented()) {
            state.closing = false;
            return false;
        }
        dialog.close();
        finishClose(dialog);
        return true;
    }

    function finishClose(dialog) {
        const state = dialogs.get(dialog);
        if (!state) return;
        state.removeDragging?.();
        dialogs.delete(dialog);
        // Keep notices visible after closing a child or the last dialog.
        $(dialog).children('.notice-wrap').appendTo(
            $('dialog.z-native-dialog[open]').last()[0] || document.body);
        $(dialog).removeClass('in show').trigger('hidden.bs.modal');
        $.dialogRemove($(dialog));
        unlockScroll();
    }

    function closeFrom(level) {
        // Close children first so the browser restores focus through the stack.
        const targets = $('.modal:visible').get().reverse()
            .filter(dialog => dialogLevel($(dialog)) >= level)
            .sort((a, b) => dialogLevel($(b)) - dialogLevel($(a)));
        return targets.every(dialog => dialogs.has(dialog)
            ? closeDialog(dialog)
            : closeBootstrapDialog(dialog));
    }

    function closeBootstrapDialog(dialog) {
        const $dialog = $(dialog);
        let hideEvent;
        const recordHide = event => {
            if (event.target === dialog) hideEvent = event;
        };
        // Inspect the event after Bootstrap has finished dispatching it, so
        // delegated handlers can veto closing too. Bootstrap owns its cleanup.
        $dialog.on('hide.bs.modal.zDialogClose', recordHide);
        dialog.addEventListener('hide.bs.modal', recordHide);
        try {
            if ($.fn.modal) {
                $dialog.modal('hide');
            } else {
                window.bootstrap?.Modal?.getInstance(dialog)?.hide();
            }
        } finally {
            $dialog.off('hide.bs.modal.zDialogClose', recordHide);
            dialog.removeEventListener('hide.bs.modal', recordHide);
        }
        return !!hideEvent && !(hideEvent.defaultPrevented || hideEvent.isDefaultPrevented?.());
    }

    function viewportBounds() {
        const viewport = window.visualViewport;
        const left = viewport?.offsetLeft || 0;
        const top = viewport?.offsetTop || 0;
        return { left, top, right: left + (viewport?.width || window.innerWidth),
            bottom: top + (viewport?.height || window.innerHeight) };
    }

    // Move the inner panel, retaining the full-height scrolling dialog around it.
    function makeDraggable($dialog, $panel) {
        const panel = $panel[0];
        const header = panel.querySelector('.modal-header');
        let drag;
        const place = (left, top) => {
            const bounds = viewportBounds();
            const rect = panel.getBoundingClientRect();
            left = Math.max(bounds.left + 8, Math.min(left, bounds.right - rect.width - 8));
            top = Math.max(bounds.top + 8, Math.min(top, bounds.bottom - header.offsetHeight - 8));
            const style = getComputedStyle(panel);
            $panel.css({
                'margin-left': (parseFloat(style.marginLeft) || 0) + left - rect.left,
                'margin-top': (parseFloat(style.marginTop) || 0) + top - rect.top
            });
        };
        const down = event => {
            if (event.button !== 0 || !event.isPrimary
                || event.target.closest('a, button, input, select, textarea, [contenteditable], [role="button"]')) return;
            const rect = panel.getBoundingClientRect();
            drag = { id: event.pointerId, x: event.clientX, y: event.clientY, left: rect.left, top: rect.top };
            header.setPointerCapture(event.pointerId);
            event.preventDefault();
        };
        const move = event => {
            if (!drag || drag.id !== event.pointerId) return;
            if (!$dialog.hasClass('z-dialog-dragged')) {
                // Freeze auto-width before changing margins on narrow viewports.
                $panel.css('width', panel.getBoundingClientRect().width);
                $dialog.addClass('z-dialog-dragged');
            }
            place(drag.left + event.clientX - drag.x, drag.top + event.clientY - drag.y);
        };
        const end = event => {
            if (!drag || drag.id !== event.pointerId) return;
            drag = undefined;
            if (header.hasPointerCapture(event.pointerId)) header.releasePointerCapture(event.pointerId);
        };
        const fit = () => {
            if (!$dialog.hasClass('z-dialog-dragged')) return;
            const rect = panel.getBoundingClientRect();
            place(rect.left, rect.top);
        };
        header.classList.add('z-dialog-drag-handle');
        header.addEventListener('pointerdown', down);
        header.addEventListener('pointermove', move);
        header.addEventListener('pointerup', end);
        header.addEventListener('pointercancel', end);
        header.addEventListener('lostpointercapture', end);
        window.addEventListener('resize', fit);
        window.visualViewport?.addEventListener('resize', fit);
        window.visualViewport?.addEventListener('scroll', fit);
        return () => {
            header.removeEventListener('pointerdown', down);
            header.removeEventListener('pointermove', move);
            header.removeEventListener('pointerup', end);
            header.removeEventListener('pointercancel', end);
            header.removeEventListener('lostpointercapture', end);
            window.removeEventListener('resize', fit);
            window.visualViewport?.removeEventListener('resize', fit);
            window.visualViewport?.removeEventListener('scroll', fit);
        };
    }

    function observePlacement($dialog, $modalDialog) {
        const dialog = $dialog[0];
        const modalDialog = $modalDialog[0];
        let frame;
        const fit = () => {
            frame = undefined;
            if (!dialog.isConnected || $dialog.hasClass('z-dialog-dragged') || !modalDialog.getClientRects().length) return;
            const bounds = modalDialog.getBoundingClientRect();
            const viewport = window.visualViewport;
            const top = (viewport?.offsetTop || 0) + 30;
            const bottom = (viewport?.offsetTop || 0) + (viewport?.height || window.innerHeight) - 30;
            const shift = Math.min(bounds.bottom - bottom, bounds.top - top);
            // Only reclaim unused space above an overflowing dialog. Never recenter on shrink.
            if (shift > 1) {
                const margin = parseFloat(window.getComputedStyle(modalDialog).marginTop) || 0;
                $modalDialog.css('margin-top', Math.max(30, margin - shift));
            }
        };
        const schedule = () => {
            if (frame === undefined) frame = window.requestAnimationFrame(fit);
        };
        const observer = window.ResizeObserver ? new ResizeObserver(schedule) : null;
        observer?.observe(modalDialog);
        window.addEventListener('resize', schedule);
        window.visualViewport?.addEventListener('resize', schedule);
        placementObservers.set(dialog, () => {
            observer?.disconnect();
            window.cancelAnimationFrame(frame);
            window.removeEventListener('resize', schedule);
            window.visualViewport?.removeEventListener('resize', schedule);
            placementObservers.delete(dialog);
        });
        schedule();
    }

    function dialogLevel($dialog) {
        const level = $dialog.attr('data-modal-level');
        if (typeof level !== 'undefined') {
            return parseInt(level);
        } else {
            return 0;
        }
    }

    function dialogTopLevel() {
        let maxLevel = undefined;
        $(".modal").each(function() {
            if ($(this).is(":visible")) {
                maxLevel = Math.max(maxLevel ?? 0, dialogLevel($(this)));
            }
        });
        return maxLevel;
    }

    function topDialog() {
        let maxLevel = 0;
        let dialog = undefined;
        $(".modal").each(function() {
            if ($(this).is(":visible")) {
                const lev = dialogLevel($(this));
                if (lev >= maxLevel) {
                    maxLevel = lev;
                    dialog = $(this);
                }
            }
        });
        return dialog;
    }

    $.extend({
        dialogAdd: function(options) {
            var width,
                level,
                $title,
                $body,
                $text,
                $modalContent,
                dialogClass,
                $modalDialog,
                $dialog;

            options = $.extend({}, $.ui.dialog.defaults, options);

            level = options.level ?? 0;
            if (level === "top") {
                let topLevel = dialogTopLevel();
                if (typeof topLevel == 'undefined') {
                    level = 0;
                } else {
                    level = topLevel + 1;
                }
            } else {
                if (!closeFrom(level)) return undefined;
            }

            let title = options.title ?? "";
            if (options.title_icon) {
                title = '<span style="font-weight: normal" class="' + options.title_icon + '"></span>&nbsp; ' + title;
            }

            if (options.backdrop !== 'static') {
              $title = $('<div>')
                .addClass('modal-header')
                .append($('<button type="button">')
                .addClass('close')
                .attr('data-dismiss', 'modal')
                .attr('aria-label', z_translate('Close'))
                .html('<span>&times;</span>'))
                .append($('<h4>')
                .addClass('modal-title')
                .html(title));
            } else {
              $title = $('<div>')
                .addClass('modal-header')
                .append($('<h4>')
                .addClass('modal-title')
                .html(title));
            }
            $modalContent = $('<div>').addClass('modal-content');
            $text = $('<div>').html(options.text);

            // if .modal-body is used in a template, don't add it again
            if ($text.hasClass('modal-body')) {
                $body = $text;
            } else {
                $body = $('<div>')
                  .addClass('modal-body')
                  .html(options.text);
            }

            $modalContent = $('<div>')
              .addClass('modal-content')
              .append($title)
              .append($body);

            dialogClass = 'modal z-native-dialog';
            if (typeof(options.addclass) == 'string') {
                dialogClass += ' ' + options.addclass;
            }

            $modalDialog = $('<div>')
              .addClass('modal-dialog')
              .append($modalContent);

            width = options.width;
            if (width) {
                if (width === 'large') {
                    $modalDialog.addClass('modal-lg');
                } else if (width === 'small') {
                    $modalDialog.addClass('modal-sm');
                } else {
                    $modalDialog.css({'width': width + 'px', 'max-width': 'calc(100% - 16px)'});
                }
            }

            const id = (level == 0) ? "zmodal" : ("zmodal-" + level);
            $title.find('.modal-title').attr('id', id + '-title');
            $dialog = $('<dialog>')
              .attr('aria-labelledby', id + '-title')
              .attr('id', id)
              .attr('data-modal-level', level)
              .addClass(dialogClass)
              .append($modalDialog)
              .appendTo($('body'));

            const dialog = $dialog[0];
            const state = { closing: false };
            dialogs.set(dialog, state);
            $dialog.toggleClass('z-dialog-no-backdrop', !options.backdrop);
            dialog.addEventListener('cancel', event => {
                event.preventDefault();
                if (options.keyboard) closeDialog(dialog);
            });
            dialog.addEventListener('close', () => finishClose(dialog));
            $dialog.on('click', '[data-dismiss="modal"], [data-bs-dismiss="modal"]', function(event) {
                event.preventDefault();
                event.stopPropagation();
                closeDialog(dialog);
            });
            // A press starting in the panel and ending outside it is not dismissal.
            let backdropPress = false;
            dialog.addEventListener('pointerdown', event => { backdropPress = event.target === dialog; });
            dialog.addEventListener('click', event => {
                if (event.target === dialog && backdropPress && options.backdrop && options.backdrop !== 'static') {
                    closeDialog(dialog);
                }
                backdropPress = false;
            });
            const showEvent = $.Event('show.bs.modal');
            // jQuery otherwise invokes HTMLDialogElement.show() as the default
            // action of "show.bs.modal", opening a non-modal dialog first.
            dialog.show = undefined;
            try {
                $dialog.trigger(showEvent);
            } finally {
                delete dialog.show;
            }
            if (showEvent.isDefaultPrevented()) {
                dialogs.delete(dialog);
                $dialog.remove();
                return undefined;
            }
            lockScroll();
            $dialog.addClass('in show');
            dialog.showModal();
            $('.notice-wrap').appendTo(dialog);
            if (options.center) $.dialogCenter($modalDialog);
            if (options.draggable) state.removeDragging = makeDraggable($dialog, $modalDialog);
            if (options.center) observePlacement($dialog, $modalDialog);

            if (typeof($.widgetManager) !== 'undefined') $dialog.widgetManager();
            z_editor_add($dialog);
            // Let callers attach lifecycle listeners before completing initialization.
            setTimeout(() => {
                if (!dialog.open) return;
                $dialog.trigger('shown.bs.modal');
                if (topDialog()?.[0] !== dialog) return;
                const target = $dialog.find('[autofocus], .do_autofocus')
                    .filter(':visible:not(:disabled)').first();
                if (target.length) target.trigger('focus');
            }, 0);
            return $dialog;
        },

        dialogClose: function(options) {
            let level;
            if (options && typeof options.level !== 'undefined') {
                if (options.level === "top") {
                    level = dialogTopLevel();
                } else {
                    level = options.level;
                }
            } else {
                level = dialogTopLevel();
            }
            if (typeof level !== 'undefined') {
                return closeFrom(level);
            }
        },

        // Called after the dialog is hidden.
        dialogRemove: function(obj) {
            if (obj) {
                const state = dialogs.get(obj[0]);
                state?.removeDragging?.();
                dialogs.delete(obj[0]);
                if (obj[0]?.open) obj[0].close();
                placementObservers.get(obj[0])?.();
                z_editor_remove(obj);
                obj.remove();
                unlockScroll();
            }
        },

        dialogCenter: function($modalDialog) {
            $modalDialog = $modalDialog || $("#zmodal");
            let newMarginTop = Math.max(0, ($(window).height() - $modalDialog.height()) / 2);
            newMarginTop *= 0.96; // visual coherence
            newMarginTop = Math.max(newMarginTop, 30);
            $modalDialog.css('margin-top', newMarginTop);
        },

        dialogScrollTo: function(position) {
            const $dialog = topDialog();
            position = position || 0;
            if ($dialog) {
                $dialog[0].scrollTop = position;
            }
        }
    });

    // Site code may still call $('#zmodal').modal('hide'). Leave ordinary
    // Bootstrap modals to their plugin; native dialogs own their own lifecycle.
    const bootstrapModal = $.fn.modal;
    if (bootstrapModal) {
        $.fn.modal = function(action, ...args) {
            return this.each(function() {
                if (dialogs.has(this)) {
                    if (action === 'hide' || action === 'toggle') closeDialog(this);
                } else {
                    bootstrapModal.call($(this), action, ...args);
                }
            });
        };
        Object.assign($.fn.modal, bootstrapModal);
    }

    $.widget('ui.show_dialog', {
        _init: function() {
            var self = this;
            this.element.click(function() {
                $.dialogAdd({
                    title: self.options.title,
                    text: self.options.text,
                    width: self.options.width,
                    addclass: self.options.addclass,
                    backdrop: self.options.backdrop,
                    keyboard: self.options.keyboard,
                    draggable: self.options.draggable,
                    level: self.options.level
                });
            });
        }
    });

    /*
    Default dialog parameters:
    title: text, will be inserted in h4
    text: text content, may contain html (will be inserted into div)
    width: (optional)
    addclass: (optional) classname will be appended to default dialog class
    backdrop: (optional) boolean (0, 1) or the string 'static'
    center: (optional) boolean (0, 1); set to 0 to align dialog to the top
    draggable: (optional) boolean; drag by the header (default true)
    level: (optional) the nesting level of the dialog
    */
    $.ui.dialog.defaults = {
        title: 'Title',
        text: 'text',
        width: undefined,
        addclass: undefined,
        backdrop: true,
        center: true,
        keyboard: true,
        draggable: true,
        level: 0
    };
})(jQuery);
