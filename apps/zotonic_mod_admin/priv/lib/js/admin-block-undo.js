/* Undo block deletion and reordering without losing unsaved translations or widget event handlers. */
(function () {
    'use strict';
    function offerBlockUndo(item, text) {
        window.zAdminUndo.show({
            message: item.deleted ? text.deleted : text.moved,
            undone: item.deleted ? text.restored : text.moveUndone,
            discard: () => { if (item.deleted) jQuery(item.node).remove(); },
            undo: () => {
                if (!item.parent.isConnected || (!item.deleted && !item.node.isConnected)) return false;
                const content = jQuery(item.node);
                if (!item.deleted) {
                    z_editor_save(content);
                    z_editor_remove(content);
                }
                const next = item.next?.parentElement === item.parent ? item.next
                    : item.previous?.parentElement === item.parent ? item.previous.nextElementSibling : null;
                item.parent.insertBefore(item.node, next);
                z_editor_add(content);
                jQuery(item.form).trigger('change').trigger('z:editorChange');
                return true;
            }
        });
    }

    window.zAdminDisconnectPage = function (trigger) {
        const block = trigger.closest('.block-page');
        const input = block.querySelector('input[name="blocks[].rsc_id"]');
        if (!input.value) return;
        const value = input.value;
        const preview = jQuery(block.querySelector('.rsc-item-wrapper'));
        const contents = preview.contents().detach();
        const update = connected => {
            block.querySelector('.page-connect').hidden = connected;
            block.querySelector('.page-disconnect').hidden = !connected;
            jQuery(block.closest('form')).trigger('change').trigger('z:editorChange');
        };
        input.value = '';
        update(false);
        window.zAdminUndo.show({
            message: block.dataset.disconnected,
            undone: block.dataset.connectionRestored,
            discard: () => contents.remove(),
            undo: () => {
                // A subsequently selected page must not be overwritten by an older undo.
                if (!block.isConnected || input.value) return false;
                input.value = value;
                preview.empty().append(contents);
                update(true);
                return true;
            }
        });
    };

    window.zAdminBlockPosition = function (node) {
        // Sortable inserts a placeholder and helper; neither is a real sibling.
        const block = jQuery(node);
        return {node, parent: node.parentElement, form: node.closest('form'),
            next: block.nextAll('li.block:not(.ui-sortable-placeholder, .ui-sortable-helper)').first()[0] || null,
            previous: block.prevAll('li.block:not(.ui-sortable-placeholder, .ui-sortable-helper)').first()[0] || null};
    };

    window.zAdminBlockMoved = function (item) {
        if (!item || !item.node.isConnected) return;
        const position = window.zAdminBlockPosition(item.node);
        if (position.parent === item.parent && position.next === item.next) return;
        const wrapper = item.node.closest('#edit-blocks-wrapper');
        if (wrapper) offerBlockUndo(item, wrapper.dataset);
    };

    window.zAdminDeleteBlock = function (node) {
        const wrapper = node.closest('#edit-blocks-wrapper');
        if (!wrapper || !node.isConnected) return;
        const block = jQuery(node);
        z_editor_save(block);
        const item = {node, parent: node.parentElement, next: node.nextElementSibling,
            previous: node.previousElementSibling, form: node.closest('form'), deleted: true};
        z_editor_remove(block);
        block.detach();
        jQuery(item.form).trigger('change').trigger('z:editorChange');
        offerBlockUndo(item, wrapper.dataset);
    };
})();
