{% if view_location %}
    {% wire name="admin-edit-view" action={redirect location=view_location} %}
{% else %}
    {% wire name="admin-edit-view" postback={view id=id} delegate=`controller_admin_edit` %}
{% endif %}
<template id="{{ #view_dialog }}">
    <p>{_ You have unsaved changes. Do you want to save them before viewing the page? _}</p>
    <div class="modal-footer">
        <button type="button" class="btn btn-danger pull-left" data-view="discard">{_ Discard &amp; view _}</button>
        <button type="button" class="btn btn-default" data-dismiss="modal">{_ Cancel _}</button>
        <button type="button" class="btn btn-primary" data-view="save">{_ Save &amp; view _}</button>
    </div>
</template>
{% javascript %}
(function() {
    const editForm = document.getElementById('rscform');
    if (!editForm) return;
    const updateViewButtons = () => {
        if (!editForm.isConnected) return;
        const dirty = editForm.hasAttribute('data-formdirty');
        const label = '{{ _"View"|escapejs }}';
        const title = dirty
            ? '{{ _"View the page. You have unsaved changes."|escapejs }}'
            : '{{ _"View the page."|escapejs }}';
        const buttons = '#save_view, #save_view_float, #save_view_nav, [data-save-action="save_view"]';
        document.querySelectorAll(buttons).forEach(button => {
            if (button.title === title && button.textContent === (dirty ? '● ' : '') + label) return;
            button.title = title;
            button.textContent = label;
            if (dirty) {
                const dot = document.createElement('span');
                dot.className = 'text-danger';
                dot.setAttribute('aria-hidden', 'true');
                dot.textContent = '● ';
                button.prepend(dot);
            }
        });
    };
    // Follow the same dirty flag used by the click handler, including save replies
    // and buttons replaced by a form update.
    new MutationObserver(updateViewButtons).observe(editForm, {
        attributes: true, attributeFilter: ['data-formdirty'], childList: true, subtree: true
    });
    updateViewButtons();

    $('#rscform').on('click', '#save_view[type=submit], #save_view_float[type=submit]', function (e) {
        e.preventDefault();
        // Flush changes made in this task before the observer callback runs.
        $(editForm).data('ui-formdirty')?.checkMutations();
        if (!editForm.hasAttribute('data-formdirty')) {
            z_event('admin-edit-view');
            return;
        }

        const dialog = $.dialogAdd({
            title: '{{ _"Unsaved changes"|escapejs }}',
            text: document.getElementById('{{ #view_dialog }}').innerHTML,
            level: 'top'
        });
        dialog?.find('[data-view]').on('click', event => {
            if (!$.dialogClose({level: Number(dialog.attr('data-modal-level'))})) return;
            if (!editForm.isConnected) return;
            if (event.currentTarget.dataset.view === 'save') {
                // Preserve validation and the original submitter without another click.
                editForm.requestSubmit(this);
            } else {
                editForm.removeAttribute('data-formdirty');
                z_event('admin-edit-view');
            }
        });
    });
})();
{% endjavascript %}
