{% if view_location %}
    {% wire name="admin-edit-view" action={redirect location=view_location} %}
{% else %}
    {% wire name="admin-edit-view" postback={view id=id} delegate=`controller_admin_edit` %}
{% endif %}
{% javascript %}
(function() {
    const editForm = document.getElementById('rscform');
    if (!editForm) return;
    const updateViewButtons = () => {
        if (!editForm.isConnected) return;
        const dirty = editForm.hasAttribute('data-formdirty');
        const label = dirty
            ? '{{ _"Save &amp; view"|unescape|escapejs }}'
            : '{{ _"View"|escapejs }}';
        const title = dirty
            ? '{{ _"Save and view the page."|escapejs }}'
            : '{{ _"View the page."|escapejs }}';
        document.querySelectorAll('#save_view, #save_view_float, #save_view_nav').forEach(button => {
            if (button.textContent !== label) button.textContent = label;
            button.title = title;
        });
    };
    // Follow the same dirty flag used by the click handler, including save replies
    // and buttons replaced by a form update.
    new MutationObserver(updateViewButtons).observe(editForm, {
        attributes: true, attributeFilter: ['data-formdirty'], childList: true, subtree: true
    });
    updateViewButtons();

    $('#rscform').on('click', '#save_view[type=submit], #save_view_float[type=submit]', function (e) {
        // Flush changes made in this task before the observer callback runs.
        $(this.form).data('ui-formdirty')?.checkMutations();
        // An unchanged form only needs viewing; keep the normal submit for edits.
        if (!this.form.hasAttribute('data-formdirty')) {
            e.preventDefault();
            z_event('admin-edit-view');
        }
    });
})();
{% endjavascript %}
