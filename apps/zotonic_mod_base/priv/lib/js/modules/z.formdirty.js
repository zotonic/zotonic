/* z.formdirty.js
----------------------------------------------------------

@author Marc Worrell <marc@worrell.nl>

Copyright 2019 Marc Worrell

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

// A submit attempt is not a save: keep protecting the form until the server
// acknowledges success with z:formSaved, and keep edits made while that save
// was in flight. Failed saves must not emit z:formSaved.
$.widget("ui.formdirty", {
    _create: function() {
        this.revision = 0;
        this.submittedRevision = undefined;
        this.controls = this.formControls();
        this.observer = new MutationObserver(records => this.checkMutations(records));
        this.observer.observe(this.element[0], {
            childList: true,
            subtree: true,
            attributes: true,
            attributeOldValue: true,
            attributeFilter: ["value", "name", "disabled", "checked", "selected"]
        });
        this._on({
            input: "changed",
            change: "changed",
            "z:editorChange": "changed",
            "z:formSubmit": "submitted",
            "z:formSaved": "saved"
        });
        this._on(this.window, { beforeunload: "beforeUnload" });
    },

    _destroy: function() {
        this.observer.disconnect();
    },

    isFormControl: function(control) {
        return control.matches('input, select, textarea')
            && control.name && !control.name.startsWith('z_')
            && !control.matches(':disabled, .nosubmit, [type=button], [type=submit], [type=reset]');
    },

    formControls: function() {
        return Array.from(this.element[0].elements).filter(control => this.isFormControl(control));
    },

    // Inspect only mutations involving controls. Editor markup, labels and
    // validation messages must not dirty a form or require serializing its text.
    checkMutations: function(records) {
        records = records || this.observer.takeRecords();
        let structureChanged = false;
        let valueChanged = false;
        for (const record of records) {
            if (record.type === 'childList') {
                const hasControls = node => node.nodeType === 1
                    && (node.matches('input, select, textarea, option')
                        || node.querySelector('input, select, textarea, option'));
                structureChanged ||= [...record.addedNodes, ...record.removedNodes].some(hasControls);
                const select = record.target.closest?.('select');
                valueChanged ||= !!select && this.isFormControl(select);
            } else if (record.oldValue !== record.target.getAttribute(record.attributeName)) {
                const control = record.target.closest('input, select, textarea');
                structureChanged ||= record.attributeName === 'name' || record.attributeName === 'disabled';
                valueChanged ||= !!control && this.isFormControl(control);
            }
        }
        if (structureChanged) {
            const controls = this.formControls();
            valueChanged ||= controls.length !== this.controls.length
                || controls.some((control, index) => control !== this.controls[index]);
            this.controls = controls;
        }
        if (valueChanged) {
            // Share the notification with edit-version tracking as well.
            this.element.trigger('z:editorChange');
        }
    },

    changed: function() {
        this.revision++;
        this.element.attr("data-formdirty", "true");
    },

    submitted: function() {
        this.checkMutations();
        this.submittedRevision = this.revision;
    },

    saved: function() {
        this.checkMutations();
        if (this.submittedRevision === this.revision) {
            this.element.removeAttr("data-formdirty");
        }
        this.submittedRevision = undefined;
    },

    beforeUnload: function(event) {
        this.checkMutations();
        if (this.element[0].isConnected && this.element.is("[data-formdirty]")) {
            event.preventDefault();
            // Browsers show their own localized warning, not a custom message.
            event.originalEvent.returnValue = "";
        }
    }
});
