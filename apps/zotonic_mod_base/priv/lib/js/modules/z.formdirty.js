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
        this._on({
            input: "changed",
            change: "changed",
            "z:editorChange": "changed",
            "z:formSubmit": "submitted",
            "z:formSaved": "saved"
        });
        this._on(this.window, { beforeunload: "beforeUnload" });
    },

    changed: function() {
        this.revision++;
        this.element.attr("data-formdirty", "true");
    },

    submitted: function() {
        this.submittedRevision = this.revision;
    },

    saved: function() {
        if (this.submittedRevision === this.revision) {
            this.element.removeAttr("data-formdirty");
        }
        this.submittedRevision = undefined;
    },

    beforeUnload: function(event) {
        if (this.element[0].isConnected && this.element.is("[data-formdirty]")) {
            event.preventDefault();
            // Browsers show their own localized warning, not a custom message.
            event.originalEvent.returnValue = "";
        }
    }
});
