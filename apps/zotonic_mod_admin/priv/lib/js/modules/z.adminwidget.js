/* adminwidget js
----------------------------------------------------------

@package:   Zotonic 2009 - 2023
@Author:    Tim Benniks <tim@timbenniks.nl>

Copyright 2009-2023 Tim Benniks
Copyright 2012-2023 Arjan Scherpenisse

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

$.widget("z.adminwidget",
{
    _init: function()
    {
        var self = this;
        self.element.addClass("widget-active");
        // A module may inject another widget with its own collapse state.
        const owned = selector => self.element.find(selector).filter(function() {
            return !$(this).parentsUntil(self.element, ".widget-content, details").length;
        });
        self.item = owned("div.widget-content");
        self.header = owned(".widget-header:not(summary)").first();
        self.tabs = owned(".language-tabs");
        const doMinify = self.options.minifier || self.element.attr("data-minifier");
        if (doMinify && !self.icon) {
            if (!self.header.length) self.header = self.tabs.first();
            if (!self.header.length) return;

            const title = self.header.clone().find(".widget-header-tools, .edit-widget-hint").remove().end().text().trim();
            self.icon = $("<button>", {
                type: "button",
                class: "widget-toggle",
                "aria-label": z_translate("Click to toggle") + " " + title
            });
            if (self.header.is("ul")) {
                $("<li>").append(self.icon).prependTo(self.header);
            } else {
                self.header.prepend(self.icon);
            }
            self.header.on("click", ev => self.toggle(ev));

            var id = self.element.attr("id");
            cotonic.broker.call("model/sessionStorage/get/adminwidget-"+id)
                .then(function(msg) {
                    var minified = self.options.minifiedOnInit && self.options.minifier;
                    if (typeof msg.payload == 'boolean') {
                        minified = !msg.payload;
                    }
                    self.setVisible(!minified, true);
                });
            cotonic.broker.subscribe("model/sessionStorage/event/adminwidget-"+id,
                function(msg) {
                    self.setVisible(!!msg.payload);
                });
        }
    },

    toggle: function(ev) {
        // Leave help, module actions and editable block names to their own handlers.
        if (ev.target !== this.icon[0] && $(ev.target).closest(
            "a, button, input, select, textarea, label, [role=button], [contenteditable], .widget-header-tools",
            ev.currentTarget
        ).length) return;

        const id = this.element.attr("id");
        cotonic.broker.publish("model/sessionStorage/post/adminwidget-"+id, !this.showing);
        ev.stopPropagation();
    },

    setVisible: function(v, skipAnim) {
        var self = this;
        v ? self.show(skipAnim) : self.hide(skipAnim);
    },

    hide: function(skipAnim) {
        var self = this;
        if (skipAnim) {
            self.item.hide();
        } else {
            self.item.slideUp(200);
        }
        self.icon?.attr("aria-expanded", "false");
        self.element.removeClass("widget-expanded");
        self.showing = false;
    },

    show: function(skipAnim) {
        var self = this;
        // only show items that have content
        self.item.each(function(index) {
            var $item = $(this);
            if (!self.itemIsEmpty($item)) {
                if (skipAnim) {
                    $item.show();
                } else {
                    $item.slideDown(200);
                }
            }
        });
        self.icon?.attr("aria-expanded", "true");
        self.element.addClass("widget-expanded");
        self.showing = true;

        if (typeof z_editor !== 'undefined') {
            z_editor.init();
        }

    },

    itemIsEmpty: function(el) {
        return !$.trim(el.html());
    }
});

$.z.adminwidget.defaults = {
    minifiedOnInit: false,
    minifier: true
};
