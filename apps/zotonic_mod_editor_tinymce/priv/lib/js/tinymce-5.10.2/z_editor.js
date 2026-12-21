/*jslint browser: true*/
/*global jQuery, tinymce, tinyInit, z_on_visible*/

'use strict';

var z_editor = (function ($) {

    const CLASS_EDITOR = 'z_editor',
          CLASS_EDITOR_INSTALLED = 'z_editor-installed';

    var initEditors,
        instances,
        initEditor,
        addEditor,
        removeEditor,
        currentTheme,
        currentThemePreference,
        setEditorTheme,
        syncEditorsTheme,
        syncEditorsSkin,
        observeThemeChanges,
        themeObserver,
        observedTheme;

    function selectEditorConfig($el) {
        const data = $el.metadata('zeditor');         // From z.widgetmanager.js
        let config = data.config || $el.attr('name');
        if (config) {
            // Map names like 'body$en' to 'body'
            config = config.split("$")[0];
        }
        if (typeof window.z_editor_config !== 'undefined' && typeof window.z_editor_config[config] !== 'undefined') {
            return window.z_editor_config[config];
        } else {
            return window.tinyInit ?? {}
        }
    };

    initEditors = function(className) {
        $('.' + className + ':visible').each(function () {
            addEditor($(this));
        }).removeClass(className).addClass(CLASS_EDITOR);
    };

    instances = function($el, installed) {
        if (installed && $el.hasClass(CLASS_EDITOR_INSTALLED)) {
            return $el;
        } else if (!installed && $el.hasClass(CLASS_EDITOR)) {
            return $el;
        } else {
            var editorClass = installed ? CLASS_EDITOR_INSTALLED : CLASS_EDITOR;
            return $el.find('textarea.' + editorClass);
        }
    };

    currentTheme = function() {
        return document.documentElement.getAttribute('data-bs-theme') === 'dark'
            ? 'dark'
            : 'light';
    };

    currentThemePreference = function() {
        var theme = document.documentElement.getAttribute('data-zotonic-theme');
        return theme === 'light' || theme === 'dark' || theme === 'auto'
            ? theme
            : currentTheme();
    };

    setEditorTheme = function(editor) {
        var doc;
        try {
            doc = editor.getDoc && editor.getDoc();
            if (doc && doc.documentElement) {
                doc.documentElement.setAttribute('data-bs-theme', currentTheme());
                doc.documentElement.setAttribute('data-zotonic-theme', currentThemePreference());
            }
        } catch (e) {
            // Ignore editors that are not fully initialized yet.
        }
    };

    syncEditorsTheme = function() {
        var i;
        if (window.tinymce && tinymce.editors && tinymce.editors.length) {
            for (i = 0; i < tinymce.editors.length; i += 1) {
                setEditorTheme(tinymce.editors[i]);
            }
        }
    };

    syncEditorsSkin = function() {
        var theme = currentTheme();
        if (theme === observedTheme) {
            syncEditorsTheme();
            return;
        }
        observedTheme = theme;
        $('textarea.' + CLASS_EDITOR_INSTALLED).each(function() {
            var editor,
                id = this.id,
                $el = $(this);

            if (id) {
                editor = tinymce.get(id);
                if (editor) {
                    editor.save();
                    tinymce.remove(editor);
                    $el.removeClass(CLASS_EDITOR_INSTALLED);
                    initEditor($el);
                }
            }
        });
    };

    observeThemeChanges = function() {
        observedTheme = currentTheme();
        if (!themeObserver && window.MutationObserver) {
            themeObserver = new MutationObserver(syncEditorsSkin);
            themeObserver.observe(document.documentElement, {
                attributes: true,
                attributeFilter: ['data-bs-theme', 'data-zotonic-theme']
            });
        }
    };

    function attachDialogUI(editor, dialog) {
        // TinyMCE 5 appends its menus and dialogs to the body during render,
        // outside the native modal's interactive subtree. Capture only the
        // first new UI root after this editor starts its synchronous render.
        editor.once('ScriptsLoaded', () => {
            const observer = new MutationObserver(records => {
                for (const record of records) {
                    const root = Array.from(record.addedNodes).find(node => node.matches?.('.tox-tinymce-aux'));
                    if (root) {
                        observer.disconnect();
                        dialog.appendChild(root);
                        break;
                    }
                }
            });
            observer.observe(document.body, { childList: true });
            editor.once('init remove', () => observer.disconnect());
        });
    }

    initEditor = function($el) {
        var id, options, setup, initInstanceCallback;
        id = $el.attr('id');
        if (!id) {
            id = "tiny-" + Math.random().toString(16).slice(2) + "-" + (new Date()).getTime();
            $el.attr('id', id);
        }
        options = $.extend({}, selectEditorConfig($el));
        options.selector = '#' + id;
        options.branding = false;
        if (options.skin === 'oxide' || options.skin === 'oxide-dark') {
            options.skin = currentTheme() === 'dark' ? 'oxide-dark' : 'oxide';
        }
        if ($el.attr('dir')) {
            options.directionality = $el.attr('dir');
        }
        setup = options.setup;
        options.setup = function(editor) {
            const dialog = $el[0].closest('dialog');
            if (dialog) attachDialogUI(editor, dialog);
            window.z_editor_link_policy?.tinyMCE(editor, $el[0]);
            window.z_tinymce_fullscreen(editor);
            editor.on('drop', event => window.z_fileuploader?.tinyMCEDrop(editor, event));
            editor.on('dragover', event => {
                if (window.z_fileuploader?.filesIn(event)) {
                    window.z_fileuploader.clearDragState();
                    event.preventDefault();
                }
            });
            if (typeof setup === 'function') {
                setup.call(this, editor);
            }
            editor.on('init', function() {
                setEditorTheme(editor);
            });
        };
        initInstanceCallback = options.init_instance_callback;
        options.init_instance_callback = function (editor) {
            setEditorTheme(editor);
            editor.on('Change', function (e) {
                $el.closest('form').trigger('z:editorChange');
            });
            if (typeof initInstanceCallback === 'function') {
                initInstanceCallback.call(this, editor);
            }
        }
        observeThemeChanges();
        tinymce.init(options);
        $el.addClass(CLASS_EDITOR_INSTALLED);
    };

    addEditor = function($el) {
        var id = $el.attr('id');
        if (id) {
            z_on_visible('#' + id, function() {
                tinymce.remove('#'+id);
                initEditor($el);
            });
        } else {
            setTimeout(function () {
                tinymce.remove('#'+id);
                initEditor($el);
            }, 200);
        }
    };

    removeEditor = function($el) {
        var mceId = '#' + $el.attr('id');
        tinymce.remove(mceId);
        $el.removeClass(CLASS_EDITOR_INSTALLED);
    };

    return {
        init: function () {
            initEditors('z_editor-init');
            initEditors('tinymce-init'); // tinymce-init might be still in use in code
        },

        add: function ($el) {
            instances($el, false).each(function () {
                addEditor($(this));
            });
        },

        save: function () {
            tinymce.triggerSave(); // calls save on all instances
        },

        remove: function ($el) {
            instances($el, true).each(function () {
                removeEditor($(this));
            });
        }
    };
}(jQuery));
