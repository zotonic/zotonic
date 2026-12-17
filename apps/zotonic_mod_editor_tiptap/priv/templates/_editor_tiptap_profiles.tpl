{# JavaScript only. Override individual blocks using the overrules tag. #}
window.z_editor_tiptap_config = {
    ...window.z_editor_tiptap_config,
    default: {
        codeLanguages: {
            {% block code_languages %}
            erlang: 'Erlang', elixir: 'Elixir', javascript: 'JavaScript', typescript: 'TypeScript',
            html: 'HTML', css: 'CSS', scss: 'SCSS', json: 'JSON', yaml: 'YAML',
            sql: 'SQL', python: 'Python', bash: 'Shell', xml: 'XML', markdown: 'Markdown'
            {% endblock %}
        },
        ...window.z_editor_tiptap_config?.default
    },
    simple: {
        {% block simple %}
        toolbar: [
            'undo', 'redo', '|', 'bold', 'italic', '|',
            'bulletList', 'orderedList', '|', 'link', 'unlink', 'zlink'
        ]
        {% endblock %}
    },
    normal: {
        {% block normal %}
        toolbar: [
            'undo', 'redo', '|', 'format', 'bold', 'italic', 'underline', '|',
            'bulletList', 'orderedList', 'outdent', 'indent', '|',
            'link', 'unlink', 'zlink', 'zmedia', '|', 'removeFormat', 'fullscreen'
        ]
        {% endblock %}
    },
    advanced: {
        {# Right-click menu and list styles. In a block of their own, so a site
           that overrides the "advanced" block (its toolbar) keeps them.
           A menu bar is also available: menubar: true, or a list such as ['edit', 'format'] #}
        {% block advanced_menus %}
        {# Shift + right-click still opens the browser's menu #}
        contextmenu: true,
        {# Arrows next to the list buttons: circle, square, a. A. i. I. #}
        listStyles: true,
        {% endblock %}
        {# Default small device: used when the editor is narrower than smallWidth #}
        small: {
            {% block advanced_small %}
            toolbar: [
                'undo', 'redo', '|', 'format', 'bold', 'italic', '|',
                'bulletList', 'orderedList', '|', 'link', 'zmedia', 'insert', '|', 'fullscreen', 'more'
            ],
            more: [
                'underline', 'strike', 'outdent', 'indent', '|', 'zlink',
                { label: 'align', items: ['alignLeft', 'alignCenter', 'alignRight', '|', 'ltr', 'rtl'] }, '|',
                'removeFormat', 'search', 'source'
            ]
            {% endblock %}
        },
        smallWidth: 700,
        {# Default desktop. 'more' holds what is in the … menu at the end of the toolbar.
           Superscript, subscript, inline code, small text and the blocks are in the 'format' dropdown. #}
        {% block advanced %}
        toolbar: [
            'undo', 'redo', '|', 'format', 'bold', 'italic', 'underline', 'strike', '|',
            'bulletList', 'orderedList', '|', 'align', '|', 'link', 'zmedia', 'table', '|', 'fullscreen', 'more'
        ],
        more: [
            'outdent', 'indent', '|', 'zlink', 'unlink', '|', 'ltr', 'rtl', '|',
            'horizontalRule', 'hardBreak', '|', 'removeFormat', 'search', 'source'
        ]
        {% endblock %}
    }
};
