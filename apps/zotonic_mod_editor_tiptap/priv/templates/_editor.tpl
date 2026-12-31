{# Self-contained editor integration; no mod_editor_tinymce templates or assets. #}
{% block _editor %}
{% include "_editor_link_policy.tpl" id=id %}
{% lib "css/editor-tiptap.css" "css/editor-tiptap-body.css" "css/z.editor-fullscreen.css" %}
{% all include "_editor_tiptap_head.tpl" %}
{# Profiles must be available before widgets can initialize the bundled editor. #}
<script nonce="{{ m.req.csp_nonce }}">
    {% include "_editor_tiptap_profiles.tpl" %}
</script>
{% lib "js/zotonic-editor-tiptap.js" %}

{% wire name="zmedia" action={dialog_open
    intent="select" template="_action_dialog_connect.tpl"
    title=_"Insert media" width="large" subject_id=id predicate=`depiction`
    is_zmedia tab="depiction" callback="window.z_editor_tiptap.mediaDone"
    center=0 level=5 autoclose
    tabs_enabled=zmedia_tabs_enabled tabs_disabled=zmedia_tabs_disabled|default:["new"]
} %}
{% wire name="zlink" action={dialog_open
    intent="select" template="_action_dialog_connect.tpl"
    title=_"Add link" width="large" subject_id=id
    is_zlink tab="find" callback="window.z_editor_tiptap.linkDone"
    center=0 level=5 autoclose
    tabs_enabled=zlink_tabs_enabled tabs_disabled=zlink_tabs_disabled
} %}

{% javascript %}
    window.z_editor_tiptap.configure({
        mediaPreviewUrl: "{% url admin_media_preview id="__ID__" %}",
        labels: {
            toolbar: "{{ _"Text formatting"|escapejs }}",
            undo: "{{ _"Undo"|escapejs }}", redo: "{{ _"Redo"|escapejs }}",
            format: "{{ _"Format"|escapejs }}", paragraph: "{{ _"Paragraph"|escapejs }}",
            h1: "{{ _"Heading 1"|escapejs }}", h2: "{{ _"Heading 2"|escapejs }}",
            h3: "{{ _"Heading 3"|escapejs }}", h4: "{{ _"Heading 4"|escapejs }}",
            h5: "{{ _"Heading 5"|escapejs }}", h6: "{{ _"Heading 6"|escapejs }}",
            bold: "{{ _"Bold"|escapejs }}", italic: "{{ _"Italic"|escapejs }}",
            underline: "{{ _"Underline"|escapejs }}", strike: "{{ _"Strikethrough"|escapejs }}",
            subscript: "{{ _"Subscript"|escapejs }}", superscript: "{{ _"Superscript"|escapejs }}",
            bulletList: "{{ _"Bullet list"|escapejs }}", orderedList: "{{ _"Numbered list"|escapejs }}",
            indent: "{{ _"Indent"|escapejs }}", outdent: "{{ _"Outdent"|escapejs }}",
            blockquote: "{{ _"Quote"|escapejs }}", codeBlock: "{{ _"Code block"|escapejs }}",
            aside: "{{ _"Aside"|escapejs }}", note: "{{ _"Note"|escapejs }}", div: "{{ _"Div"|escapejs }}",
            codeLanguage: "{{ _"Code language"|escapejs }}", plainText: "{{ _"Plain text"|escapejs }}",
            alignLeft: "{{ _"Align left"|escapejs }}", alignCenter: "{{ _"Align center"|escapejs }}",
            alignRight: "{{ _"Align right"|escapejs }}",
            ltr: "{{ _"Left to right"|escapejs }}", rtl: "{{ _"Right to left"|escapejs }}",
            horizontalRule: "{{ _"Horizontal line"|escapejs }}", hardBreak: "{{ _"Line break"|escapejs }}",
            link: "{{ _"Insert or edit link"|escapejs }}", unlink: "{{ _"Remove link"|escapejs }}",
            zlink: "{{ _"Insert internal link"|escapejs }}", zmedia: "{{ _"Insert or edit media"|escapejs }}",
            mediaProperties: "{{ _"Media Properties"|escapejs }}",
            removeFormat: "{{ _"Remove formatting"|escapejs }}", fullscreen: "{{ _"Full window"|escapejs }}",
            table: "{{ _"Table"|escapejs }}", insertTable: "{{ _"Insert table"|escapejs }}",
            addRowAfter: "{{ _"Add row"|escapejs }}", addColumnAfter: "{{ _"Add column"|escapejs }}",
            deleteRow: "{{ _"Delete row"|escapejs }}", deleteColumn: "{{ _"Delete column"|escapejs }}",
            toggleHeaderRow: "{{ _"Toggle header row"|escapejs }}", mergeCells: "{{ _"Merge cells"|escapejs }}",
            splitCell: "{{ _"Split cell"|escapejs }}", deleteTable: "{{ _"Delete table"|escapejs }}",
            url: "{{ _"URL"|escapejs }}", invalidUrl: "{{ _"Enter a valid link."|escapejs }}",
            apply: "{{ _"Apply changes"|escapejs }}", cancel: "{{ _"Cancel"|escapejs }}",
            required: "{{ _"This field is required."|escapejs }}",
            save: "{{ _"Save"|escapejs }}",
            saveAndView: "{{ _"Save &amp; view"|unescape|escapejs }}",
            close: "{{ _"Close"|escapejs }}",
            ok: "{{ _"OK"|escapejs }}",
            source: "{{ _"Source code"|escapejs }}",
            search: "{{ _"Find and replace"|escapejs }}", find: "{{ _"Find"|escapejs }}",
            replaceWith: "{{ _"Replace with"|escapejs }}", previous: "{{ _"Previous"|escapejs }}",
            next: "{{ _"Next"|escapejs }}", replace: "{{ _"Replace"|escapejs }}",
            replaceAll: "{{ _"Replace all"|escapejs }}", matchCase: "{{ _"Match case"|escapejs }}",
            wholeWords: "{{ _"Whole words"|escapejs }}", noMatches: "{{ _"No matches"|escapejs }}",
            matchOf: "{{ _"{n} of {total}"|escapejs }}",
            menubar: "{{ _"Menu"|escapejs }}", more: "{{ _"More"|escapejs }}", edit: "{{ _"Edit"|escapejs }}", insert: "{{ _"Insert"|escapejs }}",
            tools: "{{ _"Tools"|escapejs }}", headings: "{{ _"Headings"|escapejs }}",
            blocks: "{{ _"Blocks"|escapejs }}", align: "{{ _"Align"|escapejs }}", empty: "{{ _"Nothing here"|escapejs }}",
            selectAll: "{{ _"Select all"|escapejs }}", code: "{{ _"Inline code"|escapejs }}",
            small: "{{ _"Small text"|escapejs }}",
            contextMenu: "{{ _"Text actions"|escapejs }}", openLink: "{{ _"Open link in a new tab"|escapejs }}",
            bulletListStyle: "{{ _"Bullet list style"|escapejs }}", orderedListStyle: "{{ _"Numbered list style"|escapejs }}",
            listDefault: "{{ _"Default"|escapejs }}", circle: "{{ _"Circle"|escapejs }}", square: "{{ _"Square"|escapejs }}",
            lowerAlpha: "{{ _"Lowercase letters"|escapejs }}", upperAlpha: "{{ _"Uppercase letters"|escapejs }}",
            lowerRoman: "{{ _"Lowercase Roman numerals"|escapejs }}", upperRoman: "{{ _"Uppercase Roman numerals"|escapejs }}",
            noList: "{{ _"No list"|escapejs }}",
            addRowBefore: "{{ _"Add row before"|escapejs }}", addColumnBefore: "{{ _"Add column before"|escapejs }}",
            toggleHeaderCell: "{{ _"Toggle header cell"|escapejs }}",
            tableProperties: "{{ _"Table properties"|escapejs }}", cellProperties: "{{ _"Cell properties"|escapejs }}",
            width: "{{ _"Width"|escapejs }}", widthHelp: "{{ _"For example 100% or 400px."|escapejs }}",
            alignment: "{{ _"Alignment"|escapejs }}", verticalAlignment: "{{ _"Vertical alignment"|escapejs }}",
            none: "{{ _"None"|escapejs }}", top: "{{ _"Top"|escapejs }}", middle: "{{ _"Middle"|escapejs }}",
            bottom: "{{ _"Bottom"|escapejs }}", border: "{{ _"Border"|escapejs }}", "default": "{{ _"Default"|escapejs }}",
            noBorder: "{{ _"No border"|escapejs }}", thinBorder: "{{ _"Thin lines"|escapejs }}",
            cellPadding: "{{ _"Cell padding"|escapejs }}", noPadding: "{{ _"None"|escapejs }}",
            smallPadding: "{{ _"Small"|escapejs }}", largePadding: "{{ _"Large"|escapejs }}",
            caption: "{{ _"Caption"|escapejs }}", captionHelp: "{{ _"Shown above the table. Leave empty for no caption."|escapejs }}",
            cssClass: "{{ _"Class"|escapejs }}", tableClassHelp: "{{ _"For example table, table-striped or table-condensed."|escapejs }}",
            headerRow: "{{ _"First row is a header"|escapejs }}", headerCell: "{{ _"Header cell"|escapejs }}"
        }
    });
    {% all include tiptap_overrides_tpl|default:"_editor_tiptap_overrides_js.tpl" id=id %}
    {% if not is_editor_include %}z_editor_init();{% endif %}
{% endjavascript %}
{% endblock %}
