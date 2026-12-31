{# Keep the outgoing widget mounted when changing between Content and Connections. #}
<section id="referrers" aria-label="{_ Incoming _}">
    <h3>← {_ Incoming _}</h3>
    {% include "_admin_edit_content_page_referrers.tpl" noheader %}
</section>
<section id="connections" aria-label="{_ Connections _}">
    <h3>
        → {_ Connections _}
        <button type="button" data-edit-shortcut="connections" hidden
                aria-controls="referrers connections"
                aria-label="{_ Show incoming and outgoing connections _}"
                title="{_ Show incoming and outgoing connections _}">
            <span class="fa fa-expand" aria-hidden="true"></span>
        </button>
        <button type="button" data-edit-shortcut="content" hidden
                aria-controls="poststuff"
                aria-label="{_ Back to Content _}"
                title="{_ Back to Content _}">
            <span class="fa fa-compress" aria-hidden="true"></span>
        </button>
        {# Closes the connections column beside the content; the Connections tab opens it again. #}
        <button type="button" class="edit-connections-close"
                aria-label="{_ Close connections _}"
                title="{_ Close connections _}">
            <span aria-hidden="true">&times;</span>
        </button>
    </h3>
    {% include "_admin_edit_content_page_connections.tpl" noheader editor_shortcuts %}
</section>
<section id="tools" aria-label="{_ Details _}">
    {% all catinclude "_admin_edit_content_sidebar_extra.tpl" id %}
    {% if id.is_a.meta %}
        {% include "_admin_edit_meta_features.tpl" %}
        {% optional include "_admin_edit_content_timezone.tpl" %}
    {% endif %}
    {% all catinclude "_admin_edit_sidebar.tpl" id languages=languages %}
</section>
