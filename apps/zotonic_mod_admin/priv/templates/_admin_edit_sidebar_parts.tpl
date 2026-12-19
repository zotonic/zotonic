{# Keep the outgoing widget mounted when changing between Content and Connections. #}
<section id="referrers" aria-label="{_ Incoming _}">
    <h3>← {_ Incoming _}</h3>
    {% include "_admin_edit_content_page_referrers.tpl" noheader %}
</section>
<section id="connections" aria-label="{_ Connections _}">
    <h3>→ {_ Connections _}</h3>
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
