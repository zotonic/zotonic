{# Match the ACL-filtered edge overviews, not the truncated widget lists. #}
{% with m.search.paged[{edges hassubject=id pagelen=1}], m.search.paged[{edges hasobject=id pagelen=1}] as outgoing, incoming %}
    <strong title="{_ Connections _}"><span class="sr-only">{_ Connections _}</span> → {{ outgoing.total|default:0 }}</strong>
    <span class="text-muted" title="{_ Incoming _}"><span class="sr-only">{_ Incoming _}</span> ← {{ incoming.total|default:0 }}</span>
{% endwith %}
