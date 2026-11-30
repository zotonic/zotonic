<span class="connection-preview" aria-hidden="true">
    {% if id.depiction %}
        {% image id mediaclass="admin-list-dashboard" alt="" %}
    {% elseif id.is_a.collection %}
        <span class="glyphicon glyphicon-folder-open"></span>
    {% else %}
        <span class="glyphicon glyphicon-file"></span>
    {% endif %}
</span>
<span class="connection-description">
    <span class="connection-title">{{ id.title|default:id.short_title|default:_"untitled" }}</span>
    <span class="connection-meta">
        <span class="connection-category">{{ id.category_id.title }}</span>
        {% if id.is_a.collection %}
            {% live template="_rsc_edge_collection_count.tpl" element="span" topic={object id=id predicate="haspart"} id=id %}
        {% endif %}
        {% if not id.is_published %}<span class="connection-unpublished">{_ Unpublished _}</span>{% endif %}
        <span>{_ Modified: _} {{ id.modified|date:"Y-m-d H:i" }}</span>
    </span>
    {% if id.medium %}
        <span class="connection-detail">{{ id.medium.original_filename|escape }} · {{ id.medium.size|filesizeformat }} · {{ id.medium.mime|escape }}</span>
    {% elseif id.summary %}
        <span class="connection-detail">{{ id.summary|striptags|truncate:160 }}</span>
    {% endif %}
</span>
