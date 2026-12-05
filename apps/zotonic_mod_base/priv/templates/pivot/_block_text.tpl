{% for b in id.blocks %}
    {% for z_language in id.language|default:[z_language] %}
        {{ b.body }} {{ b.header }} {{ b.prompt }}
    {% endfor %}
{% endfor %}

{# Keep page blocks first: pivot text has a shared length limit. #}
{# Medium text is plain, untrusted document content, not sanitized HTML. #}
{{ id.medium.media_text|escape }}
