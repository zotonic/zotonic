{% lib "css/z.editor-link-policy.css" "js/z.editor-link-policy.js" %}
{% if id %}
    {% with m.link_policy.editor[id] as policy %}
        {% include "_editor_link_policy_config.tpl" policy=policy %}
    {% endwith %}
{% else %}
    {% with m.link_policy.editor as policy %}
        {% include "_editor_link_policy_config.tpl" policy=policy %}
    {% endwith %}
{% endif %}
