{# Keep policy pages readable when opened from the agreement dialog. #}
{% if m.config.mod_authentication.tos_update_agree.value %}
    {% if not id or (id != m.rsc.signup_tos.id and id != m.rsc.signup_privacy.id) %}
        {% lib "js/z.authentication-terms.js" %}
    {% endif %}
{% endif %}
