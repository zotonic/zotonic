{% extends "email_base.tpl" %}
{% block title %}{_ Your passkeys have changed _}{% endblock %}
{% block body %}
    {% if passkey_action == `signup_passkey` %}
        <p>{_ Your account was created with a passkey. No password was set. _}</p>
    {% elseif passkey_action == `added` %}
        <p>{_ A passkey was added to your account. _}</p>
    {% elseif passkey_action == `admin_revoked` %}
        <p>{_ An administrator revoked all your passkeys and signed you out on all devices. _}</p>
    {% elseif passkey_action == `account_removed` %}
        <p>{_ Login access was removed from your account. All passkeys and sessions were invalidated. _}</p>
    {% elseif passkey_action == `merged` %}
        <p>{_ Your account was involved in an account merge. Sessions were closed and passkeys from the removed account were discarded. _}</p>
    {% elseif passkey_action == `totp_reset` %}
        <p>{_ An administrator reset your two-factor authentication and signed you out. Your passkeys were kept. _}</p>
    {% elseif passkey_action == `recovered` %}
        <p>{_ Your password was reset and your previous sessions were closed. Please review your passkeys. _}</p>
    {% else %}
        <p>{_ A passkey was removed from your account. _}</p>
    {% endif %}
    <p>{_ If you did not make this change, contact the site administrator immediately. _}</p>
    <p><a href="{% url passkey_manage absolute_url %}">{_ Review your passkeys _}</a></p>
{% endblock %}
