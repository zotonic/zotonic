{# A display preference only. Creating a credential still requires a user gesture. #}
<input type="hidden" name="prefer_passkey" value="">
{% javascript %}
    if (window.isSecureContext && window.PublicKeyCredential &&
            PublicKeyCredential.parseCreationOptionsFromJSON && PublicKeyCredential.prototype.toJSON &&
            PublicKeyCredential.parseRequestOptionsFromJSON && navigator.credentials?.create) {
        document.getElementById("{{ form_id|escapejs }}").elements.prefer_passkey.value = "1";
    }
{% endjavascript %}
