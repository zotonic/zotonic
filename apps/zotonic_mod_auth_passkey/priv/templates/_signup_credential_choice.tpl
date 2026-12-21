<div class="form-group">
    {% if passkey_ref %}
        <button id="signup-use-password" type="button" class="btn btn-default">{_ Use a password instead _}</button>
        {% wire id="signup-use-password" type="click"
                postback={signup_method signup_grant=signup_grant method=`password` email=email page=page props=props signup_props=signup_props}
                delegate=`controller_signup` %}
    {% else %}
        <button id="signup-use-passkey" type="button" class="btn btn-default" hidden>{_ Use a passkey instead of a password _}</button>
        {% wire id="signup-use-passkey" type="click"
                postback={signup_method signup_grant=signup_grant method=`passkey` email=email page=page props=props signup_props=signup_props}
                delegate=`controller_signup` %}
        {% javascript %}
            if (window.isSecureContext && window.PublicKeyCredential &&
                    PublicKeyCredential.parseCreationOptionsFromJSON && PublicKeyCredential.prototype.toJSON) {
                document.getElementById("signup-use-passkey").hidden = false;
            }
        {% endjavascript %}
    {% endif %}
</div>
