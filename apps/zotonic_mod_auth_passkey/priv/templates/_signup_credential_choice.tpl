<div class="form-group">
    {% if passkey_ref %}
        <button id="signup-use-password" type="button" class="btn btn-link">{_ Use a password instead _}</button>
        {% wire id="signup-use-password" type="click"
                postback={signup_method signup_grant=signup_grant method=`password` email=email page=page props=props signup_props=signup_props}
                delegate=`controller_signup` %}
    {% else %}
        <button id="signup-use-passkey" type="button" class="btn btn-link">{_ Use a passkey instead of a password _}</button>
        {% wire id="signup-use-passkey" type="click"
                postback={signup_method signup_grant=signup_grant method=`passkey` email=email page=page props=props signup_props=signup_props}
                delegate=`controller_signup` %}
    {% endif %}
</div>
{% javascript %}
    (() => {
        const button = document.getElementById("signup-use-password") || document.getElementById("signup-use-passkey");
        // Method changes replace the form. Keep only the editable profile
        // fields in the surrounding step, never a password or credential.
        const step = document.getElementById("signup-email-step3");
        const fields = ["name_first", "surprefix", "name_surname", "username"]
            .map(name => button.form.elements.namedItem(name))
            .filter(field => field?.type === "text");
        {% if is_method_switch %}
            for (const field of fields) {
                if (step.signupDraft?.has(field.name)) field.value = step.signupDraft.get(field.name);
            }
            (button.form.elements.password || document.getElementById("signup-create-passkey")).focus();
        {% endif %}
        delete step.signupDraft;
        button.addEventListener("click", () => {
            step.signupDraft = new Map(fields.map(field => [field.name, field.value]));
        });
    })();
{% endjavascript %}
