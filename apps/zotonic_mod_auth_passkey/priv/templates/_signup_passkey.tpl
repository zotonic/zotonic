<div class="form-group">
    <p class="help-block">{_ Use your device’s screen lock or security key to sign up. Keep access to your verified email for account recovery. _}</p>
    <input type="hidden" name="signup_credential" id="signup-credential">
    <button class="btn btn-primary" type="button" id="signup-create-passkey"
            data-options="{{ passkey_options|escape }}">{_ Create passkey _}</button>
    {% all include "_signup_credential_choice.tpl" %}
    <p id="signup-passkey-ready" role="status" hidden>{_ Passkey created. Complete signup to save it to your account. _}</p>
    <p id="signup_error_passkey" class="text-danger" role="alert" style="display:none">
        {_ Could not register this passkey. Switch to password and back to try again. _}
    </p>
</div>
{% javascript %}
    (() => {
        const button = document.getElementById("signup-create-passkey");
        const submit = button.form.querySelector('button[type="submit"]');
        submit.disabled = true;
        button.addEventListener("click", async () => {
            button.disabled = true;
            try {
                const publicKey = PublicKeyCredential.parseCreationOptionsFromJSON(JSON.parse(button.dataset.options));
                const credential = await navigator.credentials.create({publicKey});
                document.getElementById("signup-credential").value = JSON.stringify(credential.toJSON());
                document.getElementById("signup-passkey-ready").hidden = false;
                button.hidden = true;
                submit.disabled = false;
            } catch (_) {
                button.disabled = false;
                document.getElementById("signup_error_passkey").style.display = "block";
            }
        });
    })();
{% endjavascript %}
