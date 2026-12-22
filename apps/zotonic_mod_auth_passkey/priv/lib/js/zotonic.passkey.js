// Keep the password and WebAuthn response local to this document.
(() => {
    const request = async (root, body) => {
        const response = await fetch(root.dataset.api, {
            method: "POST", mode: "same-origin", credentials: "same-origin",
            cache: "no-store", redirect: "error",
            headers: { "Content-Type": "application/json", "X-Zotonic-Passkey": "1" },
            body: JSON.stringify(body)
        });
        if (!response.ok) throw new Error("failed");
        const result = await response.json();
        if (result.status !== "ok") throw Object.assign(new Error(result.error), {setup: result});
        return result;
    };

    const initRecovery = () => {
        const recovery = document.getElementById("passkey-recovery");
        if (!recovery || recovery.dataset.initialized) return;
        recovery.dataset.initialized = "true";
        recovery.addEventListener("submit", async event => {
            event.preventDefault();
            const button = recovery.querySelector('button[type="submit"]');
            if (button.disabled) return;
            const error = document.getElementById("recovery-error");
            const body = {
                cmd: "admin_revoke", user_id: Number(recovery.dataset.user),
                confirm: document.getElementById("recovery-confirm").checked,
                password: document.getElementById("recovery-password").value,
                passcode: document.getElementById("recovery-code")?.value || ""
            };
            recovery.reset();
            button.disabled = true;
            error.textContent = "";
            try {
                await request(recovery, body);
                if (!recovery.isConnected) return;
                if (recovery.hasAttribute("data-dialog")) {
                    z_event("passkey-revoked", {});
                } else {
                    recovery.hidden = true;
                    document.getElementById("recovery-done").hidden = false;
                }
            } catch (e) {
                error.textContent = error.getAttribute("data-" + e.message) || error.dataset.failed;
                button.disabled = false;
            }
        });
    };
    document.addEventListener("zotonic:passkey-recovery", initRecovery);
    initRecovery();

    // The auth UI worker replaces the login form after page load.
    // Send only a cookie status check through Cotonic, never an assertion.
    const enrollments = new WeakMap();
    const login = async event => {
        const button = event.target.closest("[data-passkey-submit]");
        if (!button || button.disabled) return;
        const box = button.closest("[data-passkey-login]");
        const error = box.querySelector('[role="alert"]');
        const code = box.querySelector("input");
        const second = box.dataset.secondFactor;
        const passcode = code?.value;
        if (code) code.value = "";
        error.textContent = "";
        button.disabled = true;
        try {
            if (!window.isSecureContext || !window.PublicKeyCredential ||
                !PublicKeyCredential.parseRequestOptionsFromJSON || !PublicKeyCredential.prototype.toJSON) {
                throw new Error("unsupported");
            }
            const options = await request(box, second
                ? {cmd: "second_options", challenge_id: second}
                : {cmd: "login_begin"});
            const credential = await navigator.credentials.get({
                publicKey: PublicKeyCredential.parseRequestOptionsFromJSON(options.publicKey)
            });
            await request(box, {
                cmd: second ? "second_finish" : "login_finish",
                challenge_id: options.challenge_id,
                credential: credential.toJSON(), passcode, enrollment: enrollments.get(box),
                remember: !!button.form?.elements.rememberme?.checked
            });
            cotonic.broker.publish("model/auth/post/check", {});
        } catch (e) {
            if (e.message === "set_passcode" && e.setup?.enrollment) {
                const setup = box.querySelector("[data-passkey-setup]");
                setup.querySelector("img").src = e.setup.image;
                setup.querySelector("code").textContent = e.setup.secret;
                enrollments.set(box, e.setup.enrollment);
                setup.hidden = false;
            }
            if (code && ["need_passcode", "set_passcode", "set_passcode_error"].includes(e.message)) {
                code.parentElement.hidden = false;
                code.focus();
            }
            const reason = e.name === "NotAllowedError" ? "cancelled" : e.message;
            error.textContent = error.getAttribute("data-" + reason) || error.dataset.failed;
            button.disabled = false;
        }
    };

    const initManager = root => {
        if (!root || root.dataset.initialized) return;
        root.dataset.initialized = "true";

        const field = name => root.querySelector("#passkey-" + name);
        const form = field("form");
        const error = field("error");
        const name = field("name");
        const password = field("password");
        const code = field("code");
        const supported = window.isSecureContext && window.PublicKeyCredential &&
            PublicKeyCredential.parseCreationOptionsFromJSON && PublicKeyCredential.prototype.toJSON;
        field("add").disabled = !supported;
        field("unsupported").hidden = !!supported;

        const post = body => request(root, body);

        const register = async (proof, label) => {
            const options = await post({ cmd: "begin", ...proof });
            const credential = await navigator.credentials.create({
                publicKey: PublicKeyCredential.parseCreationOptionsFromJSON(options.publicKey)
            });
            return post({
                cmd: "finish", challenge_id: options.challenge_id,
                credential: credential.toJSON(), name: label
            });
        };

        const close = () => {
            form.reset();
            form.hidden = true;
            error.textContent = "";
        };

        field("cancel").addEventListener("click", close);
        root.querySelectorAll("[data-action]").forEach(button => {
            button.addEventListener("click", () => {
                close();
                const row = button.closest("[data-id]");
                const action = button.dataset.action;
                form.dataset.actionName = action;
                form.dataset.row = row ? row.dataset.id : "";
                const current = row ? row.querySelector("h3").textContent : "";
                field("title").textContent = button.textContent + (row ? " — " + current : "");
                field("warning").hidden = action !== "remove";
                name.value = current;
                name.disabled = action === "remove";
                name.parentElement.hidden = name.disabled;
                form.hidden = false;
                (name.disabled ? (password || code || field("cancel")) : name).focus();
            });
        });

        form.addEventListener("submit", async event => {
            event.preventDefault();
            if (form.getAttribute("aria-busy") === "true") return;
            const action = form.dataset.actionName;
            const label = name.value.trim();
            const proof = { password: password?.value, passcode: code ? code.value : "" };
            if (password) password.value = "";
            if (code) code.value = "";
            error.textContent = "";
            form.setAttribute("aria-busy", "true");
            const buttons = root.querySelectorAll("button:enabled");
            buttons.forEach(b => b.disabled = true);
            try {
                if (action !== "remove" && (!label || new TextEncoder().encode(label).length > 128)) {
                    throw new Error("invalid_name");
                }
                if (!password) {
                    const options = await post({cmd: "reauth_begin"});
                    const credential = await navigator.credentials.get({
                        publicKey: PublicKeyCredential.parseRequestOptionsFromJSON(options.publicKey)
                    });
                    proof.challenge_id = options.challenge_id;
                    proof.credential = credential.toJSON();
                }
                if (action === "add") {
                    await register(proof, label);
                } else {
                    await post({ cmd: action, id: Number(form.dataset.row), name: label, ...proof });
                }
                if (root.closest("#passkey-dialog")) {
                    if (root.isConnected) z_event("passkey-refresh", {});
                } else {
                    location.reload();
                }
            } catch (e) {
                const reason = e.name === "NotAllowedError" ? "cancelled" :
                    e.name === "InvalidStateError" ? "duplicate_credential" : e.message;
                error.textContent = error.getAttribute("data-" + reason) || error.dataset.failed;
            } finally {
                form.removeAttribute("aria-busy");
                buttons.forEach(b => b.disabled = false);
            }
        });
    };

    document.addEventListener("click", login);
    document.addEventListener("zotonic:passkey-dialog", () => initManager(document.getElementById("passkey-manager")));
    initManager(document.getElementById("passkey-manager"));
})();
