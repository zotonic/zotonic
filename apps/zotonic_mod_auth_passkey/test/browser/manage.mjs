// Copyright 2026 Marc Worrell
// SPDX-License-Identifier: Apache-2.0
// Run only through Zotonic's testsandbox. Credentials arrive on a private pipe.
import { strict as assert } from "node:assert";
import { createHmac } from "node:crypto";
import { spawn } from "node:child_process";
import { EventEmitter, once } from "node:events";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { createInterface } from "node:readline";
import { setTimeout as delay } from "node:timers/promises";

import { firefoxArgs, firefoxPage } from "./firefox.mjs";

const executable = process.env.CHROME_BIN || (process.platform === "darwin"
    ? "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" : "chromium");

// DevTools pipe frames are NUL-delimited JSON. Only commands have IDs.
// Never expose browser control over a listening socket.
function devtools(chrome, events) {
    const pending = new Map();
    let buffer = "";
    let sequence = 0;
    chrome.stdio[4].setEncoding("utf8").on("data", chunk => {
        const frames = (buffer + chunk).split("\0");
        buffer = frames.pop();
        for (const frame of frames) {
            const { id, result, error, method, sessionId } = JSON.parse(frame);
            if (method === "Page.loadEventFired") events.emit("loaded:" + sessionId);
            pending.get(id)?.(result, error);
            pending.delete(id);
        }
    });
    chrome.once("exit", () => {
        for (const reply of pending.values()) reply(null, { message: "Chrome exited" });
        pending.clear();
    });
    return (method, params = {}, sessionId) => new Promise((resolve, reject) => {
        const id = ++sequence;
        const timer = setTimeout(() => {
            pending.delete(id);
            reject(new Error(method + " timed out"));
        }, 20000);
        pending.set(id, (result, error) => {
            clearTimeout(timer);
            if (error) reject(new Error(method + ": " + error.message));
            else resolve(result);
        });
        chrome.stdio[3].write(JSON.stringify({ id, method, params, sessionId }) + "\0");
    });
}

async function chromePage(chrome, origin) {
    const events = new EventEmitter();
    const send = devtools(chrome, events);
    const {targetId} = await send("Target.createTarget", {url: "about:blank"});
    let {sessionId} = await send("Target.attachToTarget", {targetId, flatten: true});
    const page = (method, params) => send(method, params, sessionId);
    const evaluate = async (fn, ...args) => {
        const {result, exceptionDetails} = await page("Runtime.evaluate", {
            expression: "(" + fn + ")(..." + JSON.stringify(args) + ")",
            awaitPromise: true, returnByValue: true, userGesture: true
        });
        if (exceptionDetails) throw new Error(exceptionDetails.exception?.description || exceptionDetails.text);
        return result.value;
    };
    const loaded = () => once(events, "loaded:" + sessionId, {signal: AbortSignal.timeout(15000)});
    const visit = async path => {
        const [, nav] = await Promise.all([loaded(), page("Page.navigate", {url: origin + path})]);
        if (nav.errorText) throw new Error(nav.errorText);
        assert.equal(await evaluate(() => location.origin), origin);
    };
    await page("Page.enable");
    await page("Network.enable");
    await page("Network.setBlockedURLs", {urls: ["*maskable_icon*", "*manifest.json*"]});
    await page("WebAuthn.enable", {enableUI: false});
    const addAuthenticator = () => page("WebAuthn.addVirtualAuthenticator", {options: {
        protocol: "ctap2", transport: "internal", hasResidentKey: true,
        hasUserVerification: true, isUserVerified: true, automaticPresenceSimulation: true
    }});
    const {authenticatorId} = await addAuthenticator();
    const switchContext = async (syncKey = false) => {
        const key = syncKey && (await page("WebAuthn.getCredentials", {authenticatorId})).credentials[0];
        const ownerSession = sessionId;
        const {browserContextId} = await send("Target.createBrowserContext");
        const other = await send("Target.createTarget", {url: "about:blank", browserContextId});
        ({sessionId} = await send("Target.attachToTarget", {targetId: other.targetId, flatten: true}));
        await page("Page.enable");
        await page("Network.enable");
        await page("Network.setBlockedURLs", {urls: ["*maskable_icon*", "*manifest.json*"]});
        if (syncKey) {
            await page("WebAuthn.enable", {enableUI: false});
            const otherAuthenticator = await addAuthenticator();
            await page("WebAuthn.addCredential", {...otherAuthenticator, credential: key});
        }
        return async () => {
            sessionId = ownerSession;
            await send("Target.disposeBrowserContext", {browserContextId});
        };
    };
    const expireSession = () => page("Network.deleteCookies", {name: "z.auth", url: origin + "/"});
    return {evaluate, visit, switchContext, expireSession};
}

function totp(key, step) {
    const counter = Buffer.alloc(8);
    counter.writeBigUInt64BE(BigInt(step));
    const hash = createHmac("sha1", key).update(counter).digest();
    return String((hash.readUInt32BE(hash[19] & 15) & 0x7fffffff) % 1000000).padStart(6, "0");
}

function decodeSetupKey(text) {
    const bits = [...text].map(c => "ABCDEFGHIJKLMNOPQRSTUVWXYZ234567".indexOf(c).toString(2).padStart(5, "0"));
    return Buffer.from(bits.join("").match(/.{8}/g).map(b => parseInt(b, 2)));
}

async function test(browser, profile, {team, editors, members, origin, username, password, totpKey, recover, reset, replacement, firefox, signup, fallback, unsupported, mandatory, signupUrl, signupSid}) {
    // Login, add and rename each require their own step.
    let lastStep = -1;
    const nextCode = async () => {
        if (!totpKey) return null;
        const now = Math.floor(Date.now() / 30000);
        const step = Math.max(now, lastStep + 1);
        if (step > now + 1) await delay((step - 1) * 30000 - Date.now() + 300);
        lastStep = step;
        return totp(Buffer.from(totpKey, "base64"), step);
    };
    assert.match(origin, /^https:\/\/localhost(:\d+)?$/);
    const {evaluate, visit, switchContext, expireSession} = firefox
        ? await firefoxPage(profile, origin)
        : await chromePage(browser, origin);
    await visit("/robots.txt");
    const begin = (withHeader) => evaluate(async flag => {
        const headers = {"Content-Type": "application/json"};
        if (flag) headers["X-Zotonic-Passkey"] = "1";
        const response = await fetch("/zotonic-passkey", {
            method: "POST", headers, body: JSON.stringify({cmd: "begin"})
        });
        return response.ok ? (await response.json()).error : response.status;
    }, withHeader);
    assert.equal(await begin(true), 403, "Anonymous registration must fail");
    const auth = cmd => evaluate(async cmd => {
        const response = await fetch("/zotonic-auth", {
            method: "POST", headers: {"Content-Type": "application/json", Accept: "application/json"},
            body: JSON.stringify({cmd})
        });
        const status = await response.json();
        return [status.is_authenticated, status.username, status.options?.auth_service];
    }, cmd);
    const openLogin = async () => {
        // Log out from a static page so the session worker cannot race
        // Page.navigate with its own redirect on logoff.
        await visit("/robots.txt");
        assert.equal((await auth("logoff"))[0], false);
        await visit("/logon?p=%2Flogon%2Fpasskeys");
    };
    const passkeyLogin = async expected => {
        await openLogin();
        for (let i = 0; i < 100; i++) {
            if (await evaluate(() => !!document.querySelector("[data-passkey-submit]"))) break;
            await delay(100);
        }
        // A revoked key still exists on the authenticator. Verify that the
        // server sees and rejects its assertion, then rejects a replay.
        if (!expected) await evaluate(() => {
            const send = window.fetch.bind(window);
            window.fetch = async (url, opts) => {
                const response = await send(url, opts);
                if (typeof url === "string" && url.includes("zotonic-passkey") &&
                        JSON.parse(opts.body).cmd === "login_finish") {
                    const replay = await send(url, opts);
                    window.loginErrors = [(await response.clone().json()).error, (await replay.json()).error];
                }
                return response;
            };
        });
        await evaluate(() => document.querySelector("[data-passkey-submit]").click());
        for (let i = 0; i < 120; i++) {
            await delay(100);
            const state = await evaluate(() => ({
                success: !!document.querySelector("#passkey-manager") && document.readyState === "complete",
                error: document.querySelector('[data-passkey-login] [role="alert"]')?.textContent
            })).catch(() => undefined);
            if (state?.success || state?.error) {
                assert.equal(state.success, expected, state.error || "Unexpected passkey login");
                if (expected) assert.deepEqual(await auth("status"), [true, username, "passkey"]);
                else {
                    assert.deepEqual(await evaluate(() => window.loginErrors), ["failed", "invalid_challenge"]);
                    assert.equal((await auth("status"))[0], false);
                }
                return;
            }
        }
        throw new Error("Passkey login did not complete");
    };
    const change = async (action, label) => {
        const before = await evaluate(() => performance.timeOrigin);
        await evaluate((action, label, password, passcode) => {
            document.querySelector('[data-action="' + action + '"]').click();
            if (label) document.querySelector("#passkey-name").value = label;
            if (password) document.querySelector("#passkey-password").value = password;
            else if (document.querySelector("#passkey-password")) throw new Error("Unexpected password prompt");
            if (passcode) document.querySelector("#passkey-code").value = passcode;
            document.querySelector("#passkey-form").requestSubmit();
        }, action, label, signup ? null : password, await nextCode());
        for (let i = 0; i < 100; i++) {
            await delay(120);
            const status = await evaluate(() => ({
                start: performance.timeOrigin, ready: document.readyState,
                error: document.querySelector("#passkey-error")?.textContent,
                names: [...document.querySelectorAll("#passkey-manager [data-id] h3")].map(h => h.textContent)
            })).catch(() => undefined);
            if (status?.error) throw new Error(action + ": " + status.error + " " + JSON.stringify(await evaluate(() => window.lastCommand)));
            if (status?.ready === "complete" && status.start !== before) {
                assert.deepEqual(status.names, label ? [label] : []);
                return;
            }
        }
        throw new Error(action + " did not complete");
    };
    const ownerId = async () => {
        const owner = await evaluate(async () => {
            const response = await fetch("/zotonic-auth", {
                method: "POST", headers: {"Content-Type": "application/json", Accept: "application/json"},
                body: JSON.stringify({cmd: "status"})
            });
            return (await response.json()).user_id;
        });
        assert.ok(owner > 1);
        return owner;
    };
    const adminLogin = async (remember = false) => {
        assert.equal(await evaluate(async remember => {
            const response = await fetch("/zotonic-auth", {
                method: "POST", headers: {"Content-Type": "application/json", Accept: "application/json"},
                body: JSON.stringify({cmd: "logon", username: "admin", password: "admin", setautologon: remember})
            });
            return (await response.json()).user_id;
        }, remember), 1);
        if (remember) {
            await expireSession();
            assert.equal((await auth("status"))[2], "autologon_cookie");
        }
    };
    const waitFor = async (selector, wired = false) => {
        for (let i = 0; i < 120; i++) {
            // A reload can expose the new button before Zotonic binds its postback.
            if (await evaluate((s, wired) => {
                const element = document.querySelector(s);
                return !!element && (!wired || (document.readyState === "complete"
                    && !!window.jQuery?._data(element, "events")?.click?.length));
            }, selector, wired).catch(() => false)) return;
            await delay(100);
        }
        throw new Error("Missing " + selector);
    };
    const followAccountLink = async selector => {
        await waitFor(selector);
        await visit(await evaluate(s => {
            const link = document.querySelector(s);
            return link.pathname + link.search;
        }, selector));
    };
    const selectAccountTab = async (name, content) => {
        const link = '[data-account-tab="' + name + '"]';
        await waitFor(link);
        const pageState = () => evaluate(() => [performance.timeOrigin, location.href, history.length]);
        const initial = await pageState();
        await evaluate(s => document.querySelector(s).click(), link);
        await waitFor(".tab-pane.active " + content);
        assert.deepEqual(await pageState(), initial);
    };
    const accountSecurity = async user => {
        await visit("/admin/edit/" + user);
        await followAccountLink("[data-account-link]");
        await waitFor("#account-overview");
        await selectAccountTab("sessions", "#active_sessions_rows");
        await waitFor("#known_logons");
        const columns = firefox ? 3 : 4;
        assert.equal(await evaluate(count =>
            [...document.querySelectorAll("#active_sessions tr, #known_logons tr")]
                .every(row => row.cells.length === count), columns), true);
        await selectAccountTab("identities", "#account-identities");
        await selectAccountTab("security", "#account-security");
    };
    const recovery = async recover => {
        const path = "/logon/passkeys/revoke/" + recover;
        if (recover) {
            await visit(path);
            assert.equal(await evaluate(() => !!document.querySelector("#passkey-recovery")), false);
        }
        await visit("/robots.txt");
        const restore = await switchContext(!!reset);
        await visit("/robots.txt");
        let resumeLogin;
        if (reset) {
            // Sign a discoverable login in a separate anonymous session.
            // Hold the response while a third session resets the password.
            await visit("/logon");
            await evaluate(async () => {
                const post = async body => (await fetch("/zotonic-passkey", {
                    method: "POST",
                    headers: {"Content-Type": "application/json", "X-Zotonic-Passkey": "1"},
                    body: JSON.stringify(body)
                })).json();
                const {challenge_id, publicKey} = await post({cmd: "login_begin"});
                const key = await navigator.credentials.get({
                    publicKey: PublicKeyCredential.parseRequestOptionsFromJSON(publicKey)
                });
                window.finishPendingLogin = () => post({cmd: "login_finish", challenge_id, credential: key.toJSON()});
            });
            resumeLogin = await switchContext();
            await visit("/robots.txt");
            const submitReset = () => evaluate(async (username, password, secret) => {
                const response = await fetch("/zotonic-auth", {
                    method: "POST", headers: {"Content-Type": "application/json", Accept: "application/json"},
                    body: JSON.stringify({cmd: "reset", username, password, secret, passcode: ""})
                });
                const status = await response.json();
                return status.error || status.is_authenticated;
            }, username, replacement, reset);
            const attempts = await Promise.all([submitReset(), submitReset()]);
            assert.equal(attempts.filter(result => result === true).length, 1);
            assert.ok(attempts.includes("unknown_code"));
            assert.equal(await submitReset(), "unknown_code");
        } else {
            await adminLogin(!signup);
            await accountSecurity(recover);
            const before = await evaluate(() => performance.timeOrigin);
            const revoke = 'a[href$="' + path + '"]';
            await waitFor(revoke);
            await evaluate(selector => document.querySelector(selector).click(), revoke);
            await waitFor("#passkey-recovery[data-dialog]");
            const revokeWith = password => evaluate(password => {
                const form = document.querySelector("#passkey-recovery");
                document.querySelector("#recovery-password").value = password;
                if (form.checkValidity()) throw new Error("Missing required confirmation");
                document.querySelector("#recovery-confirm").click();
                form.requestSubmit();
            }, password);
            await revokeWith("incorrect");
            await waitFor("#recovery-error:not(:empty)");
            assert.ok(await evaluate(selector => !!document.querySelector(selector), revoke));
            await revokeWith("admin");
            await waitFor("body:not(:has(#passkey-recovery)):not(:has(" + revoke + "))");
            assert.equal(await evaluate(() => performance.timeOrigin), before);
            assert.equal((await auth("status"))[2], signup ? "username_pw" : "autologon_cookie");
        }
        assert.equal((await auth("status"))[0], true);
        if (resumeLogin) {
            await resumeLogin();
            assert.equal(await evaluate(async () => (await window.finishPendingLogin()).error), "invalid_challenge");
            assert.equal((await auth("status"))[0], false, "Pending login survived password recovery");
        }
        await restore();
        assert.equal((await auth("status"))[0], false, "Owner session survived recovery");
    };
    if (signup) {
        const wait = async selector => {
            for (let i = 0; i < 100; i++) {
                if (await evaluate(s => !!document.querySelector(s), selector).catch(() => false)) return;
                await delay(120);
            }
            const details = await evaluate(() => document.body.innerText.replace(/[A-Z2-7]{32}/g, "[redacted]").slice(-400));
            throw new Error("Missing " + selector + " " + details.replaceAll("\n", " "));
        };
        if (signupUrl) {
            await evaluate(sid => {
                document.cookie = "cotonic-sid=" + sid + "; Path=/; Secure; SameSite=Strict";
            }, signupSid);
        }
        await visit(signupUrl || "/signup?p=%2Flogon%2Fpasskeys");
        await wait(signupUrl ? "#signup-go-step1-1" : "#signup-email-input");
        if (unsupported) {
            await evaluate(() => Object.defineProperty(window, "PublicKeyCredential", {value: undefined}) && true);
        }
        const code = once(lines, "line", {signal: AbortSignal.timeout(20000)});
        await evaluate(email => {
            const input = document.querySelector("#signup-email-input");
            if (input) input.value = email;
            document.querySelector("#signup_form").requestSubmit();
        }, username);
        await wait("#signup-code-input");
        await evaluate(value => {
            document.querySelector("#signup-code-input").value = value;
            document.querySelector("#signup_form_step2").requestSubmit();
        }, (await code)[0]);
        await wait(unsupported ? "#signup_form_step3 #password" : "#signup-create-passkey");
        await evaluate(unsupported => {
            const form = document.querySelector("#signup_form_step3");
            const create = form.querySelector("#signup-create-passkey");
            const alternative = form.querySelector("#signup-use-password");
            if (unsupported) {
                if (create || alternative || form.querySelector("#signup-use-passkey")) throw new Error("Unexpected passkey choice");
            } else if (form.elements.password || !create || !alternative ||
                       create.nextElementSibling !== alternative || !alternative.classList.contains("btn-default")) {
                throw new Error("Expected passkey first with a password alternative");
            }
            for (const name of ["name_first", "surprefix", "name_surname"]) {
                const field = form.elements[name];
                if (!field) continue;
                if (create && !(field.compareDocumentPosition(create) & Node.DOCUMENT_POSITION_FOLLOWING)) {
                    throw new Error("Expected name fields before the method choice");
                }
                field.value = name === "surprefix" ? "de" : "Tester";
            }
        }, unsupported);
        const roundTrip = !fallback && !firefox && !mandatory;
        if (!unsupported && (fallback || roundTrip)) {
            await evaluate(() => document.querySelector("#signup-use-password").click());
            await wait("#signup_form_step3 #password");
            if (!fallback) {
                await evaluate(() => {
                    const form = document.querySelector("#signup_form_step3");
                    if (form.elements.name_first.value !== "Tester") throw new Error("Lost first name on password form");
                    form.elements.name_first.value = "Edited";
                    form.querySelector("#signup-use-passkey").click();
                });
                await wait("#signup-create-passkey");
            }
        }
        await evaluate((password, firstName) => {
            const form = document.querySelector("#signup_form_step3");
            if (password && !form.elements.password.required) throw new Error("Password must be required");
            if (password) form.elements.password.value = password;
            else if (form.elements.password) throw new Error("Unexpected password input");
            const expected = {name_first: firstName, surprefix: "de", name_surname: "Tester"};
            for (const [name, value] of Object.entries(expected)) {
                if (form.elements[name]?.value !== value) throw new Error("Lost " + name + " when switching methods");
            }
            if (!form.elements.signup_tos_agree.required) throw new Error("Missing terms");
            form.elements.signup_tos_agree.click();
            if (!password) document.querySelector("#signup-create-passkey").click();
        }, fallback ? password : null, roundTrip ? "Edited" : "Tester");
        if (!fallback) await wait("#signup-passkey-ready:not([hidden])");
        await evaluate(() => document.querySelector("#signup_form_step3").requestSubmit());
        if (mandatory) {
            await wait("[data-passkey-submit]");
            assert.equal((await auth("status"))[0], false);
            await evaluate(() => document.querySelector("[data-passkey-submit]").click());
            await wait("[data-passkey-setup]:not([hidden])");
            assert.equal((await auth("status"))[0], false);
            const setupKey = await evaluate(() => document.querySelector("[data-passkey-setup] code").textContent);
            const value = totp(decodeSetupKey(setupKey), Math.floor(Date.now() / 30000));
            await evaluate(code => {
                document.querySelector("[data-passkey-login] input").value = code;
                document.querySelector("[data-passkey-submit]").click();
            }, value);
            await wait("#passkey-manager");
            assert.deepEqual(await auth("status"), [true, username, "passkey"]);
            return;
        }
        await wait("#passkey-manager");
        if (fallback) {
            assert.deepEqual(await auth("status"), [true, username, "username_pw"]);
            return;
        }
        assert.deepEqual(await auth("status"), [true, username, "signup_passkey"]);
        await passkeyLogin(true);
        await change("rename", "First passkey");
        await assert.rejects(change("remove", null), /Restore a working password/);
        if (!firefox) {
            const owner = await ownerId();
            await recovery(owner);
            await passkeyLogin(false);
        }
        return;
    }
    const login = await evaluate(async (username, password, passcode) => {
        const result = await fetch("/zotonic-auth", {
            method: "POST", headers: {"Content-Type": "application/json", Accept: "application/json"},
            body: JSON.stringify({cmd: "logon", username, password, passcode})
        });
        const status = await result.json();
        return status.is_authenticated || status.error;
    }, username, password, await nextCode());
    assert.equal(login, true, "Sandbox login failed");
    await visit("/logon/sessions");
    assert.ok(await evaluate(() => document.querySelector('a[href*="/logon/passkeys"]') !== null),
        "Missing account settings link");
    await visit("/logon/passkeys");
    assert.ok(await evaluate(() => document.querySelector("#passkey-add:enabled") !== null),
        "Passkey management unavailable");
    assert.equal(await begin(false), 403, "Missing custom header must fail");
    assert.equal(await begin(true), "reauthenticate", "Session alone must not authorize registration");
    // Intercept the real finish response once, then resend that exact request.
    await evaluate(() => {
        const create = navigator.credentials.create.bind(navigator.credentials);
        navigator.credentials.create = async options => {
            try { return await create(options); }
            catch (e) { window.lastCommand = ["create", e.name, e.message]; throw e; }
        };
        const send = window.fetch.bind(window);
        window.fetch = async (url, opts) => {
            const response = await send(url, opts);
            if (typeof url !== "string" || !url.includes("zotonic-passkey")) return response;
            const cmd = JSON.parse(opts.body).cmd;
            window.lastCommand = [cmd, response.status, (await response.clone().json()).error];
            if (cmd === "finish") {
                const replay = await send(url, opts);
                sessionStorage.setItem("replay", (await replay.json()).error);
            }
            return response;
        };
    });
    await change("add", "Browser key");
    assert.equal(await evaluate(() => sessionStorage.getItem("replay")), "invalid_challenge");
    assert.ok(await evaluate(() => {
        const list = document.querySelector("#passkey-manager .list-group");
        return document.querySelector("#passkey-add").getBoundingClientRect().top > list.getBoundingClientRect().bottom;
    }), "Missing spacing above Add a passkey");
    if (!totpKey && !recover && !reset) {
        await visit("/logon/sessions");
        const before = await evaluate(() => {
            document.querySelector('a[href*="/logon/passkeys"]').click();
            return performance.timeOrigin;
        });
        await waitFor("#passkey-dialog #passkey-add:enabled");
        await evaluate(password => {
            document.querySelector('#passkey-dialog [data-action="rename"]').click();
            document.querySelector("#passkey-name").value = "Key <test> & laptop";
            document.querySelector("#passkey-password").value = password;
            document.querySelector("#passkey-manager").dataset.old = "true";
            document.querySelector("#passkey-form").requestSubmit();
        }, password);
        await waitFor("#passkey-dialog #passkey-manager:not([data-old]) #passkey-add:enabled");
        assert.equal(await evaluate(() => performance.timeOrigin), before);
        assert.equal(await evaluate(() => document.querySelector("#passkey-dialog h3").textContent), "Key <test> & laptop");
    } else {
        await change("rename", "Key <test> & laptop");
    }
    if (totpKey) {
        await openLogin();
        await waitFor("#logon_form #username");
        const twoSteps = await evaluate(username => {
            const form = document.querySelector("#logon_form");
            form.elements.username.value = username;
            if (!form.elements.is_username_check) return false;
            form.requestSubmit();
            return true;
        }, username);
        if (twoSteps) await waitFor("#logon_form:not(:has([name=is_username_check])) #password");
        await evaluate(password => {
            const form = document.querySelector("#logon_form");
            form.elements.password.value = password;
            form.requestSubmit();
        }, password);
        await waitFor("[data-second-factor] [data-passkey-submit]");
        assert.equal((await auth("status"))[0], false, "Password alone authenticated");
        assert.ok(await evaluate(() => !!document.querySelector("#logon_form #passcode:required")));
        await evaluate(() => {
            const send = window.fetch.bind(window);
            window.fetch = async (url, opts) => {
                const response = await send(url, opts);
                if (typeof url === "string" && url.includes("zotonic-passkey") &&
                        JSON.parse(opts.body).cmd === "second_options") {
                    const options = (await response.clone().json()).publicKey;
                    sessionStorage.setItem("allowedKeys", options.allowCredentials.length);
                }
                return response;
            };
            document.querySelector("[data-second-factor] [data-passkey-submit]").click();
        });
        await waitFor("#passkey-manager");
        assert.equal(await evaluate(() => sessionStorage.getItem("allowedKeys")), "1");
        assert.deepEqual(await auth("status"), [true, username, "username_pw_passkey"]);
        const owner = await ownerId();
        await visit("/robots.txt");
        const restore = await switchContext();
        await visit("/robots.txt");
        await adminLogin();
        const switchTo = id => evaluate(async id => {
            const response = await fetch("/zotonic-auth", {
                method: "POST", headers: {"Content-Type": "application/json", Accept: "application/json"},
                body: JSON.stringify({cmd: "switch_user", user_id: id})
            });
            const status = await response.json();
            return [status.user_id, status.options?.sudo_user_id, status.options?.auth_service];
        }, id);
        assert.deepEqual(await switchTo(owner), [owner, 1, "sudo"]);
        assert.deepEqual(await switchTo(1), [1, 1, "sudo"]);
        await accountSecurity(owner);
        await waitFor("#auth2fa button");
        await evaluate(() => document.querySelector("#auth2fa button").click());
        await waitFor("[data-auth2fa-remove] input[name=password]:required");
        const submit = password => evaluate(password => {
            const form = document.querySelector("[data-auth2fa-remove]");
            form.elements.password.value = password;
            if (!form.elements.confirm_removal.required) throw new Error("Missing removal confirmation");
            form.elements.confirm_removal.checked = true;
            form.requestSubmit();
        }, password);
        await submit("incorrect");
        await waitFor("[data-auth2fa-remove] .text-danger:not([style*='none'])");
        await submit("admin");
        await waitFor("body:not(:has([data-auth2fa-remove]))");
        await waitFor("#auth2fa:not(:has(button))");
        assert.equal((await auth("status"))[2], "sudo");
        await restore();
        assert.equal((await auth("status"))[0], false, "Owner session survived TOTP reset");
        return;
    }
    await passkeyLogin(true);
    const managedUser = await ownerId();
    if (recover || reset) {
        await recovery(recover);
    } else {
        assert.equal(await evaluate(async user => {
            const response = await fetch("/admin/users/" + user + "/account?tab=identities");
            return (await response.text()).includes('id="account-identities"');
        }, managedUser), false);
        await change("remove", null);
    }
    await passkeyLogin(!!reset);
    if (!recover && !reset) {
        await visit("/robots.txt");
        await adminLogin();
        await accountSecurity(managedUser);
        await waitFor("#account-email .account-primary");
        await evaluate(() => document.querySelector(".account-primary").click());
        await waitFor("#account-email .label-default");
        await waitFor("#account-credentials #auth2fa h4");
        const credentialGap = await evaluate(() => {
            const password = document.querySelector("#account-credentials .account-password");
            const heading = document.querySelector("#account-credentials #auth2fa h4");
            return heading.getBoundingClientRect().top - password.getBoundingClientRect().bottom;
        });
        assert.ok(credentialGap >= 15, "Gap above two-factor heading: " + credentialGap);
        await evaluate(() => document.querySelector(".account-password").click());
        await waitFor("#new_username");
        await evaluate(name => {
            const field = document.querySelector("#new_username");
            field.value = name + "-edited";
            field.dispatchEvent(new Event("change", {bubbles: true}));
            field.form.requestSubmit();
        }, username);
        await waitFor("body:not(:has(#new_username))");
        if (!firefox) {
            await waitFor("#account-services .account-disconnect");
            await evaluate(() => document.querySelector(".account-disconnect").click());
            await waitFor(".confirm + .modal-footer .btn-danger");
            await evaluate(() => document.querySelector(".confirm + .modal-footer .btn-danger").click());
            await waitFor("body:not(:has(.account-disconnect))");
        }
        await followAccountLink('[data-account-tab="overview"]');
        await waitFor("#account-preferences #pref_tz");
        await waitFor('#account-email-overview a[href$="#account-email"]');
        assert.equal(await evaluate(() => {
            const link = document.querySelector('#account-email-overview a[href*="/admin/log/email"]');
            return new URL(link.href).searchParams.get("to");
        }), username + "@example.org");
        await evaluate(() => {
            const form = document.querySelector("#account-preferences");
            form.elements.pref_language.value = "en";
            form.elements.pref_tz.value = "Europe/Amsterdam";
            form.requestSubmit();
        });
        await waitFor(".notice-item-wrapper");
        await followAccountLink('[data-account-tab="identities"]');
        await waitFor('[data-identity-type="test_secret"] .text-muted');
        await waitFor('[data-identity-type="test_secret"] .account-delete-identity', true);
        assert.equal(await evaluate(() => document.body.innerText.includes("private-test-value")), false);
        await evaluate(() => document.querySelector('[data-identity-type="test_secret"] .account-delete-identity').click());
        await waitFor(".confirm + .modal-footer .btn-danger");
        await evaluate(() => document.querySelector(".confirm + .modal-footer .btn-danger").click());
        await waitFor('#account-identities:has(table):not(:has([data-identity-type="test_secret"]))');
        assert.equal(await evaluate(() => !!document.querySelector("#account-access")), false);
        await selectAccountTab("sandbox", "#account-sandbox");
        assert.equal(await evaluate(() => document.querySelector("#account-sandbox").dataset.user), String(managedUser));
        assert.equal(await evaluate(() => !!document.querySelector("#account-access")), false);
        await selectAccountTab("access", "#account-access");
        await evaluate(() => document.querySelector("#account-access").dataset.loaded = "once");
        await selectAccountTab("sandbox", "#account-sandbox");
        await selectAccountTab("access", "#account-access");
        assert.equal(await evaluate(() => document.querySelector("#account-access").dataset.loaded), "once");
        assert.equal(await evaluate(() => !!document.querySelector('[name="group_search"]')), false);
        assert.equal(await evaluate(() => {
            const buttons = [".account-set-groups", ".account-add-collab"].map(s => document.querySelector(s));
            return buttons.every(button => {
                const previous = button.previousElementSibling.getBoundingClientRect();
                return button.getBoundingClientRect().top - previous.bottom >= 15;
            });
        }), true);
        const clickMembership = async selector => {
            await waitFor(selector, true);
            await evaluate(s => document.querySelector(s).click(), selector);
        };
        const searchGroups = async query => {
            await waitFor(".account-collab-search");
            await evaluate(text => {
                const form = document.querySelector(".account-collab-search");
                form.elements.group_search.value = text;
                form.requestSubmit();
            }, query);
        };
        const groupsForm = ".account-groups-form";
        const setGroups = async (before, after) => {
            await clickMembership(".account-set-groups");
            await waitFor(groupsForm + " input[type=checkbox]");
            const checked = await evaluate(selector => Array.from(
                document.querySelectorAll(selector + " input:checked"), input => Number(input.value)
            ), groupsForm);
            assert.deepEqual(checked.sort(), before.sort());
            await evaluate(([selector, ids]) => {
                const form = document.querySelector(selector);
                for (const box of form.querySelectorAll('input[type="checkbox"]')) {
                    box.checked = ids.includes(Number(box.value));
                }
                form.requestSubmit();
            }, [groupsForm, after]);
        };
        await setGroups([], [members, editors]);
        await waitFor(`[data-direct="${members}"]`);
        await setGroups([members, editors], [editors]);
        await waitFor(`[data-inherited="${members}"]`);
        await setGroups([editors], []);
        await waitFor(`[data-automatic="${members}"]`);
        await clickMembership(".account-add-collab");
        await searchGroups("noSuchTeamForAccountTest");
        await waitFor(".account-no-groups");
        await searchGroups("Browser");
        await clickMembership(`[data-join="${team}"] .account-join`);
        await clickMembership(`[data-collab="${team}"][data-role="member"] .account-promote`);
        await clickMembership(`[data-collab="${team}"][data-role="manager"] .account-demote`);
        await clickMembership(`[data-collab="${team}"][data-role="member"] .account-remove`);
        await waitFor("#account-access:not(:has([data-collab])) .account-add-collab");
        await clickMembership(".account-add-collab");
        await waitFor(`[data-join="${team}"]`);
        await followAccountLink('#nav-account a[href$="/users/1/account"]');
        await waitFor("#account-overview");
        await selectAccountTab("identities", "#account-identities");
        await waitFor('[data-identity-type="test_secret"] .account-delete-identity');
        await waitFor('[data-identity-type="username_pw"]');
        assert.equal(await evaluate(() => document.querySelectorAll('[data-identity-type="username_pw"] button').length), 0);
    }
}

const lines = createInterface({input: process.stdin});
const [input] = await once(lines, "line");

const profile = await mkdtemp(join(tmpdir(), "zotonic-passkey-"));
const params = JSON.parse(input);
const firefox = process.env.FIREFOX_BIN || (process.platform === "darwin"
    ? "/Applications/Firefox.app/Contents/MacOS/firefox" : "firefox");
const browser = params.firefox
    ? spawn(firefox, await firefoxArgs(profile), {stdio: "ignore"})
    : spawn(executable, [
    "--headless", "--no-first-run", "--disable-background-networking", "--allow-insecure-localhost",
    "--user-data-dir=" + profile, "--remote-debugging-pipe", "about:blank"
], {stdio: ["ignore", "ignore", "ignore", "pipe", "pipe"]});
try {
    await once(browser, "spawn");
    await test(browser, profile, params);
    console.log("PASS Zotonic passkey registration, replay rejection, rename, login and revocation");
} finally {
    if (browser.pid && browser.exitCode === null && browser.signalCode === null) {
        const exited = once(browser, "exit");
        browser.kill();
        await Promise.race([exited, delay(3000, undefined, {ref: false})]);
        if (browser.signalCode === null && browser.exitCode === null) {
            browser.kill("SIGKILL");
            await exited;
        }
    }
    lines.close();
    process.stdin.unref();
    await rm(profile, {recursive: true, force: true, maxRetries: 3});
}
