// Copyright 2026 Marc Worrell
// SPDX-License-Identifier: Apache-2.0
// Firefox's built-in Marionette server implements the WebDriver WebAuthn commands.
import { strict as assert } from "node:assert";
import { once } from "node:events";
import { readFile, writeFile } from "node:fs/promises";
import { createConnection } from "node:net";
import { join } from "node:path";
import { setTimeout as delay } from "node:timers/promises";

export async function firefoxArgs(profile) {
    await writeFile(join(profile, "user.js"), [
        'user_pref("marionette.port", 0);',
        'user_pref("browser.shell.checkDefaultBrowser", false);',
        // Firefox separately gates WebAuthn on the sandbox's self-signed TLS.
        'user_pref("security.webauthn.allow_with_certificate_override", true);',
        'user_pref("security.webauth.webauthn_enable_softtoken", true);',
        'user_pref("security.webauth.webauthn_enable_usbtoken", false);',
        'user_pref("security.webauthn.enable_macos_passkeys", false);'
    ].join("\n"));
    return ["-headless", "-no-remote", "-profile", profile, "-marionette", "about:blank"];
}

async function connect(profile) {
    for (let i = 0; i < 150; i++) {
        const port = await readFile(join(profile, "MarionetteActivePort"), "utf8").catch(() => "");
        if (Number(port)) {
            const socket = createConnection(Number(port), "127.0.0.1");
            await once(socket, "connect");
            return socket;
        }
        await delay(100);
    }
    throw new Error("Firefox did not start Marionette");
}

// Commands are sequential. Frame lengths count bytes, including non-ASCII labels.
async function* messages(socket) {
    let buf = Buffer.alloc(0);
    for await (const chunk of socket) {
        buf = Buffer.concat([buf, chunk]);
        while (buf.includes(58)) {
            const start = buf.indexOf(58) + 1;
            const end = start + Number(buf.subarray(0, start - 1));
            if (buf.length < end) break;
            yield JSON.parse(buf.subarray(start, end));
            buf = buf.subarray(end);
        }
    }
    throw new Error("Marionette disconnected");
}

export async function firefoxPage(profile, origin) {
    const socket = await connect(profile);
    socket.setTimeout(20000, () => socket.destroy());
    const frames = messages(socket);
    assert.equal((await frames.next()).value.marionetteProtocol, 3);
    let id = 0;
    async function command(name, params = {}) {
        const payload = JSON.stringify([0, ++id, name, params]);
        socket.write(Buffer.byteLength(payload) + ":" + payload);
        const [, seq, error, result] = (await frames.next()).value;
        assert.equal(seq, id);
        if (error) throw new Error(name + " " + error.message);
        return result.value;
    }
    await command("WebDriver:NewSession", {acceptInsecureCerts: true});
    await command("WebAuthn:AddVirtualAuthenticator", {
        protocol: "ctap2", transport: "usb", hasResidentKey: true,
        hasUserVerification: true, isUserConsenting: true, isUserVerified: true
    });
    const evaluate = (fn, ...args) => command("WebDriver:ExecuteScript", {
        script: "return (" + fn + ")(...arguments)", args, sandbox: null
    });
    const visit = async path => {
        await command("WebDriver:Navigate", {url: origin + path});
        assert.equal(await evaluate(() => location.origin), origin);
    };
    return {evaluate, visit};
}
