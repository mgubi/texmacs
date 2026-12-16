// The page of Tau in a browser without a display: what the user does, and
// what is then checked of the page and of the messages it exchanges with
// the core. Run by "make browser-check".
//
//   node misc/tau/test/browser-test.mjs [--dir build-tau/out/web]
//        [--tools build-tau/tools] [--browser <program>] [--only <name>]
//        [--shots <dir>] [--list]
//
// --tools is where puppeteer-core is (npm install puppeteer-core there);
// --browser a Firefox (the default: the one of /Applications or of the
// path) or a Chrome; --only runs the tests whose name contains the text;
// --shots keeps a picture of the page at the end of each test.
//
// Each test opens the page anew. What is not tested here: the clipboard of
// the system, a real dead key or input method (their events are sent),
// the file chooser when the browser does not let it be driven, and what
// needs the network (the Python of the plugin, a server).

import fs from "node:fs";
import net from "node:net";
import os from "node:os";
import path from "node:path";
import { createRequire } from "node:module";
import { fileURLToPath } from "node:url";
import { serve } from "../../wasm/serve.mjs";

const here = path.dirname(fileURLToPath(import.meta.url));
const args = process.argv.slice(2);
const opt = (name, dflt) => { const i = args.indexOf(name); return i >= 0 ? args[i + 1] : dflt; };
const dir = path.resolve(opt("--dir", "build-tau/out/web"));
const tools = path.resolve(opt("--tools", "build-tau/tools"));
const only = opt("--only", "");
const shots = opt("--shots", "");
const mac = process.platform === "darwin";
const MOD = mac ? "Meta" : "Control";

function findBrowser() {
	const given = opt("--browser", "");
	if (given) return given;
	const known = ["/Applications/Firefox.app/Contents/MacOS/firefox", "/usr/bin/firefox", "/snap/bin/firefox",
		"/Applications/Google Chrome.app/Contents/MacOS/Google Chrome", "/usr/bin/google-chrome", "/usr/bin/chromium"];
	return known.find(p => fs.existsSync(p)) || "firefox";
}

let puppeteer;
try { puppeteer = createRequire(path.join(tools, "package.json"))("puppeteer-core"); }
catch (error) {
	console.log(`browser: puppeteer-core is not in ${tools} (npm install puppeteer-core there, or --tools <dir>)`);
	process.exit(2);
}

const sleep = ms => new Promise(r => setTimeout(r, ms));

class Failure extends Error {}
function check(what, ok, got) {
	if (!ok) throw new Failure(what + (got === undefined ? "" : ": " + (typeof got === "string" ? got : JSON.stringify(got))));
}

// What a test does with the page
class Page {
	constructor(page, base) { this.page = page; this.base = base; }

	async open(query = "", width = 1100, height = 760) {
		await this.page.setViewport({ width, height, deviceScaleFactor: 2 });
		// (nothing is kept from a test to the next, unless the test asks: "home")
		const home = /(^|&)home($|&)/.test(query);
		query = query.replace(/(^|&)home($|&)/, "$2");
		// (the interface of TeXmacs, its menu bar and its icon bars, unless
		// the test asks for one: the compact one is the default of the page)
		if (!/(^|&)ui=/.test(query)) query = "ui=classic" + (query ? "&" + query : "");
		await this.page.goto(this.base + "?debug" + (home ? "" : "&nohome") + (query ? "&" + query : ""), { waitUntil: "load" });
		await this.until("the page starts", () => this.page.evaluate(() => !!(window.tau && tau.state.started)), 90000);
		// what goes to the core and what comes from it
		await this.page.evaluate(() => {
			window.sent = []; window.got = [];
			tau.worker.addEventListener("message", e => {
				const m = e.data;
				if (m.t === "pong") return;
				if (m.t === "log") { if (/[Ee]rror/.test(m.text)) window.got.push({ t: "error", text: m.text }); }
				else if (m.t === "paint") window.got.push({ t: "paint", view: m.view, w: m.w, h: m.h, width: m.width, height: m.height });
				else window.got.push({ t: m.t, part: m.part, view: m.view, visible: m.visible, name: m.name, text: m.text, width: m.width, height: m.height });
			});
			tau.worker.postMessage = new Proxy(tau.worker.postMessage, {
				apply(target, self, a) { if (a[0].t !== "ping") window.sent.push(a[0]); return Reflect.apply(target, self, a); }
			});
		});
		await this.until("the bars come", () => this.count("#tau-menu .tau-entry").then(n => n >= 8), 30000);
		await sleep(600);
	}

	// wait until something holds
	async until(what, test, timeout = 8000) {
		const end = Date.now() + timeout;
		for (;;) {
			let r = false;
			try { r = await test(); } catch (error) {}
			if (r) return r;
			if (Date.now() > end) throw new Failure("waited in vain: " + what);
			await sleep(100);
		}
	}

	count(selector) { return this.page.$$eval(selector, l => l.length); }
	sent(t) { return this.page.evaluate(t => window.sent.filter(m => !t || m.t === t), t); }
	got(t) { return this.page.evaluate(t => window.got.filter(m => !t || m.t === t), t); }
	forget() { return this.page.evaluate(() => { window.sent = []; window.got = []; }); }
	scheme(code) { return this.page.evaluate(code => tau.send({ t: "scheme", code }), code); }
	async errors() { return (await this.got("error")).map(m => m.text); }
	// an error of the page which the test makes on purpose (a connection
	// refused): not counted (see the loop of the tests)
	expectPageError(re) { (this.expected ||= []).push(re); }

	// the element among those of a selector whose text starts with one
	async find(selector, text) {
		for (const h of await this.page.$$(selector)) {
			const t = (await h.evaluate(e => e.textContent)).trim();
			if (t.startsWith(text)) return h;
		}
		return null;
	}

	// open a menu of the menu bar and go through its submenus to an entry
	async menu(...names) {
		let top = null;
		await this.until("the menu " + names[0], async () => (top = await this.find("#tau-menu .tau-entry", names[0])));
		await top.click();
		await this.until("the menu " + names[0] + " opens", () => this.count(".tau-popup .tau-entry").then(n => n > 0));
		let entry = null;
		for (const [i, name] of names.slice(1).entries()) {
			await this.until("the entry " + name, async () => {
				const popups = await this.page.$$(".tau-popup");
				const popup = popups[Math.min(i, popups.length - 1)];
				if (!popup) return false;
				for (const h of await popup.$$(".tau-entry")) {
					const t = (await h.evaluate(e => e.textContent)).trim();
					if (t.startsWith(name)) { entry = h; return true; }
				}
				return false;
			});
			await entry.hover();
			if (i < names.length - 2)
				await this.until("the submenu of " + name, () => this.count(".tau-popup").then(n => n > i + 1));
		}
		return entry;
	}
	async choose(...names) { await (await this.menu(...names)).click(); }

	dialogs() {
		return this.page.$$eval(".tau-dialog", l => l.map(d => ({
			title: d.querySelector(".tau-dialog-name").textContent,
			controls: d.querySelectorAll("input, select, button").length,
			unsupported: d.querySelectorAll(".tau-unsupported").length,
			text: d.textContent
		})));
	}
	dialog(title) { return this.until("the dialog " + title, async () => (await this.dialogs()).find(d => d.title.startsWith(title))); }

	// the panel of the files in a mode (browse, open, save), once it shows
	// a folder: the folder, the names in it, the name which is proposed
	filesShown() {
		return this.page.evaluate(() => {
			const b = document.querySelector(".tau-files");
			if (!b || !b.dataset.loaded) return null;
			const name = b.querySelector(".tau-files-foot .tau-files-name"), ask = b.querySelector(".tau-files-ask");
			return { mode: b.dataset.mode, dir: b.dataset.dir, title: b.querySelector(".tau-dialog-name").textContent,
				names: Array.from(b.querySelectorAll(".tau-files-row"), r => r.dataset.name), name: name ? name.value : "",
				place: b.querySelector(".tau-files-place.tau-current").dataset.place,
				asking: ask.style.display === "none" ? "" : ask.textContent,
				tools: b.querySelector(".tau-files-tools").style.display !== "none" };
		});
	}
	filesPanel(mode, test = () => true) {
		return this.until("the panel of the files (" + mode + ")", async () => {
			const f = await this.filesShown();
			return f && f.mode === mode && test(f) ? f : null;
		});
	}
	// a row of the panel: clicked, clicked twice, or one of its actions
	filesRow(name, what = "click") {
		return this.page.evaluate((name, what) => {
			const row = Array.from(document.querySelectorAll(".tau-files-row")).find(r => r.dataset.name === name);
			if (what === "click") row.click();
			else if (what === "dblclick") row.dispatchEvent(new MouseEvent("dblclick", { bubbles: true }));
			else row.querySelector('[data-act="' + what + '"]').click();
		}, name, what);
	}
	// a name, in the field which has the keyboard (the one of the panel, or
	// of a question in it)
	async filesName(name) {
		await this.page.evaluate(() => document.activeElement.select());
		await this.type(name);
	}
	// files which are dropped on the panel
	filesDrop(files) {
		return this.page.evaluate(files => {
			const data = new DataTransfer();
			for (const [name, text] of files) data.items.add(new File([text], name));
			document.querySelector(".tau-files-veil").dispatchEvent(new DragEvent("drop", { dataTransfer: data, bubbles: true, cancelable: true }));
		}, files);
	}

	async click(x, y, options) { await this.page.mouse.click(x, y, options); }
	async type(text) { await this.page.keyboard.type(text); }
	async key(name, ...mods) {
		for (const m of mods) await this.page.keyboard.down(m);
		await this.page.keyboard.press(name);
		for (const m of mods.reverse()) await this.page.keyboard.up(m);
	}
	tabs() {
		return this.page.$$eval(".tau-pane", l => l.map(p => Array.from(p.querySelectorAll(".tau-doc-tab"), t => ({
			name: t.querySelector(".tau-doc-name").textContent, current: t.classList.contains("tau-current")
		}))));
	}
	box(selector) {
		return this.page.$eval(selector, e => { const r = e.getBoundingClientRect(); return { x: r.left, y: r.top, w: r.width, h: r.height, hidden: e.hidden }; });
	}
	extents() { return this.page.evaluate(() => ({ ...tau.active.extents })); }
	// a new document in the first pane, which has the keyboard
	async newDocument() {
		const before = (await this.tabs())[0].length;
		await this.page.click(".tau-doc-button");
		await this.until("a new tab", async () => (await this.tabs())[0].length === before + 1);
		await sleep(300);
	}
}

// ---------------------------------------------------------------------------
// The tests
// ---------------------------------------------------------------------------

const tests = [];
const test = (name, run) => tests.push({ name, run });

test("start", async p => {
	await p.open();
	check("the menu bar", (await p.count("#tau-menu .tau-entry")) >= 8);
	const icons = await p.page.$$eval("#tau-icons-0 img", l => [l.length, l.filter(i => i.naturalWidth > 0).length]);
	check("the icons of the main bar are drawn", icons[0] > 10 && icons[0] === icons[1], icons);
	const column = await p.box("#tau-icons-0"), middle = await p.box("#tau-middle");
	check("the main icons are a column at the left", column.w < 60 && column.h > 400, column);
	check("the views are at its right", middle.x > column.w, middle);
	const tabs = await p.tabs();
	check("one pane with tabs, one of them shown", tabs.length === 1 && tabs[0].filter(t => t.current).length === 1, tabs);
	check("the title of the page", (await p.page.title()).endsWith("– Tau"), await p.page.title());
	check("the keyboard is in the text area of the views", await p.page.evaluate(() => document.activeElement.classList.contains("tau-keyboard")));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
	// the panel of the loading is gone, the icon of Tau is at the top left
	await p.until("the panel of the loading goes", async () => (await p.count(".tau-loading")) === 0);
	const icon = await p.box("#tau-app img");
	check("the icon of Tau at the top left", icon.x < 20 && icon.y < 20 && icon.w > 15, icon);
	await p.page.click("#tau-app");
	await p.until("its menu", async () => (await p.count(".tau-app-menu")) === 1);
	const text = await p.page.$eval(".tau-app-menu", e => e.textContent);
	check("says what Tau is and how to start it again", text.includes("GNU TeXmacs") && text.includes("Start Tau again"), text.slice(0, 120));
	await p.key("Escape");
	await p.until("Escape closes it", async () => (await p.count(".tau-app-menu")) === 0);
});

test("loading", async p => {
	// the panel while Tau loads: watched from the first moment of the page
	await p.page.setViewport({ width: 1100, height: 760, deviceScaleFactor: 2 });
	await p.page.evaluateOnNewDocument(() => {
		window.seenLoading = [];
		const watch = () => {
			const d = document.querySelector(".tau-loading-detail");
			if (d && window.seenLoading[window.seenLoading.length - 1] !== d.textContent) window.seenLoading.push(d.textContent);
			if (!(window.tau && window.tau.state.started)) requestAnimationFrame(watch);
		};
		requestAnimationFrame(watch);
	});
	await p.open();
	const seen = await p.page.evaluate(() => window.seenLoading);
	check("the share which is downloaded was told", seen.some(t => /^Downloading: \d+%/.test(t)), seen);
	check("then that TeXmacs starts", seen.includes("Starting TeXmacs…"), seen);
});

test("typing", async p => {
	await p.open();
	await p.newDocument();
	await p.forget();
	await p.type("Hello, a<b & x>y");
	await p.until("the text is sent", async () => (await p.sent("text")).length === 16);
	check("the text as it was typed", (await p.sent("text")).map(m => m.text).join("") === "Hello, a<b & x>y");
	await p.until("the document is marked as changed", async () => (await p.tabs())[0].some(t => t.current && t.name.endsWith("•")));
	await p.forget();
	await p.key("ArrowLeft", "Shift");
	await p.key("Enter");
	check("the keys by their names", JSON.stringify((await p.sent("key")).map(m => m.key)) === '["S-left","return"]', await p.sent("key"));
	// a dead key, as the browser tells it
	await p.forget();
	await p.page.evaluate(() => {
		const a = document.querySelector(".tau-keyboard");
		a.dispatchEvent(new CompositionEvent("compositionstart", { data: "" }));
		a.dispatchEvent(new CompositionEvent("compositionupdate", { data: "´" }));
		a.value = "é";
		a.dispatchEvent(new CompositionEvent("compositionend", { data: "é" }));
		a.dispatchEvent(new InputEvent("input", { data: "é" }));
	});
	await sleep(300);
	check("the composition is shown, then ended", JSON.stringify((await p.sent("key")).map(m => m.key)) === '["pre-edit:1:´","pre-edit:"]', await p.sent("key"));
	check("what was composed is sent once", JSON.stringify((await p.sent("text")).map(m => m.text)) === '["é"]', await p.sent("text"));
	// a key while nothing has the keyboard goes to the view
	await p.page.evaluate(() => document.activeElement.blur());
	await p.forget();
	await p.type("q");
	await p.until("the key reaches the view", async () => (await p.sent("text")).some(m => m.text === "q"));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("an input method", async p => {
	await p.open();
	await p.newDocument();
	// a word of Japanese, composed in steps, as the browsers tell it: Safari
	// ends the composition, then inserts its text once more (insertText);
	// Chrome says that the text comes from the composition
	const compose = (steps, end, after) => p.page.evaluate((steps, end, after) => {
		const a = document.querySelector(".tau-keyboard");
		a.dispatchEvent(new CompositionEvent("compositionstart", { data: "" }));
		for (const s of steps) {
			a.value = s;
			a.dispatchEvent(new CompositionEvent("compositionupdate", { data: s }));
			a.dispatchEvent(new InputEvent("input", { data: s, inputType: "insertCompositionText", isComposing: true }));
		}
		a.value = end;
		a.dispatchEvent(new CompositionEvent("compositionend", { data: end }));
		a.dispatchEvent(new InputEvent("input", { data: end, inputType: after }));
	}, steps, end, after);
	const line = async () => {
		await p.scheme('(set-message (string-append "LINE[" (tree->string (tree-ref (buffer-tree) 0)) "]") "")');
		const said = await p.until("the core says the line", async () => {
			const t = await p.page.$eval("#tau-footer-left", e => e.textContent);
			return /LINE\[/.test(t) && t;
		});
		await p.scheme('(set-message "" "")');
		await p.until("and forgets it", async () => !/LINE\[/.test(await p.page.$eval("#tau-footer-left", e => e.textContent)));
		return said.replace(/^.*LINE\[/, "").replace(/\].*$/, "");
	};
	await compose(["k", "か", "かn", "かな"], "かな", "insertText");
	await compose(["k", "か", "かn", "かな"], "かな", "insertFromComposition");
	await sleep(300);
	check("each word is inserted once", (await line()) === "かなかな", await line());
	// a composition which a click on another pane interrupts: its preview
	// goes, and what is typed then is for the other pane
	await p.choose("View", "New window");
	await p.until("a second pane", async () => (await p.tabs()).length === 2);
	await p.until("which has the keyboard", () => p.page.evaluate(() => document.querySelectorAll(".tau-pane")[1].classList.contains("tau-active")));
	await p.forget();
	await p.page.evaluate(() => {
		const a = document.querySelector(".tau-keyboard");
		a.dispatchEvent(new CompositionEvent("compositionstart", { data: "" }));
		a.value = "さ";
		a.dispatchEvent(new CompositionEvent("compositionupdate", { data: "さ" }));
	});
	const first = await p.box(".tau-pane .tau-canvas");
	await p.click(first.x + 150, first.y + 150);
	await p.type("x");
	await p.until("the key is sent", async () => (await p.sent("text")).some(m => m.text === "x"));
	const keys = await p.sent("key"), texts = await p.sent("text");
	const shown = keys.find(m => m.key === "pre-edit:1:さ");
	check("the preview was shown in the second pane", !!shown, keys);
	check("and taken away from it", keys.some(m => m.key === "pre-edit:" && m.view === shown.view), keys);
	check("what is typed then goes to the first pane", texts.find(m => m.text === "x").view !== shown.view, texts);
	check("nothing of the composition was inserted", !texts.some(m => m.text.includes("さ")), texts);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("drawing and scrolling", async p => {
	await p.open();
	await p.newDocument();
	await p.type("Some text.");
	await sleep(500);
	// a key draws the part of the view which changes, not all of it
	await p.forget();
	await p.type("x");
	await p.until("the view is drawn again", async () => (await p.got("paint")).length >= 1);
	const paint = (await p.got("paint"))[0];
	check("only a part of the canvas is sent", paint.w * paint.h < 0.25 * paint.width * paint.height, paint);
	// the document is taller than the pane: a bar at the right
	check("a scroll bar at the right", !(await p.box(".tau-scroll-y")).hidden);
	const scroll = () => p.page.evaluate(() => tau.active.scroll.y);
	const thumb = await p.box(".tau-scroll-y .tau-thumb");
	check("the view is at the top", (await scroll()) === 0, await scroll());
	await p.page.mouse.move(thumb.x + thumb.w / 2, thumb.y + thumb.h / 2);
	await p.page.mouse.down();
	await p.page.mouse.move(thumb.x + thumb.w / 2, thumb.y + thumb.h / 2 + 120, { steps: 4 });
	await p.page.mouse.up();
	await p.until("dragging the thumb scrolls the view", async () => (await scroll()) > 200);
	const moved = await p.box(".tau-scroll-y .tau-thumb");
	check("and the thumb follows", moved.y > thumb.y + 60, [thumb, moved]);
	// a click above the thumb goes back by what is seen
	const track = await p.box(".tau-scroll-y");
	const before = await scroll();
	await p.click(track.x + track.w / 2, track.y + 3);
	await p.until("a click above the thumb scrolls back", async () => (await scroll()) < before);
});

test("the GPU renderer of the core", async p => {
	// (a core built with THORVG, misc/tau/Makefile: the renderer of the shell
	// on a WebGL 2 context of the worker, tau_gpu.cpp; others say so)
	await p.open();
	const said = await p.page.evaluate(() => new Promise(res => {
		tau.worker.addEventListener("message", e => { if (e.data.t === "gpu-check") res(e.data.text); });
		tau.worker.postMessage({ t: "gpu-check" });
		setTimeout(() => res("no answer"), 20000);
	}));
	if (said === "not built") return;
	check("a rectangle, a line (ThorVG), a glyph (the atlas) and a moved rectangle are drawn, and read back",
		said === "rect 255,0,0,255; line 0,0,255,255; glyph 0,128,0,255; moved 255,0,255,255; white 255,255,255,255", said);
});

test("the views drawn in the worker", async p => {
	// (?coregl: what changed in a view drawn by the GPU renderer of the core,
	// and given to the page as a bitmap, tau_gpu.cpp; a core without it, or
	// a browser without WebGL 2 in a worker, sends the pixels)
	await p.open("coregl");
	const built = await p.page.evaluate(() => new Promise(res => {
		tau.worker.addEventListener("message", e => { if (e.data.t === "gpu-check") res(e.data.text); });
		tau.worker.postMessage({ t: "gpu-check" });
		setTimeout(() => res("no answer"), 20000);
	}));
	if (built === "not built" || built === "no GPU") return;
	await p.page.evaluate(() => {
		window.bitmaps = 0;
		tau.worker.addEventListener("message", e => { if (e.data.t === "dlist" && e.data.bitmap) window.bitmaps++; });
	});
	await p.newDocument();
	await p.type("Drawn by the core");
	await p.until("the view comes as bitmaps", () => p.page.evaluate(() => window.bitmaps > 0));
	// (the text is on the canvas: dark pixels in its top left part)
	const ink = () => p.page.evaluate(() => {
		let c = document.querySelector(".tau-pane canvas.tau-canvas");
		if (c.classList.contains("tau-canvas-hidden")) c = document.querySelector(".tau-pane canvas.tau-canvas-below");
		// (a canvas of WebGL, gl.mjs, or of 2D when the page has no WebGL)
		const w = Math.min(c.width, 1200), h = Math.min(c.height, 400), g = c.getContext("webgl2");
		let d;
		if (g) { d = new Uint8Array(4 * w * h); g.bindFramebuffer(g.FRAMEBUFFER, null); g.readPixels(0, c.height - h, w, h, g.RGBA, g.UNSIGNED_BYTE, d); }
		else d = c.getContext("2d").getImageData(0, 0, w, h).data;
		let n = 0;
		for (let i = 0; i < d.length; i += 4) if (d[i] + d[i + 1] + d[i + 2] < 200) n++;
		return n;
	});
	// ("Drawn by the core" in 10 pt: some 800 such pixels)
	await p.until("and the text is shown", async () => (await ink()) > 600);
});

test("the views drawn on the canvas of the page", async p => {
	// (?coregl&direct: the views of the panes drawn by the worker on one
	// canvas behind them, given to it; the views of the dialogs are pixels,
	// drawn by the page)
	await p.open("coregl&direct");
	const built = await p.page.evaluate(() => new Promise(res => {
		tau.worker.addEventListener("message", e => { if (e.data.t === "gpu-check") res(e.data.text); });
		tau.worker.postMessage({ t: "gpu-check" });
		setTimeout(() => res("no answer"), 20000);
	}));
	if (built === "not built" || built === "no GPU") return;
	// (another document in the pane: another view, which the worker draws)
	await p.newDocument();
	await p.type("Drawn by the core");
	// (what that canvas shows where a pane is, read through a 2D canvas:
	// the page cannot draw on it, nor read it otherwise)
	const ink = k => p.page.evaluate(k => {
		const all = document.querySelector(".tau-canvas-all"), c = document.querySelectorAll(".tau-pane canvas.tau-canvas")[k];
		const density = window.devicePixelRatio || 1, a = all.getBoundingClientRect(), r = c.getBoundingClientRect();
		const x0 = Math.round((r.left - a.left) * density), y0 = Math.round((r.top - a.top) * density);
		const w = Math.min(Math.round(r.width * density), 1200), h = Math.min(Math.round(r.height * density), 400);
		const o = document.createElement("canvas");
		o.width = w; o.height = h;
		const x = o.getContext("2d");
		x.drawImage(all, x0, y0, w, h, 0, 0, w, h);
		const d = x.getImageData(0, 0, w, h).data;
		let n = 0;
		for (let i = 0; i < d.length; i += 4) if (d[i + 3] > 0 && d[i] + d[i + 1] + d[i + 2] < 200) n++;
		return n;
	}, k);
	await p.until("the text is shown", async () => (await ink(0)) > 600);
	// a second pane, which takes the keyboard: both drawn
	await p.choose("View", "New window");
	await p.until("a second pane", async () => (await p.tabs()).length === 2);
	await p.until("which has the keyboard", () => p.page.evaluate(() => document.querySelectorAll(".tau-pane")[1].classList.contains("tau-active")));
	await sleep(1000);
	const before = await ink(1);
	await p.type("And in the other pane");
	await p.until("its text is shown", async () => (await ink(1)) > before + 600);
	check("the first one still", (await ink(0)) > 600);
	await p.choose("Format", "Font");
	await p.dialog("Font selector");
	await p.until("and the sample of the dialog", () => p.page.evaluate(() => {
		const c = document.querySelector(".tau-dialog canvas.tau-embedded");
		if (!c || c.width < 100) return false;
		const data = c.getContext("2d").getImageData(0, 0, c.width, Math.min(c.height, 200)).data;
		let dark = 0;
		for (let i = 0; i < data.length; i += 4) if (data[i + 3] > 200 && data[i] < 100) dark++;
		return dark > 50;
	}), 15000);
});

test("paste from the menu", async p => {
	await p.open();
	await p.newDocument();
	await p.type("word");
	await p.key("ArrowLeft", "Shift"); await p.key("ArrowLeft", "Shift");
	await p.forget();
	await p.key("c", MOD);
	await p.until("what is copied is given to the page", async () => (await p.got("clipboard")).some(m => m.text === "rd"));
	await p.key("End");
	await p.forget();
	await p.choose("Edit", "Paste");
	await p.until("the page is asked for its clipboard", async () => (await p.got("paste-request")).length === 1);
	await p.until("and answers", async () => (await p.sent("paste")).length === 1);
	await p.until("the document changes", async () => (await p.got("paint")).length >= 1);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("zoom keys", async p => {
	await p.open();
	await p.click(600, 500);
	const h0 = (await p.extents()).height;
	await p.forget();
	await p.key("=", MOD, "Shift");
	await p.until("the document is larger", async () => (await p.extents()).height > h0 * 1.1);
	const zoomIn = (await p.sent("key")).map(m => m.key);
	check("the key is " + (mac ? "M-+" : "C-+"), zoomIn.length === 1 && zoomIn[0] === (mac ? "M-+" : "C-+"), zoomIn);
	await p.key("-", MOD);
	await p.until("the document is as before", async () => Math.abs((await p.extents()).height - h0) < 3);
	check("the page itself was not zoomed", (await p.page.evaluate(() => window.devicePixelRatio)) === 2);
});

test("menus", async p => {
	await p.open();
	await p.click(600, 500);
	const entry = await p.menu("Insert", "Mathematics", "Inline formula");
	check("three menus are open", (await p.count(".tau-popup")) >= 2);
	await p.forget();
	await entry.click();
	await p.until("the menus close", async () => (await p.count(".tau-popup")) === 0);
	check("the action was asked for", (await p.sent("invoke")).length === 1);
	const footer = () => p.page.$eval("#tau-footer", e => e.textContent);
	try { await p.until("the footer tells the formula", async () => /math/.test(await footer()), 20000); }
	catch (error) { check("the footer tells the formula", false, await footer()); }
	// the context menu, where the pointer is
	await p.click(700, 420, { button: "right" });
	await p.until("the context menu", async () => (await p.count(".tau-popup")) === 1);
	const at = await p.box(".tau-popup");
	check("it is under the pointer", Math.abs(at.x - 700) < 30 && Math.abs(at.y - 420) < 30, at);
	await p.key("Escape");
	await p.until("Escape closes it", async () => (await p.count(".tau-popup")) === 0);
});

test("menus from the keyboard", async p => {
	await p.open();
	await p.click(600, 500);
	const focused = () => p.page.evaluate(() => { const e = document.activeElement; return e && e.closest(".tau-popup") ? e.textContent.trim() : ""; });
	const top = await p.until("the menu Insert", () => p.find("#tau-menu .tau-entry", "Insert"));
	await top.click();
	await p.until("it opens", () => p.count(".tau-popup .tau-entry").then(n => n > 0));
	await p.key("ArrowDown");
	const first = await p.until("the first entry takes the keyboard", focused);
	await p.key("ArrowDown");
	check("the next one then", (await focused()) && (await focused()) !== first, await focused());
	await p.key("End");
	await p.key("ArrowDown");
	check("after the last, the first again", (await focused()) === first, await focused());
	// down to a submenu, which right opens and left closes
	for (let i = 0; i < 40 && !(await focused()).startsWith("Mathematics"); i++) await p.key("ArrowDown");
	check("the submenu is reached", (await focused()).startsWith("Mathematics"), await focused());
	await p.key("ArrowRight");
	await p.until("right opens it, with the keyboard in it", async () => (await p.count(".tau-popup")) === 2 &&
		await p.page.evaluate(() => document.querySelectorAll(".tau-popup")[1].contains(document.activeElement)));
	await p.key("ArrowLeft");
	await p.until("left closes it", async () => (await p.count(".tau-popup")) === 1);
	check("the keyboard is back on its entry", (await focused()).startsWith("Mathematics"), await focused());
	// on an entry which is no submenu, right goes to the next menu of the bar
	await p.key("Escape");
	await p.until("Escape closes the menus", async () => (await p.count(".tau-popup")) === 0);
	const edit = await p.find("#tau-menu .tau-entry", "Edit");
	await edit.click();
	await p.until("the menu Edit opens", () => p.count(".tau-popup .tau-entry").then(n => n > 0));
	await p.key("ArrowDown");
	await p.until("its first entry takes the keyboard", focused);
	check("which is no submenu", !(await p.page.evaluate(() => !!document.activeElement.closest(".tau-submenu"))));
	const label = () => p.page.evaluate(() => { const e = document.querySelector("#tau-menu .tau-open"); return e ? e.textContent.trim() : ""; });
	await p.key("ArrowRight");
	await p.until("right opens the next menu", async () => (await label()) !== "Edit" && (await label()) !== "" && (await focused()) !== "");
	await p.key("ArrowLeft");
	await p.until("left the one before", async () => (await label()) === "Edit");
	await p.key("Escape");
	await p.until("Escape closes it", async () => (await p.count(".tau-popup")) === 0);
	check("nothing was typed into the document", !(await p.tabs())[0].some(t => t.current && t.name.endsWith("•")));
});

test("colours and palettes", async p => {
	await p.open();
	await p.newDocument();
	await p.type("colour");
	await p.key("ArrowLeft", "Shift"); await p.key("ArrowLeft", "Shift");
	await p.menu("Format", "Color");
	const swatches = () => p.page.$$eval(".tau-popup .tau-tile .tau-color", l => l.map(e => getComputedStyle(e).backgroundColor));
	await p.until("the grid of colours", async () => (await swatches()).length >= 16);
	const classical = await swatches();
	check("the colours are drawn", new Set(classical).size > 8 && !classical.includes("rgba(0, 0, 0, 0)"), classical.slice(0, 6));
	// the palette is chosen in the menu, which stays open and changes
	const sets = await p.page.$$eval(".tau-popup select option", l => l.map(o => o.value));
	check("the sets of colours to choose from", sets.includes("Classical") && sets.includes("Nordic"), sets);
	await p.forget();
	await p.page.evaluate(() => {
		const select = document.querySelector(".tau-popup select");
		select.value = "Nordic";
		select.dispatchEvent(new Event("change", { bubbles: true }));
	});
	await p.until("the grid is described again", async () => (await p.got("refresh")).length >= 1);
	await p.until("with the groups of the palette", () => p.page.$$eval(".tau-popup .tau-group", l => l.map(e => e.textContent).join(",").includes("Accents")));
	const nordic = await swatches();
	check("and other colours", nordic.length >= 16 && nordic.join() !== classical.join(), nordic.slice(0, 6));
	check("the menu is still open", (await p.count(".tau-popup")) >= 2);
	// a colour is chosen
	await p.forget();
	await (await p.page.$$(".tau-popup .tau-tile .tau-entry"))[10].click();
	await p.until("the colour is applied", async () => (await p.sent("invoke")).length === 1 && (await p.count(".tau-popup")) === 0);
	// (the next tests start from the standard grid)
	await p.scheme('(set-typographic-palette-set "Classical")');
	await sleep(300);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("question", async p => {
	await p.open();
	await p.click(600, 500);
	await p.choose("Format", "Whitespace", "Rigid");
	const d = await p.dialog("Enter data");
	check("an input, Cancel and Ok", d.controls === 4, d);
	await p.type("3em");
	await p.key("Enter");
	await p.until("the dialog goes", async () => (await p.dialogs()).length === 0);
	check("the keyboard is back in the view", await p.page.evaluate(() => document.activeElement.classList.contains("tau-keyboard")));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("preferences", async p => {
	await p.open();
	await p.choose("Edit", "Preferences");
	const d = await p.dialog("User preferences");
	check("its controls are all shown", d.controls > 50 && d.unsupported === 0, d);
	check("its tabs", (await p.count(".tau-dialog .tau-tab")) >= 6);
	const pick = (label, value) => p.page.evaluate((label, value) => {
		const cell = Array.from(document.querySelectorAll(".tau-aligned-left")).find(e => e.textContent.includes(label));
		const select = cell && cell.nextElementSibling.querySelector("select");
		if (!select) return null;
		const before = select.value;
		if (value !== null) { select.value = value; select.dispatchEvent(new Event("change", { bubbles: true })); }
		return before;
	}, label, value);
	check("the detailed menus at first", (await pick("Details in menus", "Simplified menus")) === "Detailed menus");
	await p.until("the answer goes to the core", async () => (await p.sent("answer")).length === 1);
	await sleep(600);
	await p.page.click(".tau-dialog-close");
	await p.until("the dialog goes", async () => (await p.dialogs()).length === 0);
	await p.choose("Edit", "Preferences");
	await p.dialog("User preferences");
	check("the preference was kept", (await pick("Details in menus", "Detailed menus")) === "Simplified menus");
	await sleep(600);
});

test("view in a dialog", async p => {
	await p.open();
	await p.click(600, 500);
	await p.choose("Format", "Font");
	const d = await p.dialog("Font selector");
	check("nothing which is not shown", d.unsupported === 0, d);
	await p.until("the sample is drawn", () => p.page.evaluate(() => {
		const c = document.querySelector(".tau-dialog canvas.tau-embedded");
		if (!c || c.width < 100) return false;
		const data = c.getContext("2d").getImageData(0, 0, c.width, Math.min(c.height, 200)).data;
		let dark = 0;
		for (let i = 0; i < data.length; i += 4) if (data[i + 3] > 200 && data[i] < 100) dark++;
		return dark > 50;
	}), 15000);
	await p.forget();
	await p.page.evaluate(() => {
		const select = document.querySelector(".tau-dialog .tau-choice"), o = select.options[3];
		select.value = o.value;
		select.dispatchEvent(new Event("change", { bubbles: true }));
	});
	await p.until("its parts are described again", async () => (await p.got("refresh")).length >= 1);
});

test("editing in a dialog", async p => {
	await p.open();
	await p.click(600, 500);
	await p.choose("Tools", "Macros", "Edit macros");
	await p.dialog("Macros editor");
	const field = await p.until("the field which is edited", () => p.page.$(".tau-dialog canvas.tau-editable"));
	const pane = await p.page.evaluate(() => tau.active.view);
	await field.click();
	await p.forget();
	await p.type("abc");
	await p.until("the text goes to the view of the field", async () => (await p.sent("text")).length === 3);
	const views = new Set((await p.sent("text")).map(m => m.view));
	check("which is not the view of the pane", views.size === 1 && !views.has(pane), [...views]);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("search bar", async p => {
	await p.open();
	await p.click(600, 500);
	await p.choose("Edit", "Search");
	await p.until("the bar under the views", async () => !(await p.box("#tau-bottom-0")).hidden);
	const input = await p.until("its field", () => p.page.$("#tau-bottom-0 input"));
	await input.click();
	await p.type("website");
	check("the field keeps the keyboard and the text", (await p.page.evaluate(() => document.activeElement.value)) === "website");
	check("each key was told to the core", (await p.sent("answer")).length >= 7);
	await p.key("Escape");
	await p.until("Escape closes the bar", async () => (await p.box("#tau-bottom-0")).hidden);
});

test("tabs and files", async p => {
	await p.open();
	await p.newDocument();
	const n = (await p.tabs())[0].length;
	// (a new document which is exported is not proposed as a document of TeXmacs)
	await p.choose("File", "Export", "Pdf");
	const first = await p.filesPanel("save");
	check("a name with the suffix of the format for a new document", first.name === "untitled.pdf", first);
	await p.key("Escape");
	await p.until("the panel is given up", async () => (await p.count(".tau-files")) === 0);
	// a file of the user, dropped on the view
	await p.page.evaluate(() => {
		const text = "<TeXmacs|2.1.5>\n\n<style|generic>\n\n<\\body>\n  A file of the user.\n</body>\n";
		const data = new DataTransfer();
		data.items.add(new File([text], "mine.tm"));
		document.querySelector(".tau-canvas").dispatchEvent(new DragEvent("drop", { dataTransfer: data, bubbles: true, cancelable: true }));
	});
	await p.until("the file is a tab, and shown", async () => (await p.tabs())[0].some(t => t.current && t.name === "mine.tm"));
	check("one tab more", (await p.tabs())[0].length === n + 1);
	check("the title of the page", (await p.page.title()) === "mine.tm – Tau");
	// changed, then saved: it is kept, and given to the user when asked
	await p.type("Edited. ");
	await p.until("it is marked as changed", async () => (await p.tabs())[0].some(t => t.current && t.name === "mine.tm •"));
	await p.forget();
	await p.key("s", MOD);
	await p.until("it is not marked any more", async () => (await p.tabs())[0].some(t => t.current && t.name === "mine.tm"));
	check("saving does not give the file to the user", (await p.got("download")).length === 0);
	await p.choose("File", "Download");
	await p.until("it is given when asked for", async () => (await p.got("download")).some(m => m.name === "mine.tm"));
	// save under a name: the panel of the files, in the folder of the
	// document and with its name
	await p.type("More. ");
	await p.choose("File", "Save as");
	let f = await p.filesPanel("save");
	check("the folder and the name of the document", f.dir === "/home/tau/Documents" && f.name === "mine.tm" && f.names.includes("mine.tm"), f);
	await p.forget();
	await p.filesName("other.tm");
	await p.key("Enter");
	await p.until("the document has the new name, and is not marked as changed", async () => (await p.tabs())[0].some(t => t.current && t.name === "other.tm"));
	check("the panel is gone", (await p.count(".tau-files")) === 0);
	// a name which is taken: asked first
	await p.choose("File", "Save as");
	await p.filesPanel("save");
	await p.filesRow("mine.tm");
	f = await p.filesPanel("save", f => f.name === "mine.tm");
	await p.key("Enter");
	f = await p.filesPanel("save", f => f.asking.includes("Replace mine.tm"));
	await p.key("Escape");
	await p.filesPanel("save", f => !f.asking);
	await p.key("Escape");
	await p.until("the panel is given up", async () => (await p.count(".tau-files")) === 0);
	check("the document keeps its name", (await p.tabs())[0].some(t => t.current && t.name === "other.tm"));
	// load: the documents which are kept are offered
	await p.choose("File", "Load");
	f = await p.filesPanel("open");
	check("the two documents which were saved", f.names.includes("mine.tm") && f.names.includes("other.tm"), f);
	await p.filesRow("mine.tm", "dblclick");
	await p.until("the one which is chosen is shown", async () => (await p.tabs())[0].some(t => t.current && t.name === "mine.tm"));
	// exported: the file is for the computer
	await p.forget();
	await p.choose("File", "Export", "Pdf");
	f = await p.filesPanel("save");
	check("the name with the suffix of the format", f.name === "mine.pdf", f);
	await p.key("Enter");
	await p.until("the PDF is given to the user", async () => (await p.got("download")).some(m => m.name === "mine.pdf"), 30000);
	// the first tab again
	await p.page.click(".tau-doc-tab");
	await p.until("the first tab is shown", async () => (await p.tabs())[0][0].current);
	// closing a document which was changed asks
	await p.page.$$eval(".tau-doc-tab", l => l[l.length - 1].click());
	await p.until("the last tab is shown", async () => { const t = (await p.tabs())[0]; return t[t.length - 1].current; });
	await p.type("x");
	await p.until("it is marked as changed", async () => (await p.tabs())[0].some(t => t.current && t.name.endsWith("•")));
	const before = (await p.tabs())[0].length;
	await p.page.$$eval(".tau-doc-tab.tau-current .tau-doc-close", l => l[0].click());
	await p.dialog("Question");
	await (await p.find(".tau-dialog .tau-button", "yes")).click();
	await p.until("the tab goes", async () => (await p.tabs())[0].length === before - 1);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("files in the browser", async p => {
	await p.open();
	await p.newDocument();
	const n = (await p.tabs())[0].length;
	await p.choose("File", "Files in this browser");
	let f = await p.filesPanel("browse");
	check("the documents of the user, none yet", f.dir === "/home/tau/Documents" && f.names.length === 0 && f.place === "files", f);
	// what is typed while the panel is there is not for the document
	await p.forget();
	await p.type("zz");
	await sleep(300);
	check("the keys stay in the panel", (await p.sent("key")).length === 0 && (await p.sent("text")).length === 0, await p.sent());
	// a folder, with files which are dropped in it
	await (await p.find(".tau-files-tools .tau-button", "New folder")).click();
	await p.filesPanel("browse", f => f.asking.startsWith("New folder"));
	await p.filesName("proj");
	await p.key("Enter");
	await p.filesPanel("browse", f => f.names.includes("proj") && !f.asking);
	await p.filesRow("proj");
	await p.filesPanel("browse", f => f.dir === "/home/tau/Documents/proj");
	const doc = "<TeXmacs|2.1.5>\n\n<style|generic>\n\n<\\body>\n  A document of a project.\n</body>\n";
	await p.filesDrop([["a.tm", doc], ["pic.svg", "<svg xmlns='http://www.w3.org/2000/svg' width='4' height='4'/>"]]);
	f = await p.filesPanel("browse", f => f.names.length === 2);
	check("the files which were dropped", f.names.join() === "a.tm,pic.svg", f);
	// what comes with a name which is taken is asked about: kept besides, or written over
	await p.filesDrop([["pic.svg", "<svg xmlns='http://www.w3.org/2000/svg' width='8' height='8'/>"]]);
	f = await p.filesPanel("browse", f => f.asking.startsWith("pic.svg exists already"));
	check("nothing is written before the answer", f.names.length === 2, f);
	// (the question is about this folder: going elsewhere gives it up)
	await p.page.click(".tau-files-crumbs a:nth-of-type(2)");
	await p.filesPanel("browse", f => f.dir === "/home/tau/Documents" && !f.asking);
	await p.filesRow("proj");
	f = await p.filesPanel("browse", f => f.dir === "/home/tau/Documents/proj");
	check("given up: nothing was written", f.names.join() === "a.tm,pic.svg", f);
	await p.filesDrop([["pic.svg", "<svg xmlns='http://www.w3.org/2000/svg' width='8' height='8'/>"]]);
	await p.filesPanel("browse", f => f.asking.startsWith("pic.svg exists already"));
	await p.page.click('.tau-files-ask [data-what="other"]');
	await p.filesPanel("browse", f => !f.asking && f.names.join() === "a.tm,pic 2.svg,pic.svg");
	await p.filesDrop([["pic 2.svg", "<svg xmlns='http://www.w3.org/2000/svg' width='9' height='9'><script>window.opener.hacked = true</script></svg>"]]);
	await p.filesPanel("browse", f => f.asking.startsWith("pic 2.svg exists already"));
	await p.page.click(".tau-files-ask .tau-files-yes");
	await p.filesPanel("browse", f => !f.asking && f.names.length === 3);
	// an image is shown as a picture in a tab of the browser: its scripts do not run
	// (Chrome tells other targets first: the tab is the next new page)
	const before = new Set(await browser.targets());
	const shown = browser.waitForTarget(t => t.type() === "page" && !before.has(t)).then(t => t.page());
	await p.filesRow("pic 2.svg", "open");
	const tab = await shown;
	await p.until("the picture is in the tab", () => tab.evaluate(() => { const i = document.querySelector("img"); return !!i && i.complete && i.naturalWidth === 9; }));
	// (a page of the picture, made by the page: not the file, whose scripts
	// would run)
	check("the tab is not the file", (await tab.evaluate(() => document.contentType)) === "text/html" && !(await p.page.evaluate(() => window.hacked)));
	await tab.close();
	await p.page.bringToFront();
	await p.filesRow("pic 2.svg", "delete");
	await p.filesPanel("browse", f => f.asking.startsWith("Delete pic 2.svg"));
	await p.page.click(".tau-files-ask .tau-files-yes");
	await p.filesPanel("browse", f => !f.asking && f.names.join() === "a.tm,pic.svg");
	// renamed, copied to the computer (a folder as a zip)
	await p.filesRow("a.tm", "rename");
	await p.filesPanel("browse", f => f.asking.startsWith("Rename a.tm"));
	await p.filesName("b.tm");
	await p.key("Enter");
	await p.filesPanel("browse", f => f.names.join() === "b.tm,pic.svg");
	await p.filesRow("b.tm", "save copy");
	await p.until("the file is given to the user", () => p.page.evaluate(() => tau.state.downloads.some(d => d.name === "b.tm" && d.size > 50)));
	await p.page.click(".tau-files-crumbs a:nth-of-type(2)");
	await p.filesPanel("browse", f => f.dir === "/home/tau/Documents");
	await p.filesRow("proj", "save copy");
	await p.until("the folder is given as a zip", () => p.page.evaluate(() => tau.state.downloads.some(d => d.name === "proj.zip" && d.size > 100)));
	// a zip, there and back; a backup has the files
	const back = await p.page.evaluate(async () => {
		const enc = new TextEncoder(), text = "The quick brown fox. ".repeat(40);
		const blob = await tau.files.zip([{ rel: "d/one.txt", bytes: enc.encode(text), time: Date.UTC(2026, 0, 2, 3, 4, 6) }, { rel: "two", bytes: enc.encode("2") }]);
		const l = await tau.files.unzip(new Uint8Array(await blob.arrayBuffer()));
		// (a zip with its folders; one whose bytes changed; one of more files than the end record of a zip counts)
		const bytes = async files => new Uint8Array(await (await tau.files.zip(files)).arrayBuffer());
		const withDir = await tau.files.unzip(await bytes([{ rel: "empty/", bytes: new Uint8Array(0) }, { rel: "f", bytes: enc.encode("f") }]), true);
		const hurt = await bytes([{ rel: "x.txt", bytes: enc.encode("unchanged") }]);
		hurt[30 + 5 + 2] ^= 1;
		let damaged = "";
		try { await tau.files.unzip(hurt); } catch (error) { damaged = error.message; }
		const many = [];
		for (let i = 0; i < 66000; i++) many.push({ rel: "m/" + i, bytes: new Uint8Array(0) });
		const all = (await tau.files.unzip(await bytes(many))).length;
		await tau.fs("mkdir", { path: "/home/tau/Documents/nothing-in-it" });
		const b = await tau.files.makeBackup();
		await tau.fs("remove", { path: "/home/tau/Documents/nothing-in-it" });
		const r = await tau.files.readBackup(new Uint8Array(await b.blob.arrayBuffer()));
		return { names: l.map(e => e.rel).join(), same: new TextDecoder().decode(l[0].bytes) === text, small: blob.size < text.length,
			backup: r.entries.map(e => e.rel), application: r.note.application, missing: r.missing,
			emptyDir: r.entries.some(e => e.rel === "Documents/nothing-in-it" && e.dir),
			dirs: withDir.map(e => e.rel + (e.dir ? "/" : "")).join(), damaged, all };
	});
	check("a zip keeps its folders", back.dirs === "empty/,f", back.dirs);
	check("a zip whose bytes changed is refused", back.damaged.includes("damaged"), back.damaged);
	check("a zip of very many files", back.all === 66000, back.all);
	check("the backup has the folders which are empty, and all its files", back.emptyDir && back.missing === 0, back);
	check("a zip is read back", back.names === "d/one.txt,two" && back.same && back.small, back);
	check("the backup has the files of the user", back.backup.includes("Documents/proj/b.tm") && back.application === "Tau", back);
	// what is not a backup is refused, and a backup cannot write outside the home directory
	const bad = await p.page.evaluate(async () => {
		const enc = new TextEncoder(), bytes = async files => new Uint8Array(await (await tau.files.zip(files)).arrayBuffer());
		let refused = "";
		try { await tau.files.readBackup(await bytes([{ rel: "home/Documents/x.tm", bytes: enc.encode("x") }])); } catch (error) { refused = error.message; }
		const note = { rel: "tau-backup.json", bytes: enc.encode(JSON.stringify({ format: 1, application: "Tau" })) };
		const r = await tau.files.readBackup(await bytes([note, { rel: "home/../../etc/x", bytes: enc.encode("x") }, { rel: "home/Documents/ok.tm", bytes: enc.encode("x") }, { rel: "elsewhere/y", bytes: enc.encode("y") }]));
		const note3 = { rel: "tau-backup.json", bytes: enc.encode(JSON.stringify({ format: 1, application: "Tau", files: 3 })) };
		const part = await tau.files.readBackup(await bytes([note3, { rel: "home/Documents/ok.tm", bytes: enc.encode("x") }]));
		return { refused, kept: r.entries.map(e => e.rel).join(), missing: part.missing };
	});
	check("a backup which lost files says so", bad.missing === 2, bad);
	check("a zip which is not a backup is refused", bad.refused.includes("not a backup"), bad);
	check("only the paths inside the home directory are restored", bad.kept === "Documents/ok.tm", bad);
	// (a page which does not keep its files does not restore)
	const no = await p.page.evaluate(() => tau.files.makeBackup().then(async b => {
		const r = await tau.files.readBackup(new Uint8Array(await b.blob.arrayBuffer()));
		const files = r.entries.map(e => ({ rel: e.rel, bytes: e.bytes.slice().buffer, time: e.time }));
		return new Promise(resolve => {
			const id = 987654, on = e => { if (e.data.t === "fs" && e.data.id === id) { tau.worker.removeEventListener("message", on); resolve(e.data.error || "restored"); } };
			tau.worker.addEventListener("message", on);
			tau.worker.postMessage({ t: "fs", id, op: "restore", files });
		});
	}));
	check("no restore in a page which keeps nothing", no.includes("does not keep the files"), no);
	// a zip which is added is unpacked
	await p.page.evaluate(async () => {
		const blob = await tau.files.zip([{ rel: "notes/x.txt", bytes: new TextEncoder().encode("x") }]);
		const data = new DataTransfer();
		data.items.add(new File([blob], "notes.zip"));
		const input = document.querySelector('.tau-files input[data-what="zip"]');
		input.files = data.files;
		input.dispatchEvent(new Event("change", { bubbles: true }));
	});
	await p.filesPanel("browse", f => f.names.includes("notes"));
	// deleted, after a question
	await p.filesRow("notes", "delete");
	await p.filesPanel("browse", f => f.asking.startsWith("Delete notes and everything in it"));
	await p.page.click(".tau-files-ask .tau-files-yes");
	await p.filesPanel("browse", f => !f.asking && f.names.join() === "proj");
	// the files of TeXmacs: shown, not changed; one is copied to the
	// TeXmacs folder of the user
	await p.page.click('.tau-files-place[data-place="sys"]');
	f = await p.filesPanel("browse", f => f.dir === "/texmacs");
	check("the files of TeXmacs", f.names.includes("styles") && f.names.includes("LICENSE") && !f.tools, f);
	await p.filesRow("LICENSE", "customize");
	await p.until("it is copied", () => p.count(".tau-toast").then(n => n > 0));
	await p.page.click('.tau-files-place[data-place="tm"]');
	f = await p.filesPanel("browse", f => f.dir === "/home/tau/.TeXmacs");
	check("the copy in the TeXmacs folder of the user", f.names.includes("LICENSE") && f.tools, f);
	// a folder of TeXmacs is copied into the one of the user: what the user has there stays
	const merged = await p.page.evaluate(async () => {
		const mine = "/home/tau/.TeXmacs/progs/kernel/boot/mine.scm";
		await tau.fs("write", { files: [{ path: mine, bytes: new TextEncoder().encode(";; mine").buffer, time: 0 }] });
		await tau.fs("copy", { from: "/texmacs/progs/kernel/boot", to: "/home/tau/.TeXmacs/progs/kernel/boot" });
		const names = (await tau.fs("list", { dir: "/home/tau/.TeXmacs/progs/kernel/boot" })).entries.map(e => e.name);
		let refused = "";
		try { await tau.fs("copy", { from: "/texmacs/progs/kernel", to: "/home/tau/.TeXmacs/LICENSE" }); } catch (error) { refused = error.message; }
		await tau.fs("remove", { path: "/home/tau/.TeXmacs/progs" });
		return { names, refused };
	});
	check("the files of the user stay in a folder which is customized", merged.names.includes("mine.scm") && merged.names.includes("boot.scm"), merged);
	check("a folder does not take the place of a file", merged.refused.includes("is a file"), merged);
	// a document is opened from the panel
	await p.page.click('.tau-files-place[data-place="files"]');
	await p.filesPanel("browse", f => f.dir === "/home/tau/Documents");
	await p.filesRow("proj");
	await p.filesPanel("browse", f => f.names.includes("b.tm"));
	await p.filesRow("b.tm", "open");
	await p.until("the document is a tab", async () => (await p.tabs())[0].some(t => t.current && t.name === "b.tm"));
	check("one tab more, and no panel", (await p.tabs())[0].length === n + 1 && (await p.count(".tau-files")) === 0);
	// the keyboard is the document's again; a save proposes its folder
	await p.type("More.");
	await p.until("typing reaches the document", async () => (await p.tabs())[0].some(t => t.current && t.name === "b.tm •"));
	await p.choose("File", "Save as");
	f = await p.filesPanel("save");
	check("the folder of the document", f.dir === "/home/tau/Documents/proj" && f.name === "b.tm", f);
	await p.key("Escape");
	await p.until("the panel is given up", async () => (await p.count(".tau-files")) === 0);
	// an image is asked for in the same panel
	await p.scheme('(choose-file (lambda (u) (set-message (url->system u) "chosen")) "Load image" "image")');
	f = await p.filesPanel("open");
	check("the title of the question", f.title === "Load image", f);
	await p.filesRow("proj");
	await p.filesPanel("open", f => f.names.includes("pic.svg"));
	await p.filesRow("pic.svg", "dblclick");
	await p.until("the image is given to the core", async () => (await p.count(".tau-files")) === 0);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("dropped on a view, given in the address", async p => {
	await p.open();
	await p.newDocument();
	const drop = files => p.page.evaluate(files => {
		const data = new DataTransfer();
		for (const [name, text] of files) data.items.add(new File([text], name));
		const canvas = document.querySelector(".tau-pane .tau-canvas"), r = canvas.getBoundingClientRect();
		canvas.dispatchEvent(new DragEvent("drop", { dataTransfer: data, bubbles: true, cancelable: true, clientX: r.left + r.width / 2, clientY: r.top + 120 }));
	}, files);
	const doc = "<TeXmacs|2.1.5>\n\n<style|generic>\n\n<\\body>\n  Dropped.\n</body>\n";
	// a document is kept and opened; a second one of the same name does not replace it
	await drop([["note.tm", doc]]);
	await p.until("the document is a tab", async () => (await p.tabs())[0].some(t => t.current && t.name === "note.tm"));
	await drop([["note.tm", doc]]);
	await p.until("the second one has a name of its own", async () => (await p.tabs())[0].some(t => t.current && t.name === "note 2.tm"));
	// an image is kept too, and inserted in the document
	await p.forget();
	await drop([["dot.svg", "<svg xmlns='http://www.w3.org/2000/svg' width='40' height='30'><circle cx='20' cy='15' r='10'/></svg>"]]);
	await p.until("the image goes to the editor", async () => (await p.sent("drop")).some(m => m.paths.join() === "/home/tau/Documents/dot.svg"));
	await p.until("the document is changed", async () => (await p.tabs())[0].some(t => t.current && t.name === "note 2.tm •"));
	check("no tab for the image", !(await p.tabs())[0].some(t => t.name.startsWith("dot")));
	await p.page.evaluate(() => tau.files.browse());
	const f = await p.filesPanel("browse");
	check("what was dropped is among the documents", f.names.join() === "dot.svg,note 2.tm,note.tm", f);
	await p.key("Escape");
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
	// (saved, so that the page can be left without a question)
	await p.key("s", MOD);
	await p.until("the document is saved", async () => (await p.tabs())[0].some(t => t.current && t.name === "note 2.tm"));
	// the address of the page: a document of the web, and a file of TeXmacs
	await p.open("open=index.html&file=/texmacs/doc/about/welcome/new-welcome.en.tm");
	await p.until("the document of the web is a tab", async () => (await p.tabs())[0].some(t => t.name.startsWith("index.html")), 20000);
	await p.until("the file of TeXmacs is a tab", async () => (await p.tabs())[0].filter(t => /Welcome|new-welcome/.test(t.name)).length >= 1, 20000);
	await p.page.evaluate(() => tau.files.browse());
	const g = await p.filesPanel("browse");
	check("a document of the web is not among those of the user", g.names.length === 0, g);
	await p.key("Escape");
	await p.open("file=/etc/passwd");
	check("another path is refused", (await p.page.$$eval(".tau-notice", l => l.map(e => e.textContent).join())).includes("No document /etc/passwd"));
});

test("busy", async p => {
	await p.open();
	await p.newDocument();
	const shown = () => p.page.evaluate(() => ({ bar: !document.getElementById("tau-busy-bar").hidden, cursor: document.body.classList.contains("tau-busy"),
		word: !document.getElementById("tau-working").hidden, busy: tau.state.busy }));
	await sleep(700);
	let b = await shown();
	check("nothing is shown while the core answers", !b.bar && !b.cursor && !b.word, b);
	// the core works for three seconds
	await p.scheme("(with t (texmacs-time) (while (< (- (texmacs-time) t) 3000) (noop)))");
	await p.until("the bar and the cursor show that it works", async () => { const b = await shown(); return b.bar && b.cursor && b.busy; }, 2500);
	check("not yet the word in the footer", !(await shown()).word);
	// (what is typed meanwhile waits)
	await p.type("Late.");
	await p.until("after a while, the word in the footer", async () => (await shown()).word, 3000);
	await p.until("all of it goes when the core answers again", async () => { const b = await shown(); return !b.bar && !b.cursor && !b.word && !b.busy; }, 6000);
	await p.until("what was typed meanwhile is in the document", async () => (await p.tabs())[0].some(t => t.current && t.name.endsWith("•")));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("the wheel for the editor", async p => {
	await p.open();
	await p.newDocument();
	// the page of the design of the fonts: a document which fits its view,
	// with a list in it which the wheel scrolls (the editor captures it)
	await p.scheme("(open-font-design)");
	// (the message has a number of its own, waited for, and is asked again
	// when the footer of the core, said again after a drag, took its place)
	let asked = 0;
	const position = async () => {
		let text = "";
		for (let tries = 0; tries < 6; tries++) {
			const tag = " #" + (++asked);
			await p.scheme(`(set-message (string-append (with t (buffer-tree) (if (> (tree-arity t) 2) (string-append "at " (tree->string (tree-ref (tree-ref t 2) 0))) "no list")) "${tag}") "")`);
			for (let i = 0; i < 10; i++) {
				await sleep(100);
				text = await p.page.$eval("#tau-footer-left", e => e.textContent);
				if (text.endsWith(tag)) return text.slice(0, text.length - tag.length);
			}
		}
		return text;
	};
	await p.until("the page of the fonts, its list at the top", async () => (await position()).includes("at 100%"), 30000);
	const box = await p.page.$eval(".tau-pane .tau-canvas", c => { const r = c.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; });
	await p.page.mouse.move(box.x, box.y);
	await p.forget();
	for (let i = 0; i < 5; i++) { await p.page.mouse.wheel({ deltaY: 120 }); await sleep(120); }
	await p.until("the wheel reaches the core", async () => (await p.sent("scroll")).length > 0);
	let at = "";
	await p.until("the list moved down, not the page", async () => { at = await position(); return /at \d/.test(at) && !at.includes("at 100%"); });
	const scrolled = parseFloat(at.replace(/.*at /, ""));
	check("down the list", scrolled < 100 && scrolled > 50, at);
	for (let i = 0; i < 8; i++) { await p.page.mouse.wheel({ deltaY: -120 }); await sleep(120); }
	await p.until("and back to its top", async () => (await position()).includes("at 100%"));
	// a fast swipe: the steps do not queue up for the core, which takes a
	// while for each; they are added up while it works, and it is not
	// shown as busy
	await p.forget();
	const swipe = await p.page.evaluate(async (x, y) => {
		const canvas = document.querySelector(".tau-pane .tau-canvas");
		let busy = false;
		for (let i = 0; i < 40; i++) {
			canvas.dispatchEvent(new WheelEvent("wheel", { deltaY: 12, clientX: x, clientY: y, bubbles: true, cancelable: true }));
			await new Promise(r => setTimeout(r, 10));
			busy = busy || tau.state.busy;
		}
		for (let i = 0; i < 15; i++) { await new Promise(r => setTimeout(r, 100)); busy = busy || tau.state.busy; }
		return { busy };
	}, box.x, box.y);
	const steps = (await p.sent("scroll")).length;
	check("forty steps of the wheel are fewer messages", steps >= 2 && steps <= 20, steps);
	check("the core is not shown as busy while the list scrolls", !swipe.busy);
	check("all of the swipe arrived", (await p.sent("scroll")).reduce((n, m) => n + m.dy, 0) === 40 * 12 * 2, await p.sent("scroll"));
	at = await position();
	check("the list followed", parseFloat(at.replace(/.*at /, "")) < 100, at);
	// The scroll bar of the list, with the cursor in the list: a canvas is
	// scrolled back to its cursor when the document changes, which undid
	// what the bar asked. A click on the bar goes there; a drag follows the
	// pointer, also when it leaves the narrow bar sideways, and stays.
	const r = await p.page.$eval(".tau-pane .tau-canvas", c => { const r = c.getBoundingClientRect(); return { x: r.left, y: r.top, w: r.width, h: r.height }; });
	const bar = Math.round(r.x + r.w - 22), top = r.y + 280, bottom = r.y + r.h - 20;
	const where = async () => parseFloat((await position()).replace(/.*at /, ""));
	await p.page.mouse.click(Math.round(r.x + 300), Math.round(top + 60));
	await sleep(500);
	await p.page.mouse.click(bar, Math.round(top + (bottom - top) * 0.3));
	await p.until("a click on the bar of the list goes there", async () => { const w = await where(); return w > 55 && w < 85; });
	await p.page.mouse.move(bar, Math.round(top + (bottom - top) * 0.3));
	await p.page.mouse.down();
	const seen = [];
	for (let i = 1; i <= 8; i++) {
		await p.page.mouse.move(bar + (i % 2 ? 12 : -30), Math.round(top + (bottom - top) * (0.3 + 0.06 * i)));
		await sleep(150);
		if (i % 2 === 0) seen.push(await where());
	}
	await p.page.mouse.up();
	await sleep(800);
	check("the list follows the drag of its bar", seen.every((w, i) => i === 0 || w < seen[i - 1] - 3) && seen[seen.length - 1] < 35, seen);
	await p.until("and stays where it was left", async () => Math.abs((await where()) - seen[seen.length - 1]) < 1);
	// past the end of the bar the drag goes to its end, and no further
	await p.page.mouse.move(bar, Math.round(top + (bottom - top) * 0.5));
	await p.page.mouse.down();
	await p.page.mouse.move(bar - 40, Math.round(top + (bottom - top) * 0.8));
	await sleep(150);
	await p.page.mouse.move(bar - 40, Math.round(r.y + r.h - 1));
	await sleep(300);
	await p.page.mouse.up();
	await p.until("a drag past the end of the bar goes to the end", async () => (await where()) < 1);
	// two clicks on the bar are the bar's: the cursor does not go under
	// it, which scrolled the list back
	await p.page.mouse.click(bar, Math.round(top + (bottom - top) * 0.5));
	await p.page.mouse.click(bar, Math.round(top + (bottom - top) * 0.5));
	await p.until("a double click on the bar goes there", async () => { const w = await where(); return w > 35 && w < 65; });
	const twice = await where();
	await sleep(800);
	check("and the list stays there", Math.abs((await where()) - twice) < 1, [twice, await where()]);
	// an ordinary document still scrolls as a whole
	await p.page.click(".tau-doc-tab");
	await sleep(500);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("kept in the browser", async p => {
	await p.open("home");
	check("this page keeps the home directory", (await p.count(".tau-notice")) === 0);
	await p.newDocument();
	await p.type("To be kept.");
	await p.choose("File", "Save as");
	await p.filesPanel("save");
	const name = "kept-" + Date.now() + ".tm";
	await p.filesName(name);
	await p.key("Enter");
	await p.until("the document has its name", async () => (await p.tabs())[0].some(t => t.current && t.name === name));
	await sleep(1500); // (written to the browser a moment later)
	check("it stays saved", (await p.tabs())[0].some(t => t.current && t.name === name), await p.tabs());
	// the page again: the document is there
	await p.open("home");
	await p.choose("File", "Load");
	let f = await p.filesPanel("open");
	check("the document is offered after the page was loaded again", f.names.includes(name), f);
	await p.filesRow(name);
	await p.filesPanel("open", f => f.names.includes(name));
	await p.page.click('.tau-files [data-what="ok"]');
	await p.until("and opens", async () => (await p.tabs())[0].some(t => t.current && t.name === name));
	// a backup of what is kept, the document deleted, the backup restored:
	// Tau starts again with the document
	await p.scheme("(tau-files)");
	await p.filesPanel("browse", f => f.names.includes(name));
	await p.page.evaluate(async () => {
		const b = await tau.files.makeBackup();
		window.backup = new Uint8Array(await b.blob.arrayBuffer());
		window.backupFiles = b.files;
	});
	check("the backup has files", (await p.page.evaluate(() => window.backupFiles)) >= 1);
	// a backup which does not fit what is there (a folder where a document
	// is) is refused before anything is written, and Tau goes on
	await p.page.evaluate(async name => {
		const enc = new TextEncoder();
		const note = { rel: "tau-backup.json", bytes: enc.encode(JSON.stringify({ format: 1, application: "Tau", files: 2 })) };
		const blob = await tau.files.zip([note, { rel: "home/Documents/first.txt", bytes: enc.encode("1") },
			{ rel: "home/Documents/" + name + "/inside.txt", bytes: enc.encode("2") }]);
		window.refused = "";
		tau.files.restoreBackup(new Uint8Array(await blob.arrayBuffer())).catch(error => { window.refused = error.message + (error.restart ? " (restart)" : ""); });
	}, name);
	await p.filesPanel("browse", f => f.asking.startsWith("Restore the backup"));
	await p.page.click(".tau-files-ask .tau-files-yes");
	await p.until("the backup is refused", () => p.page.evaluate(() => window.refused !== ""));
	check("why it is refused", (await p.page.evaluate(() => window.refused)).includes("is a file here and a folder in the backup"), await p.page.evaluate(() => window.refused));
	await p.page.evaluate(() => tau.files.browse());
	f = await p.filesPanel("browse", f => f.names.includes(name));
	check("nothing of it was written", !f.names.includes("first.txt"), f);
	await p.filesRow(name, "delete");
	await p.filesPanel("browse", f => f.asking.startsWith("Delete " + name));
	await p.page.click(".tau-files-ask .tau-files-yes");
	await p.filesPanel("browse", f => !f.asking && !f.names.includes(name));
	await p.page.evaluate(() => { window.before = true; tau.files.restoreBackup(window.backup); });
	await p.filesPanel("browse", f => f.asking.startsWith("Restore the backup"));
	await p.page.click(".tau-files-ask .tau-files-yes");
	await p.until("the page starts again", () => p.page.evaluate(() => !window.before && !!(window.tau && tau.state.started)), 90000);
	await p.until("the bars come", () => p.count("#tau-menu .tau-entry").then(n => n >= 8), 30000);
	await p.page.evaluate(() => tau.files.browse());
	f = await p.filesPanel("browse");
	check("the document is back", f.names.includes(name), f);
	// an exact copy of a backup: what the backup has not goes
	await p.page.evaluate(async () => { window.backup = new Uint8Array(await (await tau.files.makeBackup()).blob.arrayBuffer()); });
	await p.filesDrop([["extra.txt", "not in the backup"]]);
	await p.filesPanel("browse", f => f.names.includes("extra.txt"));
	await p.key("Escape");
	await p.until("the panel is closed", async () => (await p.count(".tau-files")) === 0);
	await p.page.evaluate(() => { window.before = true; tau.files.restoreBackup(window.backup); });
	f = await p.filesPanel("browse", f => f.asking.startsWith("Restore the backup"));
	check("the two ways to restore", f.asking.includes("Replace everything"), f);
	await p.page.click('.tau-files-ask [data-what="other"]');
	await p.until("the page starts again", () => p.page.evaluate(() => !window.before && !!(window.tau && tau.state.started)), 90000);
	await p.until("the bars come", () => p.count("#tau-menu .tau-entry").then(n => n >= 8), 30000);
	await p.page.evaluate(() => tau.files.browse());
	f = await p.filesPanel("browse");
	check("the document is there, and what the backup had not is gone", f.names.includes(name) && !f.names.includes("extra.txt"), f);
	// the menu of the icon has the backup
	await p.key("Escape");
	await p.page.click("#tau-app");
	check("the backup in the menu of Tau", (await p.page.$$eval(".tau-app-menu .tau-entry", l => l.map(e => e.textContent).join("|"))).includes("Save a backup|Restore a backup"));
	await p.find(".tau-app-menu .tau-entry", "Save a backup").then(h => h.click());
	await p.until("a backup is given to the user", () => p.page.evaluate(() => tau.state.downloads.some(d => /^tau-backup-\d{4}-\d\d-\d\d\.zip$/.test(d.name) && d.size > 200)));
	await p.page.evaluate(() => tau.files.browse());
	f = await p.filesPanel("browse");
	await p.filesRow(name, "delete");
	await p.filesPanel("browse", f => f.asking.startsWith("Delete " + name));
	await p.page.click(".tau-files-ask .tau-files-yes");
	await p.filesPanel("browse", f => !f.names.includes(name));
	await p.key("Escape");
	await sleep(1500);
	// TeXmacs is closed: it starts again
	await p.page.evaluate(() => { window.before = true; });
	await p.scheme("(quit-TeXmacs)");
	await p.until("the page starts again", () => p.page.evaluate(() => !window.before && !!(window.tau && tau.state.started)), 90000);
});

test("preview, full screen, tooltip", async p => {
	await p.open();
	await p.newDocument();
	await p.type("A page to look at.");
	// Preview: the PDF goes to the page, which opens it
	await p.forget();
	await p.choose("File", "Preview");
	await p.until("the PDF is given to the page", async () => (await p.got("open-pdf")).length === 1, 30000);
	check("under the name of the document", /\.pdf$/.test((await p.got("open-pdf"))[0].name), await p.got("open-pdf"));
	check("no dialog of warnings", (await p.dialogs()).length === 0, await p.dialogs());
	await p.page.bringToFront();
	// the full screen mode of TeXmacs: the views alone
	await p.scheme("(toggle-full-screen-mode)");
	await p.until("the bars and the tabs go", () => p.page.evaluate(() =>
		document.body.classList.contains("tau-fullscreen") && document.body.classList.contains("tau-no-header")));
	check("the menu bar is not shown", (await p.box("#tau-menu")).h === 0);
	await p.scheme("(toggle-full-screen-mode)");
	await p.until("and come back", () => p.page.evaluate(() =>
		!document.body.classList.contains("tau-fullscreen") && !document.body.classList.contains("tau-no-header")));
	// a tooltip of the document: a small view over it
	// (the end of the printing, after the PDF is given, closes the tooltips:
	// in Chrome, which shows the PDF in a tab, it may come after this one,
	// which is then shown again)
	const tipShown = async () => (await p.count(".tau-tooltip canvas")) === 1;
	await p.until("the tooltip is shown, and stays", async () => {
		if (!(await tipShown())) {
			await p.scheme('(show-tooltip "test-tip" (cursor-tree) (quote (document "A tip.")) "auto" "auto" "keyboard" 0.8)');
			await sleep(1000);
		}
		return await tipShown();
	}, 30000);
	const tip = await p.box(".tau-tooltip"), view = await p.box(".tau-canvas");
	check("over the view", tip.x >= view.x && tip.y >= view.y && tip.w > 20 && tip.h > 10, [tip, view]);
	await p.until("and drawn", () => p.page.evaluate(() => {
		const c = document.querySelector(".tau-tooltip canvas");
		if (!c || c.width < 10) return false;
		const data = c.getContext("2d").getImageData(0, 0, c.width, c.height).data;
		let dark = 0;
		for (let i = 0; i < data.length; i += 4) if (data[i + 3] > 200 && data[i] < 100) dark++;
		return dark > 20;
	}));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("a balloon of the document", async p => {
	await p.open();
	await p.newDocument();
	// a text with a balloon, which the pointer over it shows
	await p.scheme('(begin (insert (quote (hover-balloon "MMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMMM" "The tip." "left" "Bottom"))) (insert-return) (insert "after"))');
	await sleep(500);
	const view = await p.box(".tau-pane .tau-canvas");
	// (the text is on the first line of the page: the pointer is moved down
	// through the top of the page, at the left of its middle, until the
	// balloon comes)
	let shown = false;
	for (let y = 20; y < 260 && !shown; y += 6) {
		await p.page.mouse.move(view.x + view.w / 2 - 60, view.y + y);
		await sleep(150);
		await p.page.mouse.move(view.x + view.w / 2 - 58, view.y + y);
		await sleep(250);
		shown = (await p.count(".tau-tooltip canvas")) > 0;
	}
	check("the balloon is shown under the pointer", shown, [(await p.sent("mouse")).length, await p.got("batch")]);
	// and in a view which is scrolled: where the text is, not where it
	// would be at the top of the document
	await p.page.mouse.move(view.x + 5, view.y + view.h - 5);
	await p.until("the balloon goes", async () => (await p.count(".tau-tooltip")) === 0);
	await p.scheme('(begin (go-start) (do ((i 0 (+ i 1))) ((= i 70)) (insert-return)) (go-end))');
	await sleep(800);
	shown = false;
	for (let y = 20; y < view.h - 10 && !shown; y += 6) {
		await p.page.mouse.move(view.x + view.w / 2 - 60, view.y + y);
		await sleep(150);
		await p.page.mouse.move(view.x + view.w / 2 - 58, view.y + y);
		await sleep(250);
		shown = (await p.count(".tau-tooltip canvas")) > 0;
	}
	check("the balloon is shown in a scrolled view", shown, [(await p.sent("mouse")).length]);
	if (shown) {
		const tip = await p.box(".tau-tooltip");
		check("and it is in the view", tip.x >= view.x - 2 && tip.y >= view.y - 2 && tip.x + tip.w <= view.x + view.w + 2 && tip.y + tip.h <= view.y + view.h + 2, [tip, view]);
	}
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("the boldness of the glyphs", async p => {
	// (light: in the dark, the colour around the pages is darker than the
	// text's threshold, tau_theme)
	await p.open("theme=light");
	await p.newDocument();
	await p.scheme('(begin (do ((i 0 (+ i 1))) ((= i 12)) (insert "The quick brown fox jumps over the lazy dog.") (insert-return)))');
	await sleep(1500);
	// the ink of the text of the view, from a picture of the page
	const ink = async () => {
		const c = await p.page.$eval(".tau-pane .tau-canvas", c => { const r = c.getBoundingClientRect(); return { x: r.left, y: r.top, width: r.width, height: r.height }; });
		const png = await p.page.screenshot({ clip: c, encoding: "base64" });
		return p.page.evaluate(async png => {
			const b = await createImageBitmap(await (await fetch("data:image/png;base64," + png)).blob());
			const cv = new OffscreenCanvas(b.width, b.height), g = cv.getContext("2d");
			g.drawImage(b, 0, 0);
			const d = g.getImageData(0, 0, b.width, b.height).data;
			// (the text only: the grey around the page is lighter)
			let sum = 0;
			for (let i = 0; i < d.length; i += 4) { const v = (d[i] + d[i + 1] + d[i + 2]) / 3; if (v < 128) sum += 255 - v; }
			return sum / (d.length / 4);
		}, png);
	};
	const before = await ink();
	await p.forget();
	await p.scheme('(set-preference "gpu glyph boldness" "0.5")');
	await p.until("the view is drawn again", async () => (await p.got("paint")).length > 0 || (await p.got("batch")).length > 0);
	// (a picture taken while the view is drawn again may have no ink yet:
	// the ink is read until it is the new one)
	let bolder = 0;
	await p.until("the glyphs are bolder", async () => (bolder = await ink()) > before * 1.08, 10000).catch(() => {});
	check("the glyphs are bolder at once", bolder > before * 1.08, [before, bolder]);
	await p.scheme('(set-preference "gpu glyph boldness" "0")');
	let back = 0;
	await p.until("the glyphs as before", async () => Math.abs((back = await ink()) - before) < before * 0.03, 10000).catch(() => {});
	check("and as before again", Math.abs(back - before) < before * 0.03, [before, back]);
	// the entry of the preferences
	await p.scheme("(open-preferences)");
	await p.until("the entry of the boldness", () => p.page.evaluate(() => document.body.innerText.includes("Boldness of the glyphs")), 15000);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("the preview of a reference", async p => {
	await p.open();
	await p.newDocument();
	// a formula with a label and a line of references to it: the pointer
	// over one of them shows the formula in a balloon
	await p.scheme('(begin (add-style-package "preview-ref")' +
		' (insert (quote (equation (document (concat "a=b" (label "eq1"))))))' +
		' (go-end) (insert-return)' +
		' (do ((i 0 (+ i 1))) ((= i 40)) (insert (quote (reference "eq1"))))' +
		' (update-document "all"))');
	await sleep(1500);
	const view = await p.box(".tau-pane .tau-canvas");
	let shown = false;
	let at = 0;
	for (let y = 20; y < 320 && !shown; y += 5) {
		// (as a hand does: many small moves along the line, without a rest)
		for (let i = 0; i < 12; i++) {
			await p.page.mouse.move(view.x + view.w / 2 - 90 + 5 * i, view.y + y);
			await sleep(16);
		}
		await sleep(300);
		shown = (await p.count(".tau-tooltip canvas")) > 0;
		at = y;
	}
	check("the preview is shown under a pointer which moves", shown, [(await p.sent("mouse")).length, await p.errors()]);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("the symbols of a palette", async p => {
	await p.open();
	await p.newDocument();
	// in a formula the mode bar has palettes of symbols: each symbol is a
	// picture which the core made (the browser has not their fonts)
	await p.scheme("(make (quote math))");
	await p.until("the bar of the formulas", async () => (await p.count('#tau-icons-1 [title="Miscellaneous symbols"], #tau-icons-1 [title*="iscellaneous"]')) > 0, 20000);
	await p.page.click('#tau-icons-1 [title*="iscellaneous"]');
	// (a symbol which no font has makes the core look into all the fonts,
	// which a browser that never had them fetches first: minutes, once)
	try { await p.until("the palette, with pictures", async () => (await p.count("img.tau-symbol")) > 40, 240000); }
	catch (e) { throw new Error(e.message + " " + JSON.stringify([await p.count("img.tau-symbol"), await p.count(".tau-symbol"), await p.errors(), (await p.got("contents")).length]).slice(0, 1500)); }
	await p.until("which are drawn", () => p.page.evaluate(() => {
		const l = [...document.querySelectorAll("img.tau-symbol")];
		return l.filter(i => i.complete && i.naturalWidth > 0).length >= l.length - 8;
	}), 20000);
	const sizes = await p.page.$$eval("img.tau-symbol", l => l.map(i => [i.alt, Math.round(i.getBoundingClientRect().width), Math.round(i.getBoundingClientRect().height)]));
	// (drawn: black on nothing)
	const inked = await p.page.$$eval("img.tau-symbol", l => l.slice(0, 8).map(i => {
		const c = document.createElement("canvas"); c.width = i.naturalWidth; c.height = i.naturalHeight;
		const g = c.getContext("2d"); g.drawImage(i, 0, 0);
		const d = g.getImageData(0, 0, c.width, c.height).data;
		let dark = 0;
		for (let k = 0; k < d.length; k += 4) if (d[k + 3] > 100 && d[k] < 100) dark++;
		return dark;
	}));
	check("the pictures have their symbols", inked.every(n => n > 20), inked);
	await sleep(800);
	const j = sizes.filter(x => x[0] === "<jmath>");
	check("<jmath> has a picture of the size of a letter", j.length === 1 && j[0][1] >= 3 && j[0][1] <= 20 && j[0][2] >= 8 && j[0][2] <= 24, [j, sizes.slice(0, 8)]);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("a displayed formula from the keyboard", async p => {
	await p.open();
	await p.newDocument();
	// Control with $ (Shift and 4 on most keyboards), as TeXmacs binds it on
	// a Mac: the key reaches the core under its name
	await p.forget();
	await p.key("Digit4", "Control", "Shift");
	await sleep(500);
	const keys = (await p.sent("key")).map(m => m.key);
	if (mac) check("the key is C-$", keys.includes("C-$"), keys);
	await p.scheme('(set-message (if (inside? (quote equation*)) "in a displayed formula" "not in one") "")');
	await sleep(300);
	const where = await p.page.$eval("#tau-footer-left", e => e.textContent);
	if (mac) check("and makes a displayed formula", where.includes("in a displayed formula"), where);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("the debugging console", async p => {
	await p.open();
	// (the stamp of the build, which says when the caches are to be cleared,
	// is written at the first start of a new home)
	// (the message is said again until it is seen: under load the core may
	// answer later, or clear it with an update of the footer)
	const stamp = await p.until("the core says if the stamp is there", async () => {
		await p.scheme('(set-message (if (url-exists? (system->url "$TEXMACS_HOME_PATH/system/cache/web-build.txt")) "the stamp is there" "no stamp") "")');
		await sleep(200);
		const t = await p.page.$eval("#tau-footer-left", e => e.textContent);
		return /the stamp is there|no stamp/.test(t) && t;
	}, 20000);
	check("the stamp of the build is written", stamp.includes("the stamp is there"), stamp);
	// a window with tabs, each a view of the messages of the core
	await p.scheme("(open-debug-console)");
	await p.until("the console, with a view", async () => (await p.count(".tau-dialog canvas")) >= 1, 20000);
	const view = await p.box(".tau-dialog canvas");
	check("its view has room", view.w > 200 && view.h > 40, view);
	await p.until("and is drawn", () => p.page.evaluate(() => {
		const c = document.querySelector(".tau-dialog canvas");
		if (!c || c.width < 10) return false;
		const data = c.getContext("2d").getImageData(0, 0, c.width, c.height).data;
		let dark = 0;
		for (let i = 0; i < data.length; i += 4) if (data[i + 3] > 200 && data[i] < 100) dark++;
		return dark > 50;
	}));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("the address runs nothing", async p => {
	// an option of TeXmacs in the address ("-x" runs Scheme) is left out,
	// and a variable of the environment which is no switch of the typesetter
	// too; a document named there is still opened
	await p.open("arg=-x&arg=" + encodeURIComponent("(define tau-injected #t)") +
		"&arg=" + encodeURIComponent("/texmacs/doc/about/welcome/new-welcome.en.tm") +
		"&env=" + encodeURIComponent("TAU_INJECTED_ENV=yes") + "&env=" + encodeURIComponent("TEXMACS_PAGE_REUSE=check"));
	await sleep(1500);
	await p.scheme('(set-message (string-append (if (defined? (quote tau-injected)) "INJECTED" "clean") " env:" (if (== (getenv "TAU_INJECTED_ENV") "yes") "SET" "unset") " switch:" (or (getenv "TEXMACS_PAGE_REUSE") "none")) "")');
	await sleep(400);
	const said = await p.page.$eval("#tau-footer-left", e => e.textContent);
	check("the Scheme of the address was not run", said.includes("clean"), said);
	check("its variable was not set", said.includes("env:unset"), said);
	check("a switch of the typesetter is", said.includes("switch:check"), said);
	await p.until("the document of the address is a tab", async () => (await p.tabs())[0].filter(t => /Welcome|new-welcome/.test(t.name)).length >= 1, 20000);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("stopped", async p => {
	await p.open();
	await p.newDocument();
	await p.type("x");
	// what the worker says when the program cannot go on
	await p.page.evaluate(() => tau.worker.onmessage({ data: { t: "stopped", text: "Maximum call stack size exceeded." } }));
	await p.until("the page says that Tau stopped", async () => (await p.count(".tau-failure")) === 1);
	check("with a way to start again", !!(await p.find(".tau-failure .tau-button", "Start Tau again")));
	// what is said then is in its box, not under the veil
	await p.page.evaluate(() => tau.worker.onmessage({ data: { t: "forget-blocked" } }));
	await p.until("a notice in the box of the failure", async () => (await p.count(".tau-failure .tau-notice")) === 1);
});

test("panes", async p => {
	await p.open();
	await p.click(600, 500);
	await p.choose("View", "New window");
	await p.until("a second pane", async () => (await p.tabs()).length === 2);
	await p.until("which has the keyboard", () => p.page.evaluate(() => document.querySelectorAll(".tau-pane")[1].classList.contains("tau-active")));
	check("a line between them", (await p.count(".tau-divider")) === 1);
	const bars = () => p.page.$eval("#tau-icons-2", e => e.textContent);
	const second = await bars();
	// the bars are those of the pane which has the keyboard
	const first = await p.box(".tau-pane .tau-canvas");
	await p.click(first.x + 150, first.y + 150);
	await p.until("the bars of the first pane", async () => (await bars()) !== second);
	// the line is dragged
	const widths = () => p.page.$$eval(".tau-pane", l => l.map(e => e.offsetWidth));
	const w = await widths(), d = await p.box(".tau-divider");
	await p.page.mouse.move(d.x + 2, d.y + 200);
	await p.page.mouse.down();
	await p.page.mouse.move(d.x - 148, d.y + 200, { steps: 4 });
	await p.page.mouse.up();
	const w2 = await widths();
	check("the first pane is narrower by what was dragged", Math.abs(w[0] - w2[0] - 150) < 6 && Math.abs(w2[1] - w[1] - 150) < 6, [w, w2]);
	await p.until("the views are drawn at their new sizes", () => p.page.$$eval(".tau-canvas", l => l.every(c => Math.abs(c.width - 2 * c.clientWidth) < 3)));
	// the second pane is closed
	await p.page.$$eval(".tau-pane-close", l => l[l.length - 1].click());
	await p.until("one pane again", async () => (await p.tabs()).length === 1);
	check("no line any more", (await p.count(".tau-divider")) === 0);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("side tool", async p => {
	await p.open();
	await p.click(600, 500);
	check("no tool at first", (await p.box("#tau-side-0")).hidden);
	await p.scheme('(begin (set-boolean-preference "developer tool" #t) (set-boolean-preference "side tools" #t))');
	await sleep(800);
	await p.scheme("(open-paragraph-format)");
	await p.until("the tool at the right of the views", async () => !(await p.box("#tau-side-0")).hidden);
	await p.until("with its inputs", async () => (await p.count("#tau-side-0 input, #tau-side-0 select")) >= 5);
	check("and no dialog", (await p.dialogs()).length === 0);
});

test("bars above", async p => {
	await p.open("bars=top");
	const bar = await p.box("#tau-icons-0"), mode = await p.box("#tau-icons-1"), middle = await p.box("#tau-middle");
	check("the main icons are a row", bar.w > 1000 && bar.h < 50, bar);
	check("the mode icons under them, the views under all", mode.y >= bar.y + bar.h - 1 && middle.y > mode.y, [bar, mode, middle]);
});

test("what does not fit", async p => {
	await p.open("", 520, 420);
	const shown = selector => p.page.$$eval(selector + " > .tau-chev", l => l.map(a => a.classList.contains("tau-shown")));
	check("a chevron under the column of the main icons, none above", JSON.stringify(await shown("#tau-icons-0")) === "[false,true]", await shown("#tau-icons-0"));
	await p.page.click("#tau-icons-0 .tau-chev-next .tau-chevron");
	await p.until("it scrolls, and there is one above", async () => (await shown("#tau-icons-0"))[0]);
	check("the column was scrolled", (await p.page.$eval("#tau-icons-0", e => e.scrollTop)) > 20);
	// a menu taller than the page
	await (await p.find("#tau-menu .tau-entry", "Insert")).click();
	await p.until("the menu opens", async () => (await p.count(".tau-popup .tau-entry")) > 5);
	const fits = await p.page.$eval(".tau-popup", e => e.scrollHeight <= e.clientHeight + 1);
	check("the menu does not fit", !fits);
	check("a chevron at its bottom", (await shown(".tau-popup"))[1]);
	await p.page.hover(".tau-popup .tau-chev-next .tau-chevron");
	await p.until("the pointer on it scrolls the menu", async () => (await p.page.$eval(".tau-popup", e => e.scrollTop)) > 20);
});

// ---------------------------------------------------------------------------
// The run
// ---------------------------------------------------------------------------

if (args.includes("--list")) { for (const t of tests) console.log(t.name); process.exit(0); }
if (!fs.existsSync(path.join(dir, "tau.wasm"))) {
	console.log(`browser: no build of the page in ${dir} (make web)`);
	process.exit(2);
}

const port = await new Promise(resolve => {
	const s = net.createServer();
	s.listen(0, "127.0.0.1", () => { const p = s.address().port; s.close(() => resolve(p)); });
});
const server = await serve(dir, port);
const program = findBrowser();
const browser = await puppeteer.launch({
	browser: /firefox/i.test(program) ? "firefox" : "chrome", headless: true, executablePath: program,
	userDataDir: fs.mkdtempSync(path.join(os.tmpdir(), "tau-browser-"))
});
test("a document runs nothing", async p => {
	// A document which a link opens (?open=) names Scheme in <use-module|>:
	// it is a module or a plugin only when it is a name
	const evil = "<TeXmacs|2.1.5>\n\n<style|generic>\n\n<\\body>\n" +
		"  <use-module|x (eval (quote (define tau-pwned-plugin 1)))>\n\n" +
		"  <use-module|(utils)) (eval (quote (define tau-pwned-module 1))) ((a)>\n\n" +
		"  Hello\n</body>\n";
	await p.page.setRequestInterception(true);
	p.page.on("request", r => {
		if (r.url().endsWith("/evil-doc.tm")) r.respond({ status: 200, contentType: "text/plain", body: evil });
		else r.continue();
	});
	await p.open("open=" + encodeURIComponent(new URL("evil-doc.tm", p.base).href));
	await p.until("the document is a tab", async () => (await p.tabs())[0].some(t => /evil-doc/.test(t.name)), 20000);
	await sleep(1500);
	await p.scheme('(set-message (string-append (if (defined? (quote tau-pwned-plugin)) "PLUGIN" "-") (if (defined? (quote tau-pwned-module)) "MODULE" "-") "checked") "")');
	await p.until("the core answers", async () => (await p.page.$eval("#tau-footer-left", e => e.textContent)).includes("checked"));
	const said = await p.page.$eval("#tau-footer-left", e => e.textContent);
	check("the Scheme of the document was not run", said.includes("--checked"), said);
});

test("the keys of the commands on another layout", async p => {
	await p.open();
	await p.click(600, 500);
	await p.forget();
	// a Russian keyboard: the key V gives "м", C gives "с"
	const press = (key, code) => p.page.evaluate((key, code) => {
		const mac = /Mac/.test(navigator.platform);
		const e = new KeyboardEvent("keydown", { key, code, metaKey: mac, ctrlKey: !mac, bubbles: true, cancelable: true });
		document.activeElement.dispatchEvent(e);
		return e.defaultPrevented;
	}, key, code);
	check("the paste key is left to the browser", (await press("м", "KeyV")) === false);
	await sleep(300);
	check("and not sent to the core", (await p.sent("key")).length === 0, await p.sent("key"));
	await press("с", "KeyC");
	await p.until("the copy key reaches the core", async () => (await p.sent("key")).length === 1);
	const key = (await p.sent("key"))[0].key;
	check("by its letter", key === "M-c" || key === "C-c", key);
});

test("touch", async p => {
	await p.open();
	await p.newDocument();
	const finger = p.page.touchscreen;
	await p.forget();
	// a finger which goes up: the document follows it, and nothing is clicked
	await finger.touchStart(600, 600);
	for (let i = 1; i <= 10; i++) await finger.touchMove(600, 600 - 20 * i);
	await finger.touchEnd();
	await p.until("the view scrolls", async () => (await p.sent("scroll")).length > 0);
	check("down the document", (await p.sent("scroll")).every(m => m.dy >= 0), await p.sent("scroll"));
	check("without a press", (await p.sent("mouse")).filter(m => /press/.test(m.kind)).length === 0, await p.sent("mouse"));
	// a tap is a click
	await p.forget();
	await finger.tap(500, 400);
	await p.until("a tap presses and releases", async () => {
		const kinds = (await p.sent("mouse")).map(m => m.kind).filter(k => k !== "move");
		return kinds.join() === "press-left,release-left";
	});
});

test("a dialog in a short window", async p => {
	await p.open("", 520, 420);
	await p.choose("Edit", "Preferences");
	await p.dialog("User preferences");
	await sleep(400);
	const r = await p.page.evaluate(() => {
		const d = document.querySelector(".tau-dialog").getBoundingClientRect();
		const c = document.querySelector(".tau-dialog-close").getBoundingClientRect();
		return { top: d.top, bottom: d.bottom, left: d.left, right: d.right, close: c.right, h: innerHeight, w: innerWidth };
	});
	check("it is inside the window", r.top >= 0 && r.bottom <= r.h + 1 && r.left >= 0, r);
	check("its close button can be reached", r.close <= r.w, r);
});

test("a submenu asked twice while the core is busy", async p => {
	await p.open();
	await p.click(600, 500);
	const top = await p.until("the menu Insert", () => p.find("#tau-menu .tau-entry", "Insert"));
	await p.scheme("(with t (texmacs-time) (while (< (- (texmacs-time) t) 2500) (noop)))");
	await sleep(400);
	// (opened, closed, opened again: two requests wait for the core)
	await top.click();
	await sleep(150);
	await p.key("Escape");
	await sleep(150);
	await top.click();
	const asked = (await p.sent("expand")).map(m => m.number);
	check("the contents were asked for twice", asked.length >= 2 && asked[0] === asked[asked.length - 1], asked);
	await p.until("the menu opens", () => p.count(".tau-popup .tau-entry").then(n => n > 0), 15000);
	const sub = await p.until("its submenu", () => p.find(".tau-popup .tau-entry", "Mathematics"));
	await sub.hover();
	await p.until("the submenu opens", () => p.count(".tau-popup").then(n => n >= 2));
	await sleep(500);
	const text = await p.page.$$eval(".tau-popup", l => l.map(e => e.textContent).join(" "));
	check("its numbers are the core's (the last answer)", !text.includes("the menu had changed"), text.slice(0, 200));
});

test("a menu which changed", async p => {
	await p.open();
	// a click on an entry whose number the core no longer has
	await p.page.evaluate(() => tau.send({ t: "invoke", number: 987654 }));
	await p.until("the footer says so", async () => (await p.page.$eval("#tau-footer-left", e => e.textContent)).includes("menu had changed"));
});

// The interactive footer (docs/vue-interactive-footer.md): the preference
// is set in the page, which keeps nothing (no home: "nohome")
const footerOn = p => p.page.evaluate(() => document.body.classList.contains("tau-footer-menus"));
const footerTags = p => p.page.$$eval("#tau-footer-path .tau-submenu", l => l.map(b => ({
	name: b.querySelector(".tau-label") ? b.querySelector(".tau-label").textContent : b.textContent,
	bold: b.classList.contains("tau-bold") })));
const footerLast = p => p.page.$eval("#tau-footer-path", e => e.lastElementChild ? e.lastElementChild.textContent : "");
const footerText = p => p.page.$eval("#tau-footer-left", e => e.textContent);
async function footerSetup(p, width, height) {
	await p.open("", width, height);
	await p.newDocument();
	check("the footer is text at first", !(await footerOn(p)));
	await p.choose("View", "Interactive status bar");
	await p.until("the menus in the footer", () => footerOn(p));
	// (the core is told to say a word, and the document is the current one:
	// what comes before is done, and late updates of the footer too)
	await p.until("the core has the new document", async () => {
		await p.scheme('(set-message (string-append "READY[" (if (buffer-has-name? (current-buffer)) "named" "new") "]") "")');
		await sleep(200);
		return (await footerText(p)).includes("READY[new]");
	}, 30000);
	await sleep(300);
	// (the messages of the start are text: they go)
	await p.scheme('(begin (make (quote theorem)) (insert "Let ") (make (quote strong)) (insert "x") (set-message "" ""))');
	await p.until("the tags around the cursor", async () => (await footerTags(p)).some(t => t.name === "strong"));
}
// open the menu of a button of the footer, and see it stay: a late update
// of the footer (the machine is slow) closes a menu, which is then opened again
async function footerMenu(p, selector, name, entries) {
	await p.until("the menu " + name + " stays open", async () => {
		const b = await p.find(selector, name);
		if (!b) return false;
		if (await p.count(".tau-popup")) {
			await p.key("Escape");
			await p.until("no menu", () => p.count(".tau-popup").then(n => n === 0), 3000).catch(() => {});
		}
		await b.click();
		await p.until("its menu", () => p.count(".tau-popup .tau-entry").then(n => n >= entries), 3000).catch(() => {});
		await sleep(400);
		return (await p.count(".tau-popup .tau-entry")) >= entries;
	}, 30000);
}
// the entry of the open menu (the last one) whose text starts with one
async function popupEntry(p, name) {
	let entry = null;
	await p.until("the entry " + name, async () => {
		const popups = await p.page.$$(".tau-popup");
		if (!popups.length) return false;
		for (const h of await popups[popups.length - 1].$$(".tau-entry"))
			if ((await h.evaluate(e => e.textContent)).trim().replace(/^[✓●]/, "").startsWith(name)) { entry = h; return true; }
		return false;
	});
	return entry;
}

test("the interactive footer", async p => {
	await footerSetup(p);
	check("the texts are hidden", await p.page.$eval("#tau-footer-left", e => getComputedStyle(e).display === "none"));
	const tags = await footerTags(p);
	check("the tags, the innermost in bold", JSON.stringify(tags.slice(-2)) ===
		'[{"name":"theorem","bold":false},{"name":"strong","bold":true}]', tags);
	check("the character before the cursor", (await footerLast(p)) === "x", await footerLast(p));
	const left = await p.page.$$eval("#tau-footer-env .tau-submenu", l => l.map(b => b.textContent));
	check("the Document menu and the properties at the left", left.length > 2 && left[0].startsWith("Document"), left);
	// the menu of the theorem, from inside the strong: it opens upwards
	await footerMenu(p, "#tau-footer-path .tau-submenu", "theorem", 3);
	const r = await p.page.evaluate(() => {
		const m = document.querySelector(".tau-popup").getBoundingClientRect();
		const b = document.querySelector("#tau-footer-path .tau-open").getBoundingClientRect();
		return { top: m.top, bottom: m.bottom, button: b.top, right: m.right, w: innerWidth };
	});
	check("the menu opens upwards, inside the window", r.bottom <= r.button + 1 && r.top >= 0 && r.right <= r.w, r);
	check("Select first", (await p.page.$eval(".tau-popup .tau-entry", e => e.textContent)).includes("Select"));
	// make it a lemma, where it is
	await (await popupEntry(p, "Theorem")).hover();
	await p.until("the variants", () => p.count(".tau-popup").then(n => n >= 2));
	await (await popupEntry(p, "Lemma")).click();
	await p.until("the theorem is a lemma", async () => (await footerTags(p)).some(t => t.name === "lemma"));
	check("the cursor is still in the strong", (await footerTags(p)).slice(-1)[0].name === "strong", await footerTags(p));
	// a letter goes into the strong, after the x
	await p.type("y");
	await p.until("the letter is before the cursor", async () => (await footerLast(p)) === "y");
	// (said again until it is seen: the message may come before the key is
	// done, or be cleared by an update of the footer, when the machine is slow)
	await p.until("the letter is in the strong", async () => {
		await p.scheme('(set-message (string-append "GOT[" (tree->string (cursor-tree)) "]") "")');
		await sleep(200);
		return (await footerText(p)).includes("GOT[xy]");
	}, 20000);
	// a message makes the footer text again
	check("a message is text", !(await footerOn(p)) && await p.page.$eval("#tau-footer-left", e => getComputedStyle(e).display !== "none"));
	await p.scheme('(set-message "" "")');
	await p.until("the menus come back", () => footerOn(p));
	// the Document menu
	await footerMenu(p, "#tau-footer-env .tau-submenu", "Document", 4);
	const doc = await p.page.$eval(".tau-popup", e => ({ text: e.textContent, top: e.getBoundingClientRect().top, bottom: e.getBoundingClientRect().bottom,
		footer: document.getElementById("tau-footer").getBoundingClientRect().top }));
	check("the Document menu has the style", /[Ss]tyle/.test(doc.text), doc.text.slice(0, 200));
	check("above the footer, inside the window", doc.bottom <= doc.footer + 1 && doc.top >= 0, doc);
	await p.key("Escape");
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("the interactive footer, a right click on a tag", async p => {
	await footerSetup(p);
	const thm = await p.find("#tau-footer-path .tau-submenu", "theorem");
	await p.forget();
	await thm.click({ button: "right" });
	await p.until("the menu of the view", async () => (await p.got("popup")).length > 0);
	await p.until("it is shown", () => p.count(".tau-popup .tau-entry").then(n => n > 2));
	await p.key("Escape");
	await p.until("the theorem is selected", async () => {
		await p.scheme('(set-message (string-append "SEL[" (if (selection-active-any?) (symbol->string (tree-label (selection-tree))) "") "]") "")');
		await sleep(200);
		return (await footerText(p)).includes("SEL[theorem]");
	}, 20000);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

test("the interactive footer in a narrow window", async p => {
	await footerSetup(p, 560, 600);
	await p.scheme('(begin (make (quote em)) (make (quote underline)) (make (quote overline)) (make (quote samp)) (insert "z") (set-message "" ""))');
	await p.until("the tags around the cursor", async () => (await footerTags(p)).some(t => t.name === "samp"), 20000).catch(async e => { throw new Failure(e.message + " " + JSON.stringify(await footerTags(p)) + " " + await footerText(p)); });
	check("the outer tags fold", (await footerTags(p))[0].name === "…", await footerTags(p));
	const tags = await footerTags(p);
	check("the innermost tag stays in view", tags[tags.length - 1].name === "samp" && tags[tags.length - 1].bold, tags);
	check("the room was told", (await p.sent("footer-budget")).length > 0);
	const fits = await p.page.evaluate(() => {
		const path = document.getElementById("tau-footer-path").getBoundingClientRect();
		const last = document.querySelector("#tau-footer-path").lastElementChild.getBoundingClientRect();
		return { right: last.right, path: path.right, w: innerWidth };
	});
	check("the end of the path is in view", fits.right <= fits.path + 1 && fits.path <= fits.w, fits);
	// the folded tags are a menu, which opens upwards too
	await footerMenu(p, "#tau-footer-path .tau-submenu", "…", 1);
	const folded = await p.page.$eval(".tau-popup", e => e.textContent);
	check("it has the theorem", folded.includes("theorem"), folded);
	await p.key("Escape");
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The colours of the page: those of the system, or chosen by ?theme=; the
// document keeps its own
test("dark and light", async p => {
	const colours = () => p.page.evaluate(() => {
		const lum = c => { const m = c.match(/\d+(\.\d+)?/g).map(Number); return (0.3 * m[0] + 0.59 * m[1] + 0.11 * m[2]) / 255; };
		const bg = e => lum(getComputedStyle(document.querySelector(e)).backgroundColor);
		const fg = e => lum(getComputedStyle(document.querySelector(e)).color);
		const icon = document.querySelector(".tau-icon");
		return { menu: bg("#tau-menu"), text: fg("#tau-menu .tau-entry"), footer: bg("#tau-footer"),
			icon: icon ? getComputedStyle(icon).filter : "" };
	});
	await p.open("theme=dark");
	let c = await colours();
	check("dark bars", c.menu < 0.3 && c.footer < 0.3, c);
	check("light text", c.text > 0.7, c);
	check("light icons", /invert/.test(c.icon), c);
	await p.open("theme=light");
	c = await colours();
	check("light bars", c.menu > 0.7 && c.footer > 0.7, c);
	check("dark text", c.text < 0.3, c);
	check("icons as they are", !/invert/.test(c.icon), c);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// In Chrome, the events of an input method and of a dead key are made by
// the browser itself (the protocol of its DevTools), as a keyboard makes
// them: they are trusted, and come in the order of the browser
if (!/firefox/i.test(program)) test("an input method and a dead key, in Chrome", async p => {
	await p.open();
	await p.newDocument();
	const line = async () => {
		await p.scheme('(set-message (string-append "LINE[" (tree->string (tree-ref (buffer-tree) 0)) "]") "")');
		const said = await p.until("the core says the line", async () => {
			const t = await p.page.$eval("#tau-footer-left", e => e.textContent);
			return /LINE\[/.test(t) && t;
		});
		await p.scheme('(set-message "" "")');
		await p.until("and forgets it", async () => !/LINE\[/.test(await p.page.$eval("#tau-footer-left", e => e.textContent)));
		return said.replace(/^.*LINE\[/, "").replace(/\].*$/, "");
	};
	const c = await p.page.createCDPSession();
	await p.forget();
	// a word of Japanese, composed in steps, then committed
	for (const s of ["k", "か", "かn", "かな"])
		await c.send("Input.imeSetComposition", { text: s, selectionStart: [...s].length, selectionEnd: [...s].length });
	await p.until("what is composed is shown", async () => (await p.sent("key")).some(m => m.key === "pre-edit:2:かな"));
	await c.send("Input.insertText", { text: "かな" });
	await p.until("the word reaches the core", async () => (await p.sent("text")).some(m => m.text === "かな"));
	check("once", (await p.sent("text")).filter(m => m.text === "かな").length === 1, await p.sent("text"));
	check("and the preview goes", (await p.sent("key")).slice(-1)[0].key === "pre-edit:", await p.sent("key"));
	// a dead key (the accent of the US international keyboard), then e: the
	// dead key is not a key of TeXmacs, the letter is its text
	await p.forget();
	const key = (type, key, code, text, vk) =>
		c.send("Input.dispatchKeyEvent", { type, key, code, windowsVirtualKeyCode: vk, nativeVirtualKeyCode: vk,
			...(text ? { text, unmodifiedText: text } : {}) });
	await key("rawKeyDown", "Dead", "Quote", "", 222);
	await key("keyUp", "Dead", "Quote", "", 222);
	await key("keyDown", "é", "KeyE", "é", 69);
	await key("keyUp", "é", "KeyE", "", 69);
	await p.until("the letter reaches the core", async () => (await p.sent("text")).some(m => m.text === "é"));
	check("no key for the dead key", (await p.sent("key")).length === 0, await p.sent("key"));
	await sleep(300);
	check("the line", (await line()) === "かなé", await line());
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The plugins which are workers of the core (or run in it: JavaScript), in
// a session: what is typed is evaluated, the answer comes in the document.
// (Python and R load their programs from the network: not here)
for (const [lang, input, want, what] of [
	["javascript", 'TeXmacs.scheme("(+ 1 2)") + " and " + 6*7', "3 and 42", "the JavaScript of the worker, and Scheme from it"],
	["asymptote", "write(6*7);", "42", "Asymptote"],
	["tikz", "\\draw (0,0) circle (1);", "(image ", "a picture of TikZ"]])
	test("a session of " + lang, async p => {
		await p.open();
		await p.newDocument();
		await p.scheme(`(make-session "${lang}" "default")`);
		await sleep(1500);
		await p.scheme(`(begin (insert ${JSON.stringify(input)}) (kbd-return))`);
		// the document, asked of the core until the answer is in it
		const said = await p.until(what + " answers", async () => {
			await p.scheme(`(set-message (if (>= (string-search-forwards ${JSON.stringify(want)} 0 (object->string (tree->stree (buffer-tree)))) 0) "SESSION-OK" (string-append "SESSION-WAITS " (object->string (tree->stree (buffer-tree))))) "")`);
			await sleep(700);
			return /SESSION-OK/.test(await p.page.$eval("#tau-footer-left", e => e.textContent));
		}, 60000).catch(async e => { console.log("SESSION", (await p.page.$eval("#tau-footer-left", e => e.textContent)).slice(0, 600)); throw e; });
		check("no error of the core", (await p.errors()).length === 0, await p.errors());
	});

// What is copied goes to the clipboard of the browser as text and HTML, and
// the HTML carries the document: pasted in another page of Tau (here
// another document, with a text which is not the one copied, as a paste
// from another page would be), it is the document as it was
test("a copy, pasted in another page", async p => {
	await p.open();
	await p.newDocument();
	await p.page.evaluate(() => {
		window.clips = [];
		tau.worker.addEventListener("message", e => {
			const m = e.data || {};
			if (m.t === "clipboard") window.clips.push({ text: m.text, html: m.html });
		});
	});
	await p.scheme('(begin (insert (quote (strong "Bold"))) (insert " and plain") (select-all) (clipboard-copy "primary"))');
	await p.until("the copy reaches the page", () => p.page.evaluate(() => window.clips.length > 0));
	const c = await p.page.evaluate(() => window.clips[0]);
	check("its text", c.text === "Bold and plain", c.text);
	check("its HTML, with the document", /<strong|<b>/.test(c.html) && /data-texmacs-snippet=/.test(c.html), c.html);
	await p.newDocument();
	// (the view takes the keyboard, as when the user clicks in it to paste)
	await p.page.click(".tau-pane .tau-canvas");
	await sleep(300);
	await p.page.evaluate(c => {
		const data = new DataTransfer();
		data.setData("text/plain", "from another page");
		data.setData("text/html", c.html);
		// (Firefox makes a ClipboardEvent without the data it is given)
		const e = new Event("paste", { bubbles: true, cancelable: true });
		Object.defineProperty(e, "clipboardData", { value: data });
		document.querySelector(".tau-keyboard").dispatchEvent(e);
	}, c);
	await p.until("the paste reaches the core", async () => (await p.sent("paste")).length > 0);
	const said = await p.until("the document has the strong text", async () => {
		await p.scheme('(set-message (if (>= (string-search-forwards "(strong \\"Bold\\")" 0 (object->string (tree->stree (buffer-tree)))) 0) "PASTED-OK" (object->string (tree->stree (buffer-tree)))) "")');
		await sleep(500);
		const t = await p.page.$eval("#tau-footer-left", e => e.textContent);
		return /PASTED-OK/.test(t) && t;
	}, 20000);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The ink (handwriting) and the colour input of a dialog: what the page
// gives their commands, which say it in the footer
test("ink and a colour in a dialog", async p => {
	await p.open();
	await p.newDocument();
	await p.scheme('(dialogue-window (lambda (cmd) (list (quote vertical) ' +
		'(list (quote ink) (lambda (s) (tau-post "footer" "left" (list (cons (quote text) (string-append "INK " (object->string s))))))) ' +
		'(list (quote color-input) (lambda (c) (tau-post "footer" "left" (list (cons (quote text) (string-append "COLOUR " (tree->string c)))))) #f (lambda () (list "red" "#00ff00"))))) ' +
		'noop "Widgets")');
	await p.until("the dialog, with the ink and the colours", async () => (await p.count(".tau-dialog .tau-ink")) === 1 && (await p.count(".tau-dialog .tau-color-swatch")) === 2);
	check("nothing unsupported", (await p.count(".tau-dialog .tau-unsupported")) === 0);
	// (the commands tell the page directly, as a footer of the core)
	const footer = async () => (await p.got("footer")).map(m => m.text).join(" | ");
	// a stroke from left to right: the command gets its points, y going up
	const ink = await p.box(".tau-dialog .tau-ink");
	await p.page.mouse.move(ink.x + 20, ink.y + 30);
	await p.page.mouse.down();
	for (let i = 1; i <= 5; i++) await p.page.mouse.move(ink.x + 20 + 20 * i, ink.y + 30 + 5 * i);
	await p.page.mouse.up();
	const said = await p.until("the ink command gets the stroke", async () => { const t = await footer(); return /INK \(\(/.test(t) && t; });
	const pts = said.match(/\((-?\d+) (-?\d+)\)/g) || [];
	check("a stroke of points", pts.length >= 3, said);
	check("y going up", pts.every(q => Number(q.match(/-?\d+/g)[1]) <= 0), said);
	// the second colour proposed
	await (await p.page.$$(".tau-dialog .tau-color-swatch"))[1].click();
	await p.until("the colour command gets it", async () => /COLOUR #00ff00/.test(await footer()));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// A message given while a dialog has the keyboard (Chrome takes it from
// the view): the footer of the page, which stays in view, shows it
test("a message while a dialog is open", async p => {
	await p.open();
	await p.newDocument();
	await p.scheme('(dialogue-window (lambda (cmd) (list (quote vertical) (list (quote text) "A dialog"))) noop "A dialog")');
	await p.until("the dialog", async () => (await p.count(".tau-dialog")) === 1);
	await sleep(500);
	await p.forget();
	await p.scheme('(set-message "A message over the dialog" "")');
	await p.until("the footer says it", async () => (await p.got("footer")).some(m => m.text === "A message over the dialog"));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// A balloon which is not a text: the picture of a symbol and its keyboard
// equivalent, shown on hover near the symbol (a title is only a text)
test("the balloon of a symbol is its picture", async p => {
	await p.open();
	await p.newDocument();
	await p.scheme('(dialogue-window (lambda (cmd) (list (quote vertical) (list (quote tile) 2 (list (quote symbol) "<alpha>") (list (quote symbol) "<beta>")))) noop "Symbols")');
	await p.until("the dialog", async () => (await p.count(".tau-dialog")) === 1);
	await p.until("the symbols", async () => (await p.count(".tau-dialog .tau-tile button")) === 2);
	check("no title on a symbol which has a balloon", (await p.page.$eval(".tau-dialog .tau-tile button", b => b.title)) === "");
	await p.page.hover(".tau-dialog .tau-tile button");
	await p.until("the balloon", async () => (await p.count(".tau-balloon")) === 1);
	await p.until("the picture of the symbol in it", async () => (await p.page.$eval(".tau-balloon", b => !!b.querySelector("img.tau-symbol"))));
	const box = await p.page.$eval(".tau-balloon", b => { const r = b.getBoundingClientRect(); return { x: r.x, y: r.y, w: r.width, h: r.height }; });
	check("the balloon is in view", box.x >= 0 && box.y >= 0 && box.w > 0 && box.h > 0, box);
	await p.page.mouse.move(2, 2);
	await p.until("the balloon goes", async () => (await p.count(".tau-balloon")) === 0);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});
// A text typed in a field of a dialog and not left before Ok is clicked is
// the one the command gets (a page without the focus of the system gets no
// blur, so no change: the field's text goes before the button's command)
test("a field not left before Ok", async p => {
	await p.open();
	await p.newDocument();
	await p.scheme('(begin (define tau-field-ok "") ' +
		'(tm-widget (tau-field-ok-widget cmd) (input (set! tau-field-ok answer) "string" (list "") "20em") ' +
		'(bottom-buttons >>> ("Ok" (cmd tau-field-ok)))) ' +
		'(dialogue-window tau-field-ok-widget (lambda (x) (set-message (string-append "GOT[" x "]") "")) "Fields"))');
	await p.until("the dialog", async () => (await p.count(".tau-dialog input.tau-input")) === 1);
	const input = await p.page.$(".tau-dialog input.tau-input");
	await input.evaluate(e => { e.focus(); e.select(); });
	await input.type("Hello");
	await p.forget();
	// (the click of the button without leaving the field first)
	await p.page.evaluate(() => [...document.querySelectorAll(".tau-dialog .tau-button")].find(b => b.textContent.trim() === "Ok").click());
	await p.until("the command got the text", async () => (await p.got("footer")).some(m => m.text === "GOT[Hello]"));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});
// A field being typed in, whose part of the dialog is described again (as
// when the list of a directory comes from a server), keeps the text, the
// keyboard, and the value the core has of it
test("a field typed in while its dialog is refreshed", async p => {
	await p.open();
	await p.newDocument();
	await p.scheme('(begin (tm-widget (tau-refreshed-widget cmd) (form "tau-rf" (refreshable "tau-rf" ' +
		'(input (form-named-set "tau-rf" "name" answer) "name#form-tau-rf-1:string" (form-proposals "tau-rf" "name" (list "old")) "20em")) ' +
		'(bottom-buttons >>> ("Ok" (cmd (form-named-ref "tau-rf" "name")))))) ' +
		'(dialogue-window tau-refreshed-widget (lambda (x) (set-message (string-append "GOT[" x "]") "")) "Refreshed"))');
	await p.until("the dialog", async () => (await p.count(".tau-dialog input.tau-input")) === 1);
	const input = await p.page.$(".tau-dialog input.tau-input");
	await input.evaluate(e => { e.focus(); e.select(); });
	await input.type("new");
	await sleep(500);
	await p.scheme('(refresh-now "tau-rf")');
	await p.until("the field is made again", async () => p.page.evaluate(e => !e.isConnected, input));
	check("the text stays", (await p.page.$eval(".tau-dialog input.tau-input", e => e.value)) === "new");
	check("the field keeps the keyboard", await p.page.$eval(".tau-dialog input.tau-input", e => document.activeElement === e));
	await p.page.keyboard.type("er");
	await sleep(500);
	await p.forget();
	await p.page.evaluate(() => [...document.querySelectorAll(".tau-dialog .tau-button")].find(b => b.textContent.trim() === "Ok").click());
	await p.until("the command got the text", async () => (await p.got("footer")).some(m => m.text === "GOT[newer]"));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The dialogs of the Remote menu which need no server: they open as dialogs
// of the page from the menu, have their fields (a password is hidden, a
// choice of the protocol), and close (a login to a port where nobody listens makes Firefox report a
// connection error as an error of the page, which the harness counts: not tried)
test("the dialogs of the Remote menu without a server", async p => {
	await p.open();
	await p.newDocument();
	await p.scheme('(set-preference "remote tool" "on")');
	await p.until("the Remote menu", async () => (await p.page.$$eval("#tau-menubar .tau-entry, #tau-menu .tau-entry, .tau-menubar .tau-entry", l => l.map(e => e.textContent.trim()))).includes("Remote"), 20000);
	const closeAll = async () => {
		for (let i = 0; i < 6 && (await p.count(".tau-dialog")) > 0; i++) {
			for (const b of await p.page.$$(".tau-dialog-close")) await b.click().catch(() => {});
			await sleep(400);
		}
	};
	const button = async name => {
		for (const b of await p.page.$$(".tau-dialog button")) if ((await b.evaluate(e => e.textContent)).trim() === name) return b;
		return null;
	};
	const fields = () => p.page.$$eval(".tau-dialog input.tau-input", l => l.map(i => i.type));

	// Remote > Login
	await p.choose("Remote", "Login");
	let d = await p.dialog("Remote login");
	check("login: no part left unsupported", d.unsupported === 0, d);
	check("login: server, port, pseudo, password", JSON.stringify(await fields()) === '["text","text","text","password"]', await fields());
	check("login: a choice of the protocol", (await p.page.$$eval(".tau-dialog select.tau-enum option", l => l.map(o => o.value))).includes("Password via legacy server"));
	// "Reset credentials" leaves for the next dialog
	await (await button("Reset credentials")).click();
	await p.dialog("Notify forgotten credentials");
	check("the login dialog went", (await p.dialogs()).every(x => !x.title.startsWith("Remote login")));
	await (await button("Cancel")).click();
	await p.until("closed", async () => (await p.count(".tau-dialog")) === 0);

	// Remote > New account
	await p.choose("Remote", "New account");
	d = await p.dialog("Create remote account");
	check("new account: server, port and a protocol", (await fields()).length >= 2 && d.text.includes("TLS") && d.text.includes("legacy"), d.text);
	await closeAll();

	// Remote > Reset credentials
	await p.choose("Remote", "Reset credentials", "Notify forgotten credentials");
	await p.dialog("Notify forgotten credentials");
	await closeAll();
	await p.choose("Remote", "Reset credentials", "Reset credentials from secret code");
	d = await p.dialog("Login with confirmation code");
	check("the code is asked", d.text.includes("Code:"), d.text);
	await closeAll();

	// Remote > Client Preferences: its fields
	await p.choose("Remote", "Client Preferences");
	d = await p.dialog("Client preferences");
	check("client preferences: five settings", d.text.includes("Contact timeout") && d.text.includes("Show the cursors of the others"), d.text);
	check("client preferences: two fields and three toggles", (await p.count(".tau-dialog input.tau-toggle")) === 3 && (await fields()).length === 2);
	// the toggle of the heartbeat changes the preference of the client
	const heartbeat = async () => {
		await p.forget();
		await p.scheme('(set-message (if (get-boolean-preference "client heartbeat") "heartbeat on" "heartbeat off") "")');
		await p.until("the state of the heartbeat", async () => (await p.got("footer")).some(m => /^heartbeat o/.test(m.text)));
		return (await p.got("footer")).find(m => /^heartbeat o/.test(m.text)).text;
	};
	const before = await heartbeat();
	await p.page.click(".tau-dialog .tau-setting:nth-of-type(1) input.tau-toggle, .tau-dialog input.tau-toggle");
	await sleep(800);
	const after = await heartbeat();
	check("the toggle changed the preference", before !== after, [before, after]);
	await closeAll();
	// (the preferences of the page stay for the next tests of the run)
	await p.scheme('(begin (set-boolean-preference "client heartbeat" ' + (before === "heartbeat on" ? "#t" : "#f") + ') (set-preference "remote tool" "off"))');

	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});
// The dialogs of the Remote menu against a TeXmacs server which listens for
// WebSocket clients at localhost:6562 (the test server of
// misc/wasm/remote/server.scm: admin/secret123, bob/secret456). Skipped when
// no server answers there: this is a test of the dialogs of the page, which
// the server only feeds.
async function remoteServerUp() {
	return await new Promise(resolve => {
		const s = net.connect(6562, "127.0.0.1");
		s.on("connect", () => { s.destroy(); resolve(true); });
		s.on("error", () => resolve(false));
	});
}

test("the dialogs of the Remote menu against a server", async p => {
	if (!(await remoteServerUp())) { console.log("browser: no test server at localhost:6562: skipped"); return; }
	await p.open();
	await p.newDocument();
	const S = "(car (client-active-servers))";
	const name = "ui-" + Date.now().toString(36); // (the server keeps what a run made)
	const tabs = () => p.page.$$eval(".tau-doc-tab", l => l.map(e => e.textContent.replace(/×$/, "").trim()));
	const button = async (name, root = ".tau-dialog") => {
		for (const b of await p.page.$$(root + " button")) if ((await b.evaluate(e => e.textContent)).trim() === name) return b;
		return null;
	};
	const press = async (name, root) => {
		let b = null;
		await p.until("the button " + name, async () => (b = await button(name, root)));
		await b.click();
	};
	const closeAll = async () => {
		for (let i = 0; i < 6 && (await p.count(".tau-dialog")) > 0; i++) {
			for (const b of await p.page.$$(".tau-dialog-close")) await b.click().catch(() => {});
			await sleep(500);
		}
	};
	const gone = (what) => p.until("the dialog " + what + " is closed", async () => (await p.count(".tau-dialog")) === 0);
	const fill = async (i, text) => {
		const inputs = await p.page.$$(".tau-dialog input.tau-input");
		await inputs[i].evaluate(e => { e.focus(); e.select(); });
		await inputs[i].type(text);
		// (a page which has no focus of the system gets no blur, so no
		// change: the event which leaving the field makes is given)
		await inputs[i].evaluate(e => e.dispatchEvent(new Event("change", { bubbles: true })));
		await sleep(400);
	};

	// the login dialog: the fields, the password hidden, a wrong password
	// (the modules of the client, which the Remote menu loads)
	await p.scheme('(use-modules (client client-widgets) (client client-tmfs))');
	await p.scheme('(open-remote-login "" "6561" "" (quote ()))');
	await p.dialog("Remote login");
	await p.page.select(".tau-dialog select", "Password via TLS");
	await fill(0, "localhost"); await fill(1, "6561"); await fill(2, "admin");
	await fill(3, "wrong");
	check("the password is hidden", (await p.page.$$eval(".tau-dialog input", l => l.map(i => i.type))).slice(-1)[0] === "password");
	await p.forget();
	await press("Login");
	await p.until("an error for the wrong password", async () => (await p.dialogs()).some(d => /rror|ncorrect|nvalid|ailed/.test(d.text)), 20000);
	await closeAll();
	await gone("of the error");
	check("still not logged in", (await tabs()).every(t => !t.startsWith("~admin")), await tabs());
	await p.scheme('(open-remote-login "localhost" "6561" "admin" (quote ()))');
	await p.dialog("Remote login");
	await p.page.select(".tau-dialog select", "Password via TLS");
	await fill(3, "secret123");
	await press("Login");
	await p.until("the home directory of the account", async () => (await tabs()).some(t => t.startsWith("~admin")), 30000);
	await gone("of the login");
	await sleep(1500);

	// the account: change the full name, apply, see it again
	await p.scheme(`(open-account-editor ${S})`);
	await p.dialog("Remote account information");
	await fill(0, "Admin of the test");
	await press("Apply");
	await p.dialog("Success");
	await press("Ok");
	await gone("of the account");
	await p.scheme(`(open-account-editor ${S})`);
	await p.dialog("Remote account information");
	check("the full name was kept by the server", (await p.page.$$eval(".tau-dialog input.tau-input", l => l[0].value)) === "Admin of the test");
	await press("Cancel");
	await gone("of the account again");

	// a remote file: the question for its name, the new tab
	await p.scheme(`(remote-create-file-interactive ${S})`);
	await p.dialog("Enter data");
	await fill(0, name + ".tm");
	await p.forget();
	await press("Ok");
	await p.until("the tab of the new file",async () => (await tabs()).some(t => t === name + ".tm"), 20000);
	await gone("of the name");
	await sleep(1500);

	// its permissions: all users may read it, which hides the list of users
	await p.scheme(`(open-permissions-editor ${S} (current-buffer))`);
	await p.dialog("Change permissions");
	const box = ".tau-dialog .tau-tab-page:not([hidden]) input.tau-toggle";
	await p.until("the toggle for all users", async () => (await p.count(box)) === 1);
	check("the users of the server in the list", (await p.page.$$eval(".tau-dialog .tau-choice option", l => l.map(o => o.textContent))).join("|").includes("bob"));
	await p.page.click(box);
	await p.until("the list of users goes away", async () => (await p.page.$$eval(".tau-dialog .tau-tab-page:not([hidden]) .tau-choice", l => l.length)) === 0);
	await sleep(1500);
	for (const b of await p.page.$$(".tau-dialog-close")) await b.click();
	await gone("of the permissions");
	await p.scheme(`(open-permissions-editor ${S} (current-buffer))`);
	await p.dialog("Change permissions");
	await p.until("the toggle is on again", async () => (await p.page.$$eval(".tau-dialog .tau-tab-page:not([hidden]) input.tau-toggle", l => l.length && l[0].checked)) === true);
	await p.page.click(box); // (as it was)
	await p.until("the list of users is back", async () => (await p.page.$$eval(".tau-dialog .tau-tab-page:not([hidden]) .tau-choice", l => l.length)) === 1);
	for (const b of await p.page.$$(".tau-dialog-close")) await b.click();
	await gone("of the permissions again");

	// the other dialogs of the file: share, message, rename, then remove
	await p.scheme(`(open-share-document-widget ${S} (current-buffer))`);
	await p.dialog("Instant message");
	check("a button to send", !!(await button("Send")));
	for (const b of await p.page.$$(".tau-dialog-close")) await b.click();
	await gone("of the sharing");
	await p.scheme(`(open-message-editor ${S})`);
	await p.dialog("Message editor");
	check("the list of the users and a view for the message", (await p.count(".tau-dialog .tau-choice")) === 1 && (await p.count(".tau-dialog canvas")) >= 1);
	for (const b of await p.page.$$(".tau-dialog-close")) await b.click();
	await gone("of the message");
	await p.scheme(`(remote-rename-interactive ${S} (current-buffer))`);
	await p.dialog("Rename file");
	// (the list of the directory comes from the server and the dialog is
	// made again: the test types in the field which is there then)
	await p.until("the files of the directory", async () => (await p.page.$$eval(".tau-dialog .tau-choice option", l => l.length)) > 0, 15000);
	await sleep(300);
	await fill(0, name + "-renamed.tm");
	await press("Ok");
	await gone("of the rename");
	// (the tab has the new name: the text typed while the list of the
	// directory came was once lost, and the file kept its name)
	await p.until("the tab under the new name", async () => (await tabs()).some(t => t === name + "-renamed.tm"), 20000);
	check("the old name is gone", (await tabs()).every(t => t !== name + ".tm"), await tabs());
	// (the buffer asks the server the title of its new name: a file removed
	// before the answer makes the answer an error)
	await sleep(2500);
	await p.scheme(`(remote-remove-interactive ${S} (current-buffer))`);
	await p.dialog("Question");
	await press("yes");
	await gone("of the question");
	await sleep(2500);

	// the chat room and the administration of the accounts
	await p.scheme(`(chat-room-create-interactive ${S})`);
	await p.dialog("Enter data");
	await fill(0, "room-" + name);
	await press("Ok");
	await p.until("the chat room opens", async () => (await tabs()).some(t => t.includes("room-" + name)), 20000);
	await gone("of the chat room");
	await p.scheme(`(open-admin-accounts-editor ${S})`);
	await p.dialog("Server accounts");
	check("both accounts are listed", (await p.dialogs()).some(d => d.text.includes("admin") && d.text.includes("bob")));
	// choose bob and edit it: the account editor of an administrator
	await p.page.select(".tau-dialog select.tau-choice", await p.page.$eval(".tau-dialog select.tau-choice", sel => Array.from(sel.options).find(o => o.textContent.includes("bob")).value));
	await sleep(500);
	await press("Edit");
	await p.until("the editor of the account of bob", async () => (await p.dialogs()).some(d => d.title.startsWith("Edit server account") && d.text.includes("bob")), 20000);
	await closeAll();
	await gone("of the accounts");
	// the file panels of the transfers open as panels of the page
	for (const [call, title] of [["simple-interactive-download", "Download file or directory"], ["simple-interactive-upload", "Upload file or directory"]]) {
		await p.scheme(`(${call} ${S})`);
		await p.until("the panel " + title, async () => (await p.page.$$eval(".tau-files .tau-dialog-name", l => l.map(e => e.textContent))).includes(title), 20000);
		await p.page.keyboard.press("Escape");
		await p.until("the panel closes", async () => (await p.count(".tau-files")) === 0, 10000);
	}
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});
// A login to a port where nobody listens: the page says it in a dialog and
// stays usable (the browser reports the refused WebSocket as an error of
// the page, which this test expects)
async function freePortPair() {
	// (two ports in a row where nobody listens: the server and its WebSocket)
	for (;;) {
		const p = await new Promise(resolve => { const s = net.createServer(); s.listen(0, "127.0.0.1", () => { const n = s.address().port; s.close(() => resolve(n)); }); });
		// (the next one must be a port too: not after 65535)
		if (p >= 65000) continue;
		const free = await new Promise(resolve => { const s = net.createServer(); s.once("error", () => resolve(false)); s.listen(p + 1, "127.0.0.1", () => s.close(() => resolve(true))); });
		if (free) return p;
	}
}

test("a remote login where nobody listens", async p => {
	const port = await freePortPair();
	p.expectPageError(/ws:\/\/localhost:\d+|WebSocket/);
	await p.open();
	await p.newDocument();
	await p.scheme('(use-modules (client client-widgets) (client client-tmfs))');
	await p.scheme(`(open-remote-login "localhost" "${port}" "admin" (quote ()))`);
	await p.dialog("Remote login");
	await p.page.select(".tau-dialog select", "Password via TLS");
	const inputs = await p.page.$$(".tau-dialog input.tau-input");
	await inputs[3].evaluate(e => { e.focus(); e.select(); });
	await inputs[3].type("secret");
	await p.forget();
	for (const b of await p.page.$$(".tau-dialog button")) if ((await b.evaluate(e => e.textContent)).trim() === "Login") { await b.click(); break; }
	await p.until("an error which says it", async () => (await p.dialogs()).some(d => d.title === "Error" && /no connection with the server/.test(d.text)), 20000);
	check("the footer says it too", (await p.got("footer")).some(m => /^no connection with localhost/.test(m.text)));
	// the dialogs close, the document is still edited
	for (let i = 0; i < 6 && (await p.count(".tau-dialog")) > 0; i++) {
		for (const b of await p.page.$$(".tau-dialog-close")) await b.click().catch(() => {});
		await sleep(400);
	}
	check("the dialogs are closed", (await p.count(".tau-dialog")) === 0);
	await p.scheme('(insert "after")');
	// (the document said in the footer, again until it is seen: an update
	// of the footer may come over the message)
	await p.until("the document is edited", async () => {
		await p.forget();
		await p.scheme('(set-message (object->string (tree->stree (buffer-get-body (current-buffer)))) "")');
		await sleep(300);
		return (await p.got("footer")).some(m => /after/.test(m.text));
	}, 15000);
	// (the core says the connection hung up: an error it reports, not one of the page)
	const errors = (await p.errors()).filter(e => !/io-error, connection to server 'localhost' hung up/.test(e));
	check("no other error of the core", errors.length === 0, errors);
});

// A view of a dialog which only shows a document takes the pointer, as the
// boxes of the other ports: a button of the new-gui style in it (as the keys
// of the keyboard on the screen) is clicked, and its command, which waits
// for the editor to be idle with the keyboard, runs (in Chrome the dialog
// had the keyboard: keyboard-focus-on "canvas" gives it back)
test("a click in a document which is only shown", async p => {
	await p.open();
	await p.newDocument();
	await p.scheme('(dialogue-window (lambda (cmd) (list (quote vertical) ' +
		'(list (quote texmacs-output) (lambda () (quote (document (action-button* "Click here" "(tau-passive-ran)")))) (lambda () (quote (style "new-gui")))))) ' +
		'noop "Shown")');
	await p.scheme('(tm-define (tau-passive-ran) (:secure #t) (tau-post "dbg" "" (list (cons (quote text) "RAN"))))');
	await p.until("the view of the dialog", async () => (await p.count(".tau-dialog canvas.tau-embedded")) === 1);
	await sleep(1500);
	const c = await p.box(".tau-dialog canvas.tau-embedded");
	await p.forget();
	// (the button is in the middle of the document)
	let clicked = false;
	for (const [fx, fy] of [[0.5, 0.5], [0.3, 0.5], [0.7, 0.5], [0.5, 0.3], [0.5, 0.7]]) {
		await p.page.mouse.click(c.x + c.w * fx, c.y + c.h * fy);
		await sleep(700);
		if ((await p.got("dbg")).some(m => m.text === "RAN")) { clicked = true; break; }
	}
	check("the action was clicked", clicked);
	check("the view did not take the keyboard", (await p.sent()).every(m => m.t !== "focus" || m.view !== undefined));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The keyboard on the screen (Tools > Keyboard, the preference "keyboard
// tool"): a document of the new-gui style under the views, whose keys type
// in the document. It was drawn half its width to the right, cut, like any
// document which a view only shows (its origin was put as that of an
// editor, which centers a narrow document)
test("the keyboard on the screen", async p => {
	await p.open();
	await p.newDocument();
	await p.scheme('(toggle-custom-keyboard)');
	await p.until("the keyboard under the views", async () => (await p.count("canvas.tau-embedded")) === 1, 15000);
	await sleep(1500);
	const c = await p.box("canvas.tau-embedded");
	// (the keys are drawn from the left edge: the first column, fn, is
	// there; the right half is not empty)
	const ink = await p.page.$eval("canvas.tau-embedded", cv => {
		const g = document.createElement("canvas"); g.width = cv.width; g.height = cv.height;
		const x = g.getContext("2d"); x.drawImage(cv, 0, 0);
		const d = x.getImageData(0, 0, cv.width, cv.height).data;
		// the light pixels (the keys) in the left and the right tenth
		let left = 0, right = 0;
		for (let y = 0; y < cv.height; y++) for (const [x0, side] of [[0, "l"], [Math.floor(cv.width * 0.9), "r"]])
			for (let xx = x0; xx < x0 + Math.floor(cv.width * 0.1); xx++) {
				const i = 4 * (y * cv.width + xx);
				if (d[i] > 100 && d[i + 1] > 100 && d[i + 2] > 100) side === "l" ? left++ : right++;
			}
		return { left, right };
	});
	check("keys at the left edge and at the right edge", ink.left > 50 && ink.right > 50, ink);
	// q, w, e: the second row, from its second key (the keys are in a
	// grid of 14 or so columns: q is at 13.6% of the width, 31% of the height)
	await p.forget();
	for (const fx of [0.136, 0.204, 0.272]) {
		await p.page.mouse.click(c.x + c.w * fx, c.y + c.h * 0.31);
		await sleep(400);
	}
	await p.until("the document has what was typed", async () => {
		await p.forget();
		await p.scheme('(set-message (object->string (tree->stree (buffer-get-body (current-buffer)))) "")');
		await sleep(300);
		return (await p.got("footer")).some(m => /qwe/.test(m.text));
	}, 10000);
	await p.scheme('(toggle-custom-keyboard)');
	await p.until("the keyboard goes", async () => (await p.count("canvas.tau-embedded")) === 0, 10000);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The compact interface (?ui=compact): the menus behind one button, the
// strip in the place of the icon bars, the bar of the focus in a panel
// opened on demand
test("the compact interface", async p => {
	await p.open("ui=compact");
	await p.newDocument();
	check("no menu bar", await p.page.$eval("#tau-menu", e => getComputedStyle(e).display === "none"));
	// the strip in the place of the main and the mode icon bars, its buttons
	// with their names (compact-menu.scm)
	await p.until("the strip, its buttons named", async () => (await p.page.$$eval("#tau-icons-1 .tau-strip-label", l => l.map(e => e.textContent))).includes("Undo"));
	check("no main icon bar", await p.page.$eval("#tau-icons-0", e => getComputedStyle(e).display === "none"));
	const strip = await p.page.$$eval("#tau-icons-1 .tau-strip-label", l => l.map(e => e.textContent));
	check("the strip of text", ["Undo", "Redo", "Save", "Section", "Strong", "Formula", "Table", "Image", "Link"].every(n => strip.includes(n)), strip);
	// the menus behind the button: the ten menus, Insert opens at its side
	await p.page.click(".tau-compact-menu .tau-entry");
	await p.until("the menus in a popup", async () => (await p.page.$$eval(".tau-popup .tau-entry", l => l.map(e => e.textContent.replace(/[▸▾▴]/g, "").trim()))).includes("Insert"));
	const names = await p.page.$$eval(".tau-popup .tau-entry", l => l.map(e => e.textContent.replace(/[▸▾▴]/g, "").trim()));
	check("the menus of the bar", ["File", "Edit", "Insert", "Format", "Help"].every(n => names.includes(n)), names);
	const insert = await p.page.evaluateHandle(() => [...document.querySelectorAll(".tau-popup .tau-entry")].find(e => e.textContent.replace(/[▸▾▴]/g, "").trim() === "Insert"));
	await insert.hover(); // (a submenu of a menu opens under the pointer)
	await p.until("the Insert menu at the side", async () => (await p.count(".tau-popup")) === 2);
	await p.page.keyboard.press("Escape");
	await p.until("the menus closed", async () => (await p.count(".tau-popup")) === 0);
	// the panel: hidden, then the bar of the focus in it
	check("the panel hidden at first", await p.page.$eval("#tau-panel", e => e.hidden));
	await p.page.click(".tau-panel-toggle");
	await p.until("the panel shown with the bar of the focus", async () => p.page.$eval("#tau-panel", e => !e.hidden && e.querySelectorAll("#tau-icons-2 .tau-entry").length > 0));
	// typing still goes to the document
	await p.forget();
	await p.page.keyboard.type("abc");
	await p.until("the keys reach the core", async () => (await p.sent("text")).map(m => m.text).join("") === "abc");
	await p.page.click(".tau-panel-toggle");
	check("the panel hidden again", await p.page.$eval("#tau-panel", e => e.hidden));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The command search of the compact interface: Ctrl/Cmd-K, a name typed,
// the entry found in the menus and run; entries of every menu of the bar
test("the command search", async p => {
	await p.open("ui=compact");
	await p.newDocument();
	await p.page.keyboard.down("Control");
	await p.page.keyboard.press("k");
	await p.page.keyboard.up("Control");
	await p.until("the field has the keyboard", async () => p.page.evaluate(() => document.activeElement && document.activeElement.classList.contains("tau-cmd-field")));
	await p.until("the index of the menus", async () => p.page.evaluate(() => !document.querySelector(".tau-cmd-list .tau-cmd-note") || !/Reading/.test(document.querySelector(".tau-cmd-list .tau-cmd-note").textContent)), 20000);
	const find = async q => {
		await p.page.$eval(".tau-cmd-field", e => { e.value = ""; });
		await p.page.type(".tau-cmd-field", q);
		await sleep(200);
		return p.page.$$eval(".tau-cmd-list .tau-cmd-row", l => l.map(r => ({
			label: r.querySelector(".tau-cmd-label").textContent, path: r.querySelector(".tau-cmd-path").textContent,
			key: (r.querySelector(".tau-cmd-key") || {}).textContent || "", enabled: !r.disabled })));
	};
	// entries of several menus, deep ones too
	let r = await find("subsection");
	check("Insert > Section > Subsection found", r.some(e => e.label === "Subsection" && /Insert/.test(e.path)), r.slice(0, 5));
	r = await find("zoom in");
	check("View > Zoom in found", r.some(e => /Zoom in/i.test(e.label)), r.slice(0, 5));
	r = await find("about");
	check("an entry of Help found", r.some(e => /Help/.test(e.path)), r.slice(0, 5));
	r = await find("save");
	check("Save, with its shortcut", r.length > 0 && r[0].label === "Save" && r[0].key !== "", r.slice(0, 3));
	check("nothing for nonsense", (await find("qqqzzz")).length === 0);
	// run one: Insert > Content tag > Strong, then type in it
	r = await find("strong");
	const i = r.findIndex(e => e.label === "Strong");
	check("Strong found", i >= 0, r.slice(0, 5));
	for (let k = 0; k < i; k++) await p.page.keyboard.press("ArrowDown");
	await p.forget();
	await p.page.keyboard.press("Enter");
	await p.until("the field closes and the view has the keyboard", async () => p.page.evaluate(() => !document.activeElement.classList.contains("tau-cmd-field") && document.querySelector(".tau-cmd-list").hidden));
	await p.until("the action is sent", async () => (await p.sent("invoke")).length === 1);
	await p.type("bold");
	// (said in the footer again until it is seen: the messages of the start
	// may come over it)
	await p.until("the document has the text in strong", async () => {
		await p.forget();
		await p.scheme('(set-message (object->string (tree->stree (buffer-get-body (current-buffer)))) "")');
		await sleep(400);
		return (await p.got("footer")).some(m => /\(strong "bold"\)/.test(m.text));
	}, 15000);
	// the recent commands when nothing is typed
	await p.page.keyboard.down("Control"); await p.page.keyboard.press("k"); await p.page.keyboard.up("Control");
	await sleep(300);
	const recent = await p.page.$$eval(".tau-cmd-list .tau-cmd-row .tau-cmd-label", l => l.map(e => e.textContent));
	check("Strong among the recent commands", recent.includes("Strong"), recent);
	await p.page.keyboard.press("Escape");
	check("Escape closes the list", await p.page.$eval(".tau-cmd-list", e => e.hidden));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The strip of the compact interface follows the mode at the cursor: in a
// formula, the structures and symbols of mathematics (compact-menu.scm); a
// button of it inserts
test("the strip of the compact interface in a formula", async p => {
	await p.open("ui=compact");
	await p.newDocument();
	const labels = () => p.page.$$eval("#tau-icons-1 .tau-strip-label", l => l.map(e => e.textContent));
	await p.until("the strip of text", async () => (await labels()).includes("Section"));
	await p.scheme("(make 'math)");
	await p.until("the strip of a formula", async () => {
		const l = await labels();
		return ["Fraction", "Root", "Script", "Symbols", "Text"].every(n => l.includes(n)) && !l.includes("Section");
	});
	const inMath = await labels();
	check("Undo and Redo stay", ["Undo", "Redo"].every(n => inMath.includes(n)), inMath);
	// Fraction > Standard fraction
	const fraction = await p.page.evaluateHandle(() => [...document.querySelectorAll("#tau-icons-1 .tau-entry")].find(b => (b.textContent || "").includes("Fraction")));
	await fraction.click();
	await p.until("the menu of fractions", async () => (await p.page.$$eval(".tau-popup .tau-entry", l => l.map(e => e.textContent.trim()))).some(t => t.startsWith("Standard fraction")));
	await p.forget();
	const standard = await p.page.evaluateHandle(() => [...document.querySelectorAll(".tau-popup .tau-entry")].find(e => e.textContent.trim().startsWith("Standard fraction")));
	await standard.click();
	await p.until("a fraction in the document", async () => {
		await p.forget();
		await p.scheme('(set-message (object->string (tree->stree (buffer-get-body (current-buffer)))) "")');
		await sleep(300);
		return (await p.got("footer")).some(m => /\(frac /.test(m.text));
	}, 15000);
	// back in text, the strip of text again
	await p.scheme("(begin (go-end-of 'math) (go-right))");
	await p.until("the strip of text again", async () => (await labels()).includes("Section"));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The panel of the compact interface: the Focus menu of the tag at the
// cursor, its entries named; an entry of it acts on the tag
test("the panel of the properties", async p => {
	await p.open("ui=compact");
	await p.newDocument();
	await p.scheme("(make 'theorem)");
	await p.page.click(".tau-panel-toggle");
	const names = () => p.page.$$eval("#tau-panel .tau-entry", l => l.map(e => e.textContent.replace(/[▸▾▴✓●]/g, "").trim()));
	await p.until("the menu of the theorem in the panel", async () => (await names()).some(n => /Theorem/.test(n)));
	const panel = await names();
	check("entries with names, not icons only", panel.filter(n => n.length > 1).length >= 3, panel);
	// the variants of the theorem: Lemma
	const variant = await p.page.evaluateHandle(() => [...document.querySelectorAll("#tau-panel .tau-entry")].find(e => /^Theorem/.test(e.textContent.trim())));
	await variant.hover();
	await p.until("the variants", async () => (await p.page.$$eval(".tau-popup .tau-entry", l => l.map(e => e.textContent.trim()))).some(t => /^Lemma/.test(t)));
	await p.forget();
	const lemma = await p.page.evaluateHandle(() => [...document.querySelectorAll(".tau-popup .tau-entry")].find(e => /^Lemma/.test(e.textContent.trim())));
	await lemma.click();
	await p.until("the theorem became a lemma", async () => {
		await p.forget();
		await p.scheme('(set-message (object->string (tree->stree (buffer-get-body (current-buffer)))) "")');
		await sleep(300);
		return (await p.got("footer")).some(m => /\(lemma /.test(m.text));
	}, 15000);
	await p.until("the panel follows the lemma", async () => (await names()).some(n => /Lemma/.test(n)));
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The sections of the panel: Paragraph opens the tool of the paragraph in
// the panel, under its menu; the dialog of the format of a paragraph opens
// there too, not as a dialog
test("the sections of the panel", async p => {
	await p.open("ui=compact");
	await p.newDocument();
	await p.page.click(".tau-panel-toggle");
	// (a section which asks something has dots: Font…)
	const button = name => p.page.evaluateHandle(n => [...document.querySelectorAll("#tau-panel #tau-icons-2 .tau-entry")].find(e => e.textContent.trim().replace(/(…|\.\.\.)$/, "") === n), name);
	await p.until("the sections in the panel", async () => !!(await (await button("Paragraph")).asElement()));
	await (await button("Paragraph")).click();
	await p.until("the tool of the paragraph in the panel", async () => p.page.evaluate(() => {
		const t = document.querySelector("#tau-panel #tau-side-0");
		return t && !t.hidden && /Alignment|Justif|Left margin|Indent/i.test(t.textContent);
	}), 15000);
	check("not a dialog", (await p.count(".tau-dialog")) === 0);
	// the page tool
	await (await button("Page")).click();
	await p.until("the tool of the page in the panel", async () => p.page.evaluate(() => /Margins|Breaking|Format/.test(document.querySelector("#tau-panel #tau-side-0").textContent)), 15000);
	// the tabs of the sections of the page tool: a row of tabs, one marked
	await p.until("the tabs of the page tool", async () => p.page.evaluate(() => {
		const t = document.querySelector("#tau-panel #tau-side-0 .tau-section-tabs");
		return t && t.querySelectorAll(".tau-entry").length >= 4 && t.querySelectorAll(".tau-section-current").length === 1;
	}));
	// the font tool
	await (await button("Font")).click();
	await p.until("the tool of the font in the panel", async () => p.page.evaluate(() => /Family|Shape|Size|Font/.test(document.querySelector("#tau-panel #tau-side-0").textContent)), 15000);
	check("the font tool is no dialog", (await p.count(".tau-dialog")) === 0);
	// Format > Paragraph from the command search opens there too
	await p.scheme("(open-paragraph-format)");
	await sleep(1500);
	check("Format > Paragraph is no dialog", (await p.count(".tau-dialog")) === 0);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The right click and the footer of the compact interface: the clipboard
// then the menu of the tag; the footer interactive, the tags around the
// cursor as menus
test("the right click and the footer of the compact interface", async p => {
	await p.open("ui=compact");
	await p.newDocument();
	await p.scheme("(make 'theorem)");
	await p.until("the footer of menus", async () => p.page.evaluate(() => document.body.classList.contains("tau-footer-menus")), 15000);
	await p.until("the tags around the cursor in the footer", async () => (await p.page.$$eval("#tau-footer-path .tau-entry", l => l.map(e => e.textContent))).some(t => /theorem/i.test(t)), 15000);
	const c = await p.box(".tau-pane .tau-canvas");
	await p.page.mouse.click(c.x + c.w / 2, c.y + 200, { button: "right" });
	await p.until("the menu of the right click", async () => (await p.page.$$eval(".tau-popup .tau-entry", l => l.map(e => e.textContent.trim()))).some(t => /^Paste/.test(t)), 15000);
	const items = await p.page.$$eval(".tau-popup .tau-entry", l => l.map(e => e.textContent.trim()));
	check("Cut and Copy too, without a selection disabled", items.some(t => /^Cut/.test(t)) && items.some(t => /^Copy/.test(t)), items);
	check("the menu of the tag after", items.some(t => /Theorem|Numbered/.test(t)), items);
	await p.page.keyboard.press("Escape");
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The preferences of the compact interface: a dialog of their size (not
// the whole window, nor a tool of the panel)
test("the preferences in a dialog of their size", async p => {
	await p.open("ui=compact");
	await p.newDocument();
	await p.scheme("(open-preferences)");
	await p.dialog("User preferences");
	const r = await p.box(".tau-dialog");
	const size = await p.page.evaluate(() => [window.innerWidth, window.innerHeight]);
	check("not the whole window", r.w < 0.8 * size[0] && r.h < size[1] - 40, [r, size]);
	check("inside the window", r.x >= 0 && r.y >= 0 && r.x + r.w <= size[0] && r.y + r.h <= size[1], [r, size]);
	check("not in the panel", await p.page.$eval("#tau-panel", e => e.hidden));
	await p.page.click(".tau-dialog-close");
	await p.until("closed", async () => (await p.count(".tau-dialog")) === 0);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The compact interface is the default of the page; the menu of Tau
// switches to the classic one (the menu bar and the icon bars) and back,
// kept in the storage of the browser
test("the compact interface by default, the classic one in the menu of Tau", async p => {
	await p.open("ui="); // (an address which asks for no interface)
	check("compact by default", await p.page.evaluate(() => document.body.classList.contains("tau-compact")));
	const choose = async label => {
		await p.page.click("#tau-app");
		await p.until("the menu of Tau", async () => (await p.page.$$eval(".tau-app-menu .tau-entry", l => l.map(e => e.textContent))).some(t => t.startsWith(label)));
		const b = await p.page.evaluateHandle(l => [...document.querySelectorAll(".tau-app-menu .tau-entry")].find(e => e.textContent.startsWith(l)), label);
		await Promise.all([p.page.waitForNavigation({ waitUntil: "load" }), b.click()]);
		await p.until("the page starts again", () => p.page.evaluate(() => !!(window.tau && tau.state.started)), 90000);
	};
	await choose("Use the classic interface");
	check("the classic interface", await p.page.evaluate(() => !document.body.classList.contains("tau-compact") && getComputedStyle(document.getElementById("tau-menu")).display !== "none"));
	check("no ui in the address", !/[?&]ui=/.test(await p.page.evaluate(() => location.search)));
	await choose("Use the compact interface");
	check("compact again", await p.page.evaluate(() => document.body.classList.contains("tau-compact")));
});

// Around the pages, the view takes the colours of the page: dark with
// ?theme=dark, the grey of TeXmacs with ?theme=light (tau_theme)
test("the colour around the pages follows the theme", async p => {
	const around = async () => {
		const c = await p.box(".tau-pane .tau-canvas");
		const png = await p.page.screenshot({ clip: { x: c.x + 4, y: c.y + c.h / 2, width: 6, height: 6 }, encoding: "base64" });
		return p.page.evaluate(async png => {
			const b = await createImageBitmap(await (await fetch("data:image/png;base64," + png)).blob());
			const cv = new OffscreenCanvas(b.width, b.height), g = cv.getContext("2d");
			g.drawImage(b, 0, 0);
			const d = g.getImageData(1, 1, 1, 1).data;
			return (d[0] + d[1] + d[2]) / 3;
		}, png);
	};
	for (const [theme, ok] of [["dark", v => v < 60], ["light", v => v > 130 && v < 190]]) {
		await p.open("theme=" + theme);
		await p.newDocument();
		// (a narrow document, so that the view shows the grey at its left)
		await p.until("the colour around the page, " + theme, async () => ok(await around()), 15000);
	}
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The icon set of the preferences changes the icons of the page at once
// (tau-follow-icon-set): the files of the icons of the bars are those of
// the set chosen
test("the icon set changes the icons at once", async p => {
	await p.open();
	await p.newDocument();
	const files = () => p.page.evaluate(() => {
		const l = [];
		for (const img of document.querySelectorAll("#tau-icons-0 img, #tau-icons-1 img")) l.push(img.getAttribute("src") || "");
		return l;
	});
	await p.until("the icons of the bars", async () => (await files()).length > 5);
	const before = await files();
	await p.scheme('(set-preference "icon set" "lucide")');
	await p.until("other icons, of the set Lucide", async () => {
		const now = await files();
		return now.length > 5 && now.join() !== before.join();
	}, 20000);
	await p.scheme('(set-preference "icon set" "monochrome")');
	const lucide = await files();
	await p.until("other icons again, monochrome", async () => {
		const now = await files();
		return now.length > 5 && now.join() !== lucide.join();
	}, 20000);
	await p.scheme('(set-preference "icon set" "neo-classical")');
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The icon set chosen in the dialog of the preferences: the icons of the
// strip change, and those of the dialog too, which is described again
// (tau-dialogs-again, menu-serial.scm)
test("the icon set chosen in the preferences changes the icons of the dialog", async p => {
	await p.open("ui=compact");
	await p.newDocument();
	const icons = sel => p.page.evaluate(sel => [...document.querySelectorAll(sel)].map(i => i.getAttribute("src") || "").join(), sel);
	await p.until("the icons of the strip", async () => (await icons("#tau-icons-1 img")).length > 0);
	const strip = await icons("#tau-icons-1 img");
	await p.scheme("(open-preferences)");
	await p.dialog("User preferences");
	await p.until("the icons of the tabs", async () => (await icons(".tau-dialog .tau-tab img")).length > 0);
	const tabs = await icons(".tau-dialog .tau-tab img");
	const pick = value => p.page.evaluate(value => {
		const cell = Array.from(document.querySelectorAll(".tau-dialog .tau-aligned-left")).find(e => e.textContent.includes("Icon set"));
		const select = cell && cell.nextElementSibling.querySelector("select");
		if (!select) return null;
		if (value === null) return select.value;
		select.value = value; select.dispatchEvent(new Event("change", { bubbles: true }));
		return select.value;
	}, value);
	// (another set than the one of the home, which a test before may have
	// changed)
	const was = await pick(null);
	const other = was === "Lucide" ? "Monochrome" : "Lucide";
	check("the icon set in the dialog", (await pick(other)) === other, was);
	await p.until("other icons in the strip", async () => (await icons("#tau-icons-1 img")) !== strip, 20000);
	await p.until("other icons in the dialog", async () => {
		const now = await icons(".tau-dialog .tau-tab img");
		return now.length > 0 && now !== tabs;
	}, 20000);
	check("one dialog", (await p.count(".tau-dialog")) === 1);
	check("the choice shown", await p.page.evaluate(() => {
		const cell = Array.from(document.querySelectorAll(".tau-dialog .tau-aligned-left")).find(e => e.textContent.includes("Icon set"));
		return cell.nextElementSibling.querySelector("select").value;
	}) === other);
	await pick(was);
	await sleep(1000);
	await p.page.click(".tau-dialog-close");
	await p.until("closed", async () => (await p.count(".tau-dialog")) === 0);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The strip of the compact interface in a drawing, a session and the
// source: the buttons of each, the panel of a drawing with its properties
test("the strips of the compact interface in a drawing, a session and the source", async p => {
	await p.open("ui=compact");
	await p.newDocument();
	const labels = () => p.page.$$eval("#tau-icons-1 .tau-strip-label", l => l.map(e => e.textContent));
	const strip = async (what, names, absent) => {
		await p.until("the strip " + what, async () => {
			const l = await labels();
			return names.every(n => l.includes(n)) && !absent.some(n => l.includes(n));
		}, 15000).catch(async e => { throw new Error(e.message + ": " + JSON.stringify(await labels())); });
	};
	await strip("of text", ["Section"], []);
	// a drawing
	await p.scheme("(make-graphics)");
	await strip("of a drawing", ["Line", "Polygon", "Curve", "Circle", "Text", "Shapes", "Select", "Arrange", "Grid", "Canvas", "Done"], ["Section"]);
	await p.page.click(".tau-panel-toggle").catch(() => {});
	await p.until("the properties of the drawing in the panel", async () => p.page.evaluate(() => {
		const panel = document.getElementById("tau-panel");
		return panel && !panel.hidden && /Snap/.test(panel.innerText);
	}), 15000).catch(async e => { throw new Error(e.message + ": " + await p.page.evaluate(() => (document.getElementById("tau-panel") || {}).innerText)); });
	await p.page.click(".tau-panel-toggle").catch(() => {});
	// Done: back in text
	await p.scheme("(graphics-exit-right)");
	await strip("of text after the drawing", ["Section"], ["Line"]);
	// a session of Scheme
	await p.scheme('(make-session "scheme" "default")');
	await strip("of a session", ["Run all", "Session", "Options"], ["Section"]);
	check("no Stop for Scheme", !(await labels()).includes("Stop"));
	// the source (of a style or a package: the mode src of the document)
	await p.scheme('(begin (go-end) (insert-return) (init-env "mode" "src"))');
	await strip("of the source", ["Macro", "Variable", "Flow", "Operation", "Activate", "Layout"], ["Run all"]);
	// the remote tool: one button, Remote, which opens the Remote menu
	await p.scheme('(init-env "mode" "text")');
	await strip("of text again", ["Section"], ["Remote"]);
	await p.scheme('(set-preference "remote tool" "on")');
	await strip("with Remote", ["Section", "Remote"], []);
	const remote = await p.page.evaluateHandle(() => [...document.querySelectorAll("#tau-icons-1 .tau-entry")].find(b => (b.textContent || "").includes("Remote")));
	await remote.click();
	await p.until("the Remote menu", async () => (await p.page.$$eval(".tau-popup .tau-entry", l => l.map(e => e.textContent.trim()))).some(t => /^Login/.test(t)), 15000)
		.catch(async e => { throw new Error(e.message + ": " + JSON.stringify(await p.page.$$eval(".tau-popup .tau-entry", l => l.map(e => e.textContent.trim())))); });
	await p.page.keyboard.press("Escape");
	await p.scheme('(set-preference "remote tool" "off")');
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The end of the footer of the compact interface: the words of the
// document (counted when the core is idle) or of the selection, and the
// zoom, with its buttons and its menu
test("the words and the zoom in the footer of the compact interface", async p => {
	await p.open("ui=compact");
	await p.newDocument();
	const doc = () => p.page.$$eval("#tau-footer-doc .tau-entry", l => l.map(e => e.textContent.replace(/[▸▾▴]/g, "").trim()));
	await p.until("the end of the footer", async () => (await doc()).some(t => /^\d+%$/.test(t)), 20000)
		.catch(async e => { throw new Error(e.message + ": " + JSON.stringify(await doc())); });
	check("in view", await p.page.$eval("#tau-footer-doc", e => e.getBoundingClientRect().width > 40));
	await p.type("one two three four five");
	await p.until("five words", async () => (await doc()).includes("5 words"), 15000)
		.catch(async e => { throw new Error(e.message + ": " + JSON.stringify(await doc())); });
	await p.type(" six");
	await p.until("six words", async () => (await doc()).includes("6 words"), 15000)
		.catch(async e => { throw new Error(e.message + ": " + JSON.stringify(await doc())); });
	await p.scheme("(select-all)");
	await p.until("the words of the selection", async () => (await doc()).includes("6 words selected"), 15000)
		.catch(async e => { throw new Error(e.message + ": " + JSON.stringify(await doc())); });
	await p.scheme("(selection-cancel)");
	// the zoom: + and - and the menu
	const zoom = async () => (await doc()).find(t => /^\d+%$/.test(t));
	const before = await zoom();
	const click = async text => {
		const b = await p.page.evaluateHandle(t => [...document.querySelectorAll("#tau-footer-doc .tau-entry")].find(e => e.textContent.trim() === t), text);
		await b.click();
	};
	await click("+");
	await p.until("zoomed in", async () => { const z = await zoom(); return z && parseInt(z) > parseInt(before); }, 15000);
	await click("-");
	await p.until("zoomed back", async () => (await zoom()) === before, 15000);
	// a menu of a tag stays open when the room of the tags changes (the
	// words at the right of the footer change it, when they are counted):
	// the room is told to the core, which sends the tags again, only when
	// the menu closes (chrome.mjs)
	await p.scheme("(begin (make 'strong) (insert \"bold\"))");
	await footerMenu(p, "#tau-footer-path .tau-submenu", "strong", 2);
	await p.page.evaluate(() => {
		const w = window.tau.worker, post = w.postMessage.bind(w);
		window.budgets = [];
		w.postMessage = (m, ...r) => { if (m && m.t === "footer-budget") window.budgets.push(m.n); return post(m, ...r); };
	});
	const room = () => p.page.$eval("#tau-footer-path", e => e.clientWidth);
	const narrow = await room();
	await p.page.$eval("#tau-footer-env", e => { e.style.display = "none"; });
	await p.until("more room for the tags", async () => (await room()) > narrow + 100, 5000)
		.catch(async e => { throw new Error(e.message + ": " + narrow + " " + await room()); });
	await sleep(1500);
	check("the menu of the tag stays open", (await p.count(".tau-popup")) > 0);
	check("the room is not told while it is open", (await p.page.evaluate(() => window.budgets.length)) === 0, await p.page.evaluate(() => window.budgets));
	await p.key("Escape");
	await p.until("the room told when the menu closes", () => p.page.evaluate(() => window.budgets.length === 1), 5000);
	await p.page.$eval("#tau-footer-env", e => { e.style.display = ""; });
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

// The paper of the documents in the dark: dark on the screen (the theme of
// dark documents added to the style which the editor typesets with), not
// in the document nor in what is exported; the preference "dark paper"
// turns it off; in the light, the paper is white
test("the paper is dark on the screen in the dark", async p => {
	const paper = async () => {
		const c = await p.box(".tau-pane .tau-canvas");
		const png = await p.page.screenshot({ clip: { x: c.x + c.w / 2, y: c.y + 50, width: 6, height: 6 }, encoding: "base64" });
		return p.page.evaluate(async png => {
			const b = await createImageBitmap(await (await fetch("data:image/png;base64," + png)).blob());
			const cv = new OffscreenCanvas(b.width, b.height), g = cv.getContext("2d");
			g.drawImage(b, 0, 0);
			const d = g.getImageData(1, 1, 1, 1).data;
			return (d[0] + d[1] + d[2]) / 3;
		}, png);
	};
	const said = async expr => {
		await p.forget();
		await p.scheme(`(set-message (object->string ${expr}) "")`);
		await sleep(400);
		return (await p.got("footer")).map(m => m.text).join(" ");
	};
	// in the light, a white paper (first: a document with text keeps the
	// page from going elsewhere)
	await p.open("theme=light");
	await p.newDocument();
	await p.until("a white paper in the light", async () => (await paper()) > 200, 20000)
		.catch(async e => { throw new Error(e.message + ": " + await paper()); });
	await p.open("theme=dark");
	await p.newDocument();
	await p.type("Some text on the paper.");
	await p.until("a dark paper", async () => (await paper()) < 80, 20000)
		.catch(async e => { throw new Error(e.message + ": " + await paper()); });
	check("the document keeps its style", !/dark-mode/.test(await said("(get-style-list)")), await said("(get-style-list)"));
	// an export: the screen stays dark
	await p.scheme('(print-to-file (url-append (url-temp-dir) "dark-paper.pdf"))');
	await sleep(2000);
	await p.until("still a dark paper after an export", async () => (await paper()) < 80, 20000)
		.catch(async e => { throw new Error(e.message + ": " + await paper()); });
	// the preference off: white paper
	await p.scheme('(set-preference "dark paper" "off")');
	await p.until("a white paper with the preference off", async () => (await paper()) > 200, 20000)
		.catch(async e => { throw new Error(e.message + ": " + await paper()); });
	await p.scheme('(set-preference "dark paper" "on")');
	await p.until("dark again", async () => (await paper()) < 80, 20000);
	check("no error of the core", (await p.errors()).length === 0, await p.errors());
});

if (shots) fs.mkdirSync(shots, { recursive: true });

let failed = 0, ran = 0;
for (const t of tests) {
	if (only && !t.name.includes(only)) continue;
	ran++;
	const page = await browser.newPage();
	const errors = [];
	page.on("pageerror", e => errors.push(String(e)));
	const start = Date.now();
	let problem = null;
	try {
		const p = new Page(page, `http://127.0.0.1:${port}/index.html`);
		await t.run(p);
		// (the pictures of the documentation come from another site, which
		// the browser refuses: not an error of the page)
		const real = errors.filter(e => !/Cross-Origin/.test(e) && !(p.expected || []).some(re => re.test(e)));
		if (real.length) problem = "an error of the page: " + real[0].slice(0, 300);
	} catch (error) {
		problem = error instanceof Failure ? error.message : String(error && error.stack || error).slice(0, 600);
	}
	if (shots) try { await page.screenshot({ path: path.join(shots, t.name.replace(/\W+/g, "-") + ".png") }); } catch (error) {}
	await page.close();
	const time = ((Date.now() - start) / 1000).toFixed(1) + " s";
	if (problem) { failed++; console.log(`browser: FAILED ${t.name} (${time}): ${problem}`); }
	else console.log(`browser: ${t.name} (${time})`);
}
await browser.close();
if (server && server.close) server.close();
console.log(failed ? `browser: ${failed} of ${ran} tests failed` : `browser: ${ran} tests pass`);
process.exit(failed ? 1 : 0);
