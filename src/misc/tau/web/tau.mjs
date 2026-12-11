// The page of Tau (docs/tau-design.md). The core runs in a worker
// (tau-worker.js). The page shows its views: each window of the core is a
// pane here, with the documents as tabs and a canvas for the view which
// the window shows. This module tells the core the places of the views,
// the keys and the pointer, draws the pixels it sends, and looks after
// what belongs to the browser: the clipboard and the files of the user.

import * as chrome from "./chrome.mjs";
import * as commands from "./commands.mjs";
import * as app from "./app.mjs";
import * as files from "./files.mjs";
import { makeGLSurface } from "./gl.mjs";
import { translate, makeLayout, learn, askLayout, browserKey, pasteKey, commandLetter } from "./keys.mjs";

const panesElement = document.getElementById("tau-panes");
const statusLine = document.getElementById("status");
const params = new URLSearchParams(location.search);
const verbose = params.has("log");

// ?arg=... is a document to open (a path under /texmacs or /home/tau)
const worker = new Worker("tau-worker.js" + location.search);
// What the wheel and the pointer say comes faster than the core may
// answer: a step of a list which is typeset again takes it a tenth of a
// second, and steps which wait in a queue are each done in turn, long
// after the hand stopped. So one such message is with the core at a time
// (the worker says when it is done with it: a ping sent after it comes
// back); what comes meanwhile is added up (the wheel) or replaces what
// waited (the pointer, a size), and goes when the core is free. Any other message
// first sends what waits, so that the order is kept.
let pacing = false, paceId = 0;
const held = new Map(); // what waits: "scroll:<view>" or "move:<view>" -> message
function paced(m) {
	if (m.t === "scroll") return "scroll:" + m.view;
	if (m.t === "mouse" && m.kind === "move") return "move:" + m.view;
	// (a size of a canvas too: dragging the line between two panes makes
	// one at each step, each a whole view to draw; the last one waits, and
	// the canvas shows only what is drawn for its last place)
	if (m.t === "place") return "place:" + m.view;
	return null;
}
function sendHeld() {
	for (const m of held.values()) worker.postMessage(m);
	held.clear();
}
function pace() {
	pacing = true;
	worker.postMessage({ t: "ping", id: "pace" + (++paceId) });
}
function paceDone(id) {
	if (id !== "pace" + paceId) return;
	pacing = false;
	if (held.size) { sendHeld(); pace(); }
}
const send = message => {
	const key = paced(message);
	if (!key) { sendHeld(); worker.postMessage(message); return; }
	if (!pacing) { worker.postMessage(message); pace(); return; }
	const waits = held.get(key);
	if (waits && message.t === "scroll") { waits.dx += message.dx; waits.dy += message.dy; waits.x = message.x; waits.y = message.y; }
	else held.set(key, { ...message });
};

const panes = new Map();  // number of a window of the core -> pane
let active = null;        // the pane which has the keyboard, or had it last
let buffers = [];         // the documents: { name, title, modified }

let leaving = false;   // the page is left on purpose: nothing is asked

// the icon of Tau at the top left, with its menu, and the panel of the
// loading (app.mjs)
let homeKept = false;
app.initApp({
	compact: () => compact,
	switchInterface: () => {
		try { localStorage.setItem(UI_KEY, compact ? "classic" : "compact"); } catch (e) {}
		// (an address which asks for one interface asks no more)
		const u = new URL(location.href);
		u.searchParams.delete("ui");
		leaving = true;
		location.replace(u.href);
	},
	homeKept: () => homeKept,
	nothingKept: params.has("nohome"),
	reload: () => { leaving = true; location.reload(); },
	forget: () => { leaving = true; send({ t: "forget-home" }); },
	files: () => files.browse(),
	backup: () => files.backup(),
	restore: () => files.restore()
});
app.progress({ what: "" });

// A file dropped beside the views (on a bar, the tabs, the footer) is not
// opened by the browser in place of Tau: only the views and the panel of
// the files take what is dropped
document.addEventListener("dragover", event => event.preventDefault());
document.addEventListener("drop", event => event.preventDefault());

// for tests and for the console
const state = { started: false, paints: 0, downloads: [], get view() { return active ? active.view : 0; } };
window.tau = { state, send, worker, panes, files, fs: (op, args, transfer) => fsRequest(op, args, transfer), get active() { return active; } };
chrome.init({ send, afterAction: () => active && focusView(active), makeView: node => makeView(node), keyName: event => keyName(event) });

// The compact interface (?ui=compact; docs/tau-design.md, "A compact
// interface"), being made step by step: the menu bar behind one button,
// the main and the mode icon bars in one row, the bar of the focus in a
// panel at the right of the views, opened on demand
// The colour around the pages in the views is the core's: it is told
// whether the page is dark (the colours of the system, or ?theme=dark or
// light: index.html), when it starts and when the system changes them
const darkQuery = window.matchMedia ? window.matchMedia("(prefers-color-scheme: dark)") : null;
function pageIsDark() {
	const c = document.documentElement.classList;
	if (c.contains("tau-dark")) return true;
	if (c.contains("tau-light")) return false;
	return !!(darkQuery && darkQuery.matches);
}
function sendTheme() { send({ t: "theme", dark: pageIsDark() }); }
if (darkQuery && darkQuery.addEventListener) darkQuery.addEventListener("change", () => { if (state.started) sendTheme(); });

// (the compact interface is the default; the present one of TeXmacs, with
// its menu bar and icon bars, is chosen in the menu of Tau, kept in the
// storage of the browser, or asked for by ?ui=classic; ?ui=compact too)
const UI_KEY = "tau-interface";
const compact = (() => {
	const asked = params.get("ui");
	if (asked === "compact" || asked === "classic") return asked === "compact";
	try { return localStorage.getItem(UI_KEY) !== "classic"; } catch (e) { return true; }
})();
if (compact) {
	document.body.classList.add("tau-compact");
	const top = document.getElementById("tau-top");
	const menus = el("div", "tau-bar tau-compact-menu");
	const button = el("button", "tau-entry", "☰");
	button.type = "button";
	button.title = "Menus";
	button.setAttribute("aria-label", "Menus");
	menus.append(button);
	top.insertBefore(menus, document.getElementById("tau-menu"));
	chrome.menuButton(button);
	const tools = el("div", "tau-bar tau-compact-tools");
	const toggle = el("button", "tau-entry tau-panel-toggle", "Properties");
	toggle.type = "button";
	toggle.title = "The properties of what is at the cursor";
	toggle.setAttribute("aria-pressed", "false");
	tools.append(toggle);
	top.append(tools);
	// (one row: the strip of the core between the button of the menus and
	// the search, which is a button until it is used: commands.mjs)
	top.insertBefore(document.getElementById("tau-icons-1"), tools);
	const panel = el("div", "tau-panel");
	panel.id = "tau-panel";
	panel.hidden = true;
	// (the menu of the panel, then the tools at the right, which the format
	// dialogs open there in the compact interface: tm-modes.scm; the panel
	// opens when one comes)
	const tools0 = document.getElementById("tau-side-0");
	panel.append(el("div", "tau-panel-title", "Properties"), document.getElementById("tau-icons-2"), tools0);
	document.getElementById("tau-middle").append(panel);
	new MutationObserver(() => {
		if (!tools0.hidden && tools0.firstElementChild && panel.hidden) {
			panel.hidden = false;
			toggle.setAttribute("aria-pressed", "true");
		}
	}).observe(tools0, { attributes: true, childList: true });
	commands.init({ send, afterAction: () => active && focusView(active) });
	toggle.addEventListener("click", () => {
		panel.hidden = !panel.hidden;
		toggle.setAttribute("aria-pressed", String(!panel.hidden));
		if (active) focusView(active);
	});
}

function setStatus(text) { statusLine.textContent = text; }

function el(tag, className, text) {
	const e = document.createElement(tag);
	if (className) e.className = className;
	if (text !== undefined) e.textContent = text;
	return e;
}

const isMac = /Mac|iPhone|iPad/.test(navigator.platform);
const traceKeys = params.has("trace-keys");

// The pointer: positions in pixels of the canvas; the modifiers as TeXmacs
// counts them (buttons 1, 2, 4; Shift 256, Control 1024, Alt 2048, Meta 4096)
const BUTTONS = ["left", "middle", "right"];
function mods(event) {
	return (event.buttons & 1 ? 1 : 0) | (event.buttons & 4 ? 2 : 0) | (event.buttons & 2 ? 4 : 0) |
		(event.shiftKey ? 256 : 0) | (event.ctrlKey ? 1024 : 0) |
		(event.altKey ? 2048 : 0) | (event.metaKey ? 4096 : 0);
}

// ---------------------------------------------------------------------------
// A pane: a window of the core, its tabs and the canvas of its view
// ---------------------------------------------------------------------------

function makePane(windowNumber) {
	const pane = {
		window: windowNumber,
		view: 0,       // the number of the view which is shown
		place: 0,      // the number of the last place sent
		buffer: "",    // the name of the document which is shown
		element: el("div", "tau-pane"),
		tabs: el("div", "tau-doc-tabs"),
		canvas: el("canvas", "tau-canvas"),
		extents: { width: 0, height: 0 }, scroll: { x: 0, y: 0 }
	};
	const holder = el("div", "tau-view");
	holder.append(pane.canvas);
	// (?coregl&direct: drawn by the worker on the canvas behind the panes)
	pane.direct = !!directCanvas;
	pane.element.append(pane.tabs, holder);
	panesElement.append(pane.element);
	panes.set(windowNumber, pane);
	layoutPanes();
	attachView(pane, true);
	addScrollbars(pane, holder);
	// a file which is dropped on a pane is opened there
	pane.canvas.addEventListener("dragover", event => { event.preventDefault(); event.dataTransfer.dropEffect = "copy"; });
	pane.canvas.addEventListener("drop", event => {
		event.preventDefault();
		focusView(pane);
		if (!event.dataTransfer) return;
		const rect = pane.canvas.getBoundingClientRect(), density = window.devicePixelRatio || 1;
		const x = Math.round((event.clientX - rect.left) * density), y = Math.round((event.clientY - rect.top) * density);
		files.dropOnView(event.dataTransfer, paths => send({ t: "drop", view: pane.view, x, y, paths }))
			.catch(error => console.error("Tau: the drop failed", error));
	});
	return pane;
}

// The scroll bars of a pane: where the view is in its document, which the
// core tells with what it draws. A thumb is dragged, a click beside it
// moves by what is seen; the core scrolls, the bars follow.
function addScrollbars(pane, holder) {
	const bars = {};
	for (const axis of ["y", "x"]) {
		const track = el("div", "tau-scroll tau-scroll-" + axis), thumb = el("div", "tau-thumb");
		track.append(thumb);
		holder.append(track);
		bars[axis] = { track, thumb };
		const vertical = axis === "y";
		const size = () => vertical ? pane.canvas.height : pane.canvas.width;       // what is seen
		const whole = () => vertical ? pane.extents.height : pane.extents.width;   // the document
		const length = () => vertical ? track.clientHeight : track.clientWidth;
		const thumbLength = () => Math.max(24, length() * size() / Math.max(whole(), 1));
		const by = d => {
			d = Math.round(d);
			if (d) send({ t: "scroll", view: pane.view, dx: vertical ? 0 : d, dy: vertical ? d : 0 });
		};
		thumb.addEventListener("pointerdown", event => {
			event.preventDefault();
			event.stopPropagation();
			thumb.setPointerCapture(event.pointerId);
			track.classList.add("tau-dragging");
			const start = vertical ? event.clientY : event.clientX;
			const from = pane.scroll[axis];
			let asked = from;
			const move = e => {
				const room = length() - thumbLength();
				if (room <= 0) return;
				const d = ((vertical ? e.clientY : e.clientX) - start) / room * (whole() - size());
				const to = Math.max(0, Math.min(whole() - size(), from + d));
				by(to - asked);
				asked += Math.round(to - asked);
			};
			const up = () => {
				track.classList.remove("tau-dragging");
				thumb.removeEventListener("pointermove", move);
				thumb.removeEventListener("pointerup", up); thumb.removeEventListener("pointercancel", up);
			};
			thumb.addEventListener("pointermove", move);
			thumb.addEventListener("pointerup", up);
			thumb.addEventListener("pointercancel", up);
		});
		track.addEventListener("pointerdown", event => {
			if (event.target !== track) return;
			event.preventDefault();
			const r = thumb.getBoundingClientRect();
			const before = vertical ? event.clientY < r.top : event.clientX < r.left;
			by((before ? -0.9 : 0.9) * size());
		});
	}
	pane.showScroll = () => {
		for (const axis of ["y", "x"]) {
			const { track, thumb } = bars[axis], vertical = axis === "y";
			const size = vertical ? pane.canvas.height : pane.canvas.width;
			const whole = vertical ? pane.extents.height : pane.extents.width;
			const needed = whole > size + 2;
			track.hidden = !needed;
			if (!needed) continue;
			const length = vertical ? track.clientHeight : track.clientWidth;
			const t = Math.max(24, length * size / whole);
			const at = (length - t) * Math.max(0, Math.min(1, pane.scroll[axis] / (whole - size)));
			thumb.style[vertical ? "height" : "width"] = t + "px";
			thumb.style.transform = vertical ? `translateY(${at}px)` : `translateX(${at}px)`;
		}
	};
}

// A view in a dialog or in a tool (chrome.mjs): a canvas of the size which
// the core wishes, or of its container. It is a view as that of a pane;
// one which only shows a document does not take the keyboard.
const embedded = new Map(); // number of a view -> what shows it

function makeView(node) {
	const target = { view: node.view, place: 0, canvas: el("canvas", "tau-embedded"), passive: !node.input };
	if (node.width > 0 && node.height > 0) {
		target.canvas.style.width = node.width + "px";
		target.canvas.style.height = node.height + "px";
	} else target.canvas.classList.add("tau-fill");
	for (const [view, t] of embedded) if (!t.canvas.isConnected && t.seen) { t.observer.disconnect(); embedded.delete(view); }
	// (a dialog which is shown again makes a new canvas for its view: the
	// one it replaces, still in the page at this moment, is watched no more)
	const before = embedded.get(node.view);
	if (before) before.observer.disconnect();
	embedded.set(node.view, target);
	attachView(target);
	return target.canvas;
}

function targetOf(view) {
	for (const pane of panes.values()) if (pane.view === view) return pane;
	return embedded.get(view) || null;
}

// What a canvas which shows a view does: it tells the core its place, the
// keys and the pointer. target has the canvas and the number of its view.
function attachView(target, pane) {
	const canvas = target.canvas;
	target.surface = target.direct ? directSurface(canvas)
		: pane && useGL && makeGLSurface(canvas, glShared, () => target.sendPlace())
		|| (pane ? pairSurface(canvas) : canvasSurface(canvas));

	// The place: the size of the canvas in pixels of the screen. Each place
	// has a number, which the core repeats with what it draws for it.
	target.sendPlace = () => {
		if (!target.view || !canvas.isConnected) return;
		target.seen = true;
		const density = window.devicePixelRatio || 1;
		const width = Math.max(1, Math.round(canvas.clientWidth * density));
		const height = Math.max(1, Math.round(canvas.clientHeight * density));
		target.place++;
		send({ t: "place", view: target.view, width, height, density, place: target.place });
		if (target.direct) sendLayout();
	};
	target.observer = new ResizeObserver(target.sendPlace);
	target.observer.observe(canvas);
	// (a view which only shows a document takes the pointer, as the boxes
	// of the other ports do: what is under it is entered, left, clicked,
	// an action or a link; not the keyboard, and the wheel scrolls what is
	// around it)
	if (!target.passive) canvas.classList.add("tau-editable");

	const sendMouse = (kind, event) => {
		if (!target.view) return;
		const rect = canvas.getBoundingClientRect(), density = window.devicePixelRatio || 1;
		send({
			t: "mouse", view: target.view, kind,
			x: Math.round((event.clientX - rect.left) * density),
			y: Math.round((event.clientY - rect.top) * density),
			mods: mods(event),
			// (when it happened: the core may come to it much later)
			at: performance.timeOrigin + event.timeStamp
		});
	};
	// (a click on the canvas would take the keyboard from its text area)
	canvas.addEventListener("mousedown", event => event.preventDefault());
	// One pointer at a time (a second finger is not a second mouse). A
	// press is always released: when the browser takes the pointer away
	// (pointercancel), the core is told the button came up. A finger which
	// moves scrolls the view; one which does not is a click.
	let pressed = null;   // the button which is down, for the core
	let touch = null;     // a finger on the canvas: { x, y, moved }
	const TAP = 8;        // (how far a finger may move and still click)
	const release = event => {
		if (pressed === null) return;
		sendMouse("release-" + pressed, event);
		pressed = null;
	};
	canvas.addEventListener("pointerdown", event => {
		if (!event.isPrimary) return;
		if (!target.passive) focusView(target);
		canvas.setPointerCapture(event.pointerId);
		event.preventDefault();
		if (event.pointerType === "touch") { touch = { x: event.clientX, y: event.clientY, moved: false }; return; }
		pressed = BUTTONS[event.button] || "left";
		sendMouse("press-" + pressed, event);
	});
	canvas.addEventListener("pointerup", event => {
		if (!event.isPrimary) return;
		if (touch) {
			const tap = !touch.moved;
			touch = null;
			if (tap) { sendMouse("press-left", event); sendMouse("release-left", event); }
			return;
		}
		release(event);
	});
	const lost = event => { if (event.isPrimary) { touch = null; release(event); } };
	canvas.addEventListener("pointercancel", lost);
	canvas.addEventListener("lostpointercapture", lost);
	// (The moves are paced by send: the last one waits while the core works,
	// and a press or a release sends it first. They were kept for the next
	// frame before, and a move from before a press then came after it, with
	// no button: the core took it for the release, and the release which
	// followed for a second click.)
	canvas.addEventListener("pointermove", event => {
		if (!event.isPrimary) return;
		if (!touch) { sendMouse("move", event); return; }
		if (!touch.moved && Math.hypot(event.clientX - touch.x, event.clientY - touch.y) < TAP) return;
		touch.moved = true;
		if (!target.view || target.passive) return;
		// (the document follows the finger: it goes up when the finger does)
		const density = window.devicePixelRatio || 1;
		const dx = Math.round((touch.x - event.clientX) * density), dy = Math.round((touch.y - event.clientY) * density);
		touch.x = event.clientX; touch.y = event.clientY;
		const rect = canvas.getBoundingClientRect();
		if (dx || dy) send({ t: "scroll", view: target.view, dx, dy,
			x: Math.round((event.clientX - rect.left) * density), y: Math.round((event.clientY - rect.top) * density) });
	});
	canvas.addEventListener("contextmenu", event => event.preventDefault());

	// The wheel scrolls the view; send adds up the steps which come while
	// the core works
	if (target.passive) return;
	let wheelX = 0, wheelY = 0; // (the fractions of a pixel which were not sent)
	canvas.addEventListener("wheel", event => {
		event.preventDefault();
		if (!target.view) return;
		const density = window.devicePixelRatio || 1;
		const unit = event.deltaMode === 1 ? 32 : event.deltaMode === 2 ? canvas.clientHeight : 1;
		wheelX += event.deltaX * unit * density;
		wheelY += event.deltaY * unit * density;
		const dx = Math.trunc(wheelX), dy = Math.trunc(wheelY);
		if (!dx && !dy) return;
		wheelX -= dx; wheelY -= dy;
		// (with the place of the pointer, for an editor which takes the wheel)
		const rect = canvas.getBoundingClientRect();
		send({ t: "scroll", view: target.view, dx, dy,
			x: Math.round((event.clientX - rect.left) * density), y: Math.round((event.clientY - rect.top) * density) });
	}, { passive: false });
}

// The tools at the sides of the views are made wider or narrower by their
// edge towards the views
for (const [id, sign] of [["tau-side-0", -1], ["tau-side-1", 1]]) {
	const tool = document.getElementById(id), grip = el("div", "tau-tool-grip");
	if (!tool) continue;
	tool.parentElement.insertBefore(grip, sign < 0 ? tool : tool.nextSibling);
	new MutationObserver(() => { grip.hidden = tool.hidden || !tool.firstElementChild; }).observe(tool, { attributes: true, childList: true });
	grip.hidden = true;
	grip.addEventListener("pointerdown", event => {
		event.preventDefault();
		grip.setPointerCapture(event.pointerId);
		const x0 = event.clientX, w0 = tool.offsetWidth;
		const move = e => { tool.style.width = Math.max(160, Math.min(window.innerWidth * 0.6, w0 + sign * (e.clientX - x0))) + "px"; };
		const up = () => { grip.removeEventListener("pointermove", move); grip.removeEventListener("pointerup", up); grip.removeEventListener("pointercancel", up); };
		grip.addEventListener("pointermove", move);
		grip.addEventListener("pointerup", up);
		grip.addEventListener("pointercancel", up);
	});
}

// The panes share the width; the line between two of them is dragged to
// give more of it to one. Their shares are kept as they are when a pane
// comes or goes.
function layoutPanes() {
	for (const d of panesElement.querySelectorAll(".tau-divider")) d.remove();
	const list = Array.from(panesElement.querySelectorAll(".tau-pane"));
	list.slice(1).forEach((right, i) => {
		const left = list[i], divider = el("div", "tau-divider");
		panesElement.insertBefore(divider, right);
		divider.addEventListener("pointerdown", event => {
			event.preventDefault();
			divider.setPointerCapture(event.pointerId);
			divider.classList.add("tau-dragging");
			const x0 = event.clientX, w1 = left.offsetWidth, w2 = right.offsetWidth;
			const g1 = Number(left.style.flexGrow || 1), g2 = Number(right.style.flexGrow || 1);
			const move = e => {
				const d = Math.max(80 - w1, Math.min(w2 - 80, e.clientX - x0));
				left.style.flexGrow = (g1 + g2) * (w1 + d) / (w1 + w2);
				right.style.flexGrow = (g1 + g2) * (w2 - d) / (w1 + w2);
			};
			const up = () => {
				divider.classList.remove("tau-dragging");
				divider.removeEventListener("pointermove", move);
				divider.removeEventListener("pointerup", up); divider.removeEventListener("pointercancel", up);
			};
			divider.addEventListener("pointermove", move);
			divider.addEventListener("pointerup", up);
			divider.addEventListener("pointercancel", up);
		});
		// a double click gives them the same width again
		divider.addEventListener("dblclick", () => {
			const g = (Number(left.style.flexGrow || 1) + Number(right.style.flexGrow || 1)) / 2;
			left.style.flexGrow = right.style.flexGrow = g;
		});
	});
}

function activate(pane) {
	if (active === pane) return;
	if (active) active.element.classList.remove("tau-active");
	active = pane;
	pane.element.classList.add("tau-active");
	showTitle();
}

function removePane(pane) {
	pane.observer.disconnect();
	pane.element.remove();
	panes.delete(pane.window);
	layoutPanes();
	if (directCanvas) sendLayout();
	if (active === pane) {
		active = null;
		const next = panes.values().next().value;
		if (next) focusView(next);
	}
}

function titleOf(name) {
	const b = buffers.find(b => b.name === name);
	return b ? b.title : name.replace(/^.*\//, "");
}

function showTitle() {
	document.title = active && active.buffer ? titleOf(active.buffer) + " – Tau" : "Tau";
}

// The tabs of a pane: the documents, the one which the pane shows marked
function showTabs(pane) {
	const list = buffers.slice();
	if (pane.buffer && !list.some(b => b.name === pane.buffer))
		list.push({ name: pane.buffer, title: titleOf(pane.buffer), modified: false });
	const ask = (what, name) => send({ t: "buffer", what, window: pane.window, name: name || "" });
	const tabs = list.map(b => {
		const tab = el("div", "tau-doc-tab" + (b.name === pane.buffer ? " tau-current" : ""));
		tab.title = b.name;
		const close = el("button", "tau-doc-close", "×");
		close.type = "button";
		close.title = "Close the document";
		close.addEventListener("click", event => { event.stopPropagation(); ask("close", b.name); });
		tab.append(el("span", "tau-doc-name", b.title + (b.modified ? " •" : "")), close);
		tab.addEventListener("click", () => { if (b.name !== pane.buffer) ask("switch", b.name); focusView(pane); });
		return tab;
	});
	const add = el("button", "tau-doc-button", "+");
	add.type = "button";
	add.title = "New document";
	add.addEventListener("click", () => { ask("new"); focusView(pane); });
	pane.tabs.replaceChildren(...tabs, add);
	if (panes.size > 1) {
		const close = el("button", "tau-doc-button tau-pane-close", "×");
		close.type = "button";
		close.title = "Close this pane";
		close.addEventListener("click", () => ask("close-window"));
		pane.tabs.append(el("span", "tau-glue"), close);
	}
	chrome.fit(pane.tabs);
}

// ---------------------------------------------------------------------------
// The keyboard
// ---------------------------------------------------------------------------
//
// A canvas cannot have the text of the keyboard: the browser composes (dead
// keys, the accents of a Mac, the input methods of Chinese, Japanese...)
// and pastes in an element which is edited only. So the keyboard of the
// views is one text area which is not seen, put where the cursor of the
// view is (the system shows the candidates of an input method there). The
// view which has the keyboard is the one this text area writes for.
//
// A key press is a key or text (keys.mjs): a key is sent by its name of
// TeXmacs, text is what comes into the text area, sent as it is. What is
// being composed is shown in the document (the "pre-edit" of TeXmacs).

const layout = makeLayout();
askLayout(layout);
let focused = null;   // the pane or the view in a dialog which has the keyboard
let composing = false;

const area = el("textarea", "tau-keyboard");
area.setAttribute("aria-label", "Document");
area.setAttribute("autocomplete", "off");
area.setAttribute("autocorrect", "off");
area.setAttribute("autocapitalize", "off");
area.spellcheck = false;
area.tabIndex = -1;
document.body.append(area);

function trace(...args) { if (traceKeys) console.log("keys:", ...args); }

// the text area at the cursor of the view which has the keyboard
function placeArea() {
	const t = focused;
	if (!t || !t.canvas.isConnected) return;
	const rect = t.canvas.getBoundingClientRect(), density = window.devicePixelRatio || 1;
	const c = t.caret || { x: 0, y: 0 };
	area.style.left = Math.max(0, Math.min(window.innerWidth - 4, rect.left + c.x / density)) + "px";
	area.style.top = Math.max(0, Math.min(window.innerHeight - 20, rect.top + c.y / density - 16)) + "px";
}

// give the keyboard to a view
function focusView(target) {
	if (!target || target.passive) return;
	if (focused !== target) {
		// (what was being composed for the other view is given up: its
		// pre-edit would stay there, and the text would come here)
		if (composing) {
			if (focused && focused.view) send({ t: "key", view: focused.view, key: "pre-edit:" });
			composing = false;
			area.value = "";
			area.blur();
		}
		if (focused && focused.view && document.activeElement === area)
			send({ t: "focus", view: focused.view, focus: false });
		focused = target;
		if (target.view && document.activeElement === area) send({ t: "focus", view: target.view, focus: true });
	}
	if (panes.get(target.window) === target) activate(target);
	placeArea();
	if (document.activeElement !== area) area.focus({ preventScroll: true });
}

area.addEventListener("focus", () => focused && focused.view && send({ t: "focus", view: focused.view, focus: true }));
area.addEventListener("blur", () => {
	// (a composition which is left does not end: the keys are not the
	// input method's any more)
	composing = false;
	if (focused && focused.view) send({ t: "focus", view: focused.view, focus: false });
});

function sendKey(key) {
	if (focused && focused.view) send({ t: "key", view: focused.view, key });
}
function sendText(text) {
	if (text && focused && focused.view) send({ t: "text", view: focused.view, text });
}

function keyEvent(event) {
	return { key: event.key, code: event.code, shiftKey: event.shiftKey, ctrlKey: event.ctrlKey,
		altKey: event.altKey, metaKey: event.metaKey,
		altGraph: !!(event.getModifierState && event.getModifierState("AltGraph")) };
}

// the name of a key for an input of the page which wants the keys (the
// search bar, chrome.mjs): its name, the character of a key which types
function keyName(event) {
	const r = translate(keyEvent(event), isMac, layout);
	return !r ? null : r.key ? r.key : [...event.key].length === 1 ? event.key : null;
}

// a key press in the text area: true when it was taken
function handleKey(event) {
	if (!focused || !focused.view) return false;
	// the keys of a composition are the input method's
	if (composing || event.isComposing || event.keyCode === 229) return false;
	const e = keyEvent(event);
	if (browserKey(e, isMac) || pasteKey(e, isMac)) { trace(event.key, event.code, "left to the browser"); return false; }
	learn(layout, e);
	const r = translate(e, isMac, layout);
	trace(event.key, event.code, (e.shiftKey ? "s" : "") + (e.ctrlKey ? "c" : "") + (e.altKey ? "a" : "") + (e.metaKey ? "m" : ""),
		"->", r ? r.key || "text" : "nothing");
	if (!r || r.text) return false;
	event.preventDefault();
	sendKey(r.key);
	return true;
}

area.addEventListener("keydown", event => { handleKey(event); event.stopPropagation(); });

// the text which the keyboard made
let composed = null; // what a composition ended with, a moment ago
area.addEventListener("input", event => {
	if (composing || event.isComposing) return;
	const text = area.value;
	area.value = "";
	// (Safari tells the end of a composition, then the text it inserts once
	// more: it was sent with the end already)
	const again = composed;
	composed = null;
	if (event.inputType === "insertFromComposition" || (again && again.text === text && performance.now() - again.at < 200)) return;
	trace("text", JSON.stringify(text));
	sendText(text);
});
area.addEventListener("compositionstart", () => { composing = true; placeArea(); });
area.addEventListener("compositionupdate", event => {
	const text = event.data || "";
	trace("composing", JSON.stringify(text));
	// what is being composed, with the cursor at its end
	sendKey(text ? "pre-edit:" + [...text].length + ":" + text : "pre-edit:");
});
area.addEventListener("compositionend", event => {
	composing = false;
	const text = event.data || "";
	area.value = "";
	trace("composed", JSON.stringify(text));
	sendKey("pre-edit:");
	sendText(text);
	composed = text ? { text, at: performance.now() } : null;
});

// The keys which are pressed while nothing of the page has the keyboard
// (after a click on a tab or on the background) are for the view of the
// active pane, which takes the keyboard back. The keys which the browser
// would act on (it zooms the page on Cmd with + or -) are not left to it
// wherever the keyboard is, save in the inputs of the page, where the keys
// of editing are theirs.
const EDITING = ["a", "c", "v", "x", "z", "y"];
document.addEventListener("keydown", event => {
	if (event.defaultPrevented || event.target === area || !active || !active.view) return;
	const at = event.target, e = keyEvent(event);
	const busy = at.closest && at.closest("input, select, textarea, button, .tau-dialog, .tau-popup, .tau-tool");
	const command = e.ctrlKey || e.metaKey;
	if (busy) {
		// a command key which is not the input's: the browser does not get it
		if (!command || browserKey(e, isMac) || EDITING.includes(commandLetter(e))) return;
		const r = translate(e, isMac, layout);
		if (!r || !r.key) return;
		event.preventDefault();
		if (["M-+", "M--", "M-0", "C-+", "C--", "C-0"].includes(r.key)) send({ t: "key", view: active.view, key: r.key });
		return;
	}
	if (event.isComposing || browserKey(e, isMac)) return;
	// (the paste is the browser's, into the text area of the view, which
	// takes the keyboard first: in nothing, the paste went nowhere)
	if (pasteKey(e, isMac)) { focusView(active); return; }
	focusView(active);
	const r = translate(e, isMac, layout);
	if (!r) return;
	event.preventDefault();
	if (r.key) sendKey(r.key);
	else if ([...event.key].length === 1) sendText(event.key); // (the text area did not get this one)
});

// ---------------------------------------------------------------------------
// The files of the user and the clipboard
// ---------------------------------------------------------------------------

// a file of the user goes to the core: for a question of the core (ticket)
// or, dropped, to be opened
async function openFile(file, ticket) {
	const bytes = await file.arrayBuffer();
	worker.postMessage({ t: "open", ticket, name: file.name, bytes }, [bytes]);
}

// A document which the address of the page gives, opened once the core
// is ready: ?file=<path>, a file which is kept in the browser or a file of
// TeXmacs, and ?open=<address>, a document of the web. That one is
// fetched by the page (another site has to allow it: CORS) and put aside,
// not among the documents of the user: it is only looked at, until it is
// saved under a name. What it refers to (images, included files) is not
// fetched with it. The address runs nothing.
function openFromAddress() {
	const file = params.get("file"), src = params.get("open");
	if (file) {
		if (/^\/(home\/tau|texmacs)\//.test(file) && !file.split("/").includes(".."))
			worker.postMessage({ t: "chosen", ticket: 0, path: file });
		else notice("No document " + file + " in this browser.");
	}
	if (!src) return;
	let address;
	try { address = new URL(src, location.href); }
	catch (error) { notice("Not an address: " + src); return; }
	let name = address.pathname.slice(address.pathname.lastIndexOf("/") + 1);
	try { name = decodeURIComponent(name); } catch (error) {} // (a "%" which is not an escape)
	name = name.replace(/[\/\\]/g, "_") || "document.tm";
	if (!/\.(tm|tmml|ts|tp|stm|tex|html?|md|bib|scm|txt)$/i.test(name)) name += ".tm";
	fetch(address.href).then(response => {
		if (!response.ok) throw new Error(response.status + " " + response.statusText);
		return response.arrayBuffer();
	}).then(bytes => worker.postMessage({ t: "open", ticket: 0, name, bytes, temp: true }, [bytes]))
		.catch(error => notice("Cannot open " + address.href + ": " + (error.message || error) +
			(address.origin !== location.origin ? " (does the site allow it?)" : "")));
}

// The panel of the files (files.mjs) asks the worker, which has the file
// system, and waits for its answers
let fsNext = 1;
const fsWaiting = new Map();
let workerGone = false; // the worker could not start: no answer comes
function fsRequest(op, args, transfer) {
	return new Promise((resolve, reject) => {
		if (workerGone) { reject(new Error("the program of Tau did not start")); return; }
		const id = fsNext++;
		fsWaiting.set(id, { resolve, reject });
		worker.postMessage({ t: "fs", id, op, ...(args || {}) }, transfer || []);
	});
}
function fsAnswer(m) {
	const w = fsWaiting.get(m.id);
	fsWaiting.delete(m.id);
	if (!w) return;
	if (m.error) w.reject(Object.assign(new Error(m.error), { restart: !!m.restart })); else w.resolve(m.value);
}
files.initFiles({
	request: fsRequest,
	chosen: (ticket, path) => worker.postMessage({ t: "chosen", ticket, path }),
	open: path => worker.postMessage({ t: "chosen", ticket: 0, path }),
	reload: () => { leaving = true; location.reload(); },
	focus: () => { if (active) focusView(active); },
	downloaded: (name, blob) => { state.downloads.push({ name, size: blob.size }); }
});

function download(m) {
	if (!m.bytes) return;
	const url = URL.createObjectURL(new Blob([m.bytes]));
	const a = el("a");
	a.href = url;
	a.download = m.name;
	document.body.append(a);
	a.click();
	a.remove();
	setTimeout(() => URL.revokeObjectURL(url), 10000);
}

// A PDF which TeXmacs made to be looked at or printed (Preview, Print): in
// a tab of the browser, which has what it takes to read, print and save
// it. The browser may refuse a tab which no click asked for (the document
// took long to make): a line with a link then.
function openPdf(m) {
	if (!m.bytes) return;
	// (the address of the PDF is given back once the tab has it, or when the
	// line which offers it goes: each stayed in memory as long as the page)
	const url = URL.createObjectURL(new Blob([m.bytes], { type: "application/pdf" }));
	const forget = () => setTimeout(() => URL.revokeObjectURL(url), 60000);
	const tab = window.open(url, "_blank");
	if (tab) { forget(); return; }
	const bar = el("div", "tau-notice"), link = el("a", "", "Open " + m.name), close = el("button", "tau-doc-close", "×");
	link.href = url;
	link.target = "_blank";
	link.addEventListener("click", () => { bar.remove(); forget(); });
	close.type = "button";
	close.addEventListener("click", () => { bar.remove(); URL.revokeObjectURL(url); });
	bar.append(el("span", "", "The PDF is ready."), link, close);
	panesElement.parentElement.insertBefore(bar, panesElement);
}

// The full screen mode of TeXmacs: the page takes the screen, if the
// browser lets it (it wants a click or a key of the user just before), and
// shows the views alone. When the user leaves it with the browser (Escape),
// TeXmacs is told.
let fullScreenAsked = false;
function fullScreen(on) {
	fullScreenAsked = on;
	document.body.classList.toggle("tau-fullscreen", on);
	const root = document.documentElement;
	if (on && !document.fullscreenElement && root.requestFullscreen) root.requestFullscreen().catch(() => {});
	if (!on && document.fullscreenElement && document.exitFullscreen) document.exitFullscreen().catch(() => {});
	if (active) focusView(active);
}
document.addEventListener("fullscreenchange", () => {
	if (!document.fullscreenElement && fullScreenAsked) { fullScreenAsked = false; send({ t: "fullscreen-left" }); }
});

// what is pasted in a view: the text and the HTML of the clipboard, which
// the browser gives to the text area of the keyboard
area.addEventListener("paste", event => {
	event.preventDefault();
	if (!focused || !focused.view) return;
	const data = event.clipboardData;
	const files = Array.from(data.files || []);
	if (files.length) { for (const file of files) openFile(file, 0); return; }
	const text = data.getData("text/plain"), html = data.getData("text/html");
	if (text || html) send({ t: "paste", view: focused.view, text, html });
});

// Paste asked from a menu: the clipboard of the browser is read (the
// browser may ask the user), and what TeXmacs kept is pasted when it
// cannot be
async function pasteFromBrowser() {
	const target = focused || active;
	if (!target || !target.view) return;
	let text = "", html = "";
	try {
		if (navigator.clipboard.read) {
			for (const item of await navigator.clipboard.read()) {
				if (item.types.includes("text/html")) html = await (await item.getType("text/html")).text();
				if (item.types.includes("text/plain")) text = await (await item.getType("text/plain")).text();
			}
		} else text = await navigator.clipboard.readText();
	} catch (error) { if (verbose) console.log("clipboard: " + error.message); }
	send({ t: "paste", view: target.view, text, html });
	focusView(target);
}

// Safari deletes what a site keeps after seven days in which it was not
// visited, unless the site may keep it (persist, which Safari grants to a
// page added to the Home Screen): said once, as long as what the browser
// keeps is there (a flag among it)
const isSafari = /^((?!chrome|chromium|android|crios|fxios|edg).)*safari/i.test(navigator.userAgent);
function evictionNotice() {
	if (!isSafari && !params.has("eviction")) return;
	try {
		if (localStorage.getItem("tau-eviction-said")) return;
		localStorage.setItem("tau-eviction-said", String(Date.now()));
	} catch (error) {}
	notice("Safari deletes the documents which a site keeps once it was not visited for seven days. Save a backup from time to time, or add Tau to the Home Screen.",
		"Save a backup", () => files.backup());
}

// What was copied goes to the clipboard of the browser, as text and as
// HTML (which carries the document for a page of Tau which pastes it:
// tau-clipboard-post, kernel/gui/tau-turn.scm). The browser may refuse it
// (it wants a click or a key of the user just before, and the core
// answered later): a line then offers to copy it with a click, which it
// accepts. (The keys of the browser would not do: they are the core's.)
let copyBar = null, copied = { text: "", html: "" };
function copy(text, html) {
	const write = c => {
		if (!navigator.clipboard) return Promise.reject(new Error("no clipboard"));
		if (c.html && navigator.clipboard.write && typeof ClipboardItem !== "undefined")
			return navigator.clipboard.write([new ClipboardItem({
				"text/plain": new Blob([c.text], { type: "text/plain" }),
				"text/html": new Blob([c.html], { type: "text/html" }) })])
				.catch(() => navigator.clipboard.writeText(c.text));
		return navigator.clipboard.writeText ? navigator.clipboard.writeText(c.text) : Promise.reject(new Error("no clipboard"));
	};
	write({ text, html: html || "" }).then(() => { if (copyBar) { copyBar.remove(); copyBar = null; } }, error => {
		if (verbose) console.log("clipboard: " + error.message);
		copied = { text, html: html || "" };
		if (copyBar && copyBar.isConnected) return;
		copyBar = notice("The browser did not let Tau write to the clipboard.", "Copy", () => {
			write(copied).then(() => { copyBar.remove(); copyBar = null; },
				() => notice("The browser does not let Tau write to its clipboard."));
		});
	});
}

// ---------------------------------------------------------------------------
// The messages of the core
// ---------------------------------------------------------------------------

// While the core works (it loads a document, typesets a long one...) the
// worker answers nothing, and the page shows that it is busy. The page
// asks the worker a few times a second whether it is there: an answer
// which is late by more than a moment is the core at work, and the answer
// ends it. The keys which are typed meanwhile wait, and are not lost.
const BUSY_AFTER = 300, WORKING_AFTER = 2000;
const busyBar = document.getElementById("tau-busy-bar"), working = document.getElementById("tau-working");
let pingAt = 0, pingId = 0;
function setBusy(late) {
	const busy = late > BUSY_AFTER;
	state.busy = busy;
	if (busyBar.hidden === busy) busyBar.hidden = !busy;
	document.body.classList.toggle("tau-busy", busy);
	working.hidden = late <= WORKING_AFTER;
}
setInterval(() => {
	if (!state.started || failed || leaving) { setBusy(0); return; }
	const now = performance.now();
	if (pingAt) { setBusy(now - pingAt); return; }
	if (document.hidden) return;
	pingAt = now;
	worker.postMessage({ t: "ping", id: ++pingId });
}, 150);

// The prototype of the drawing on the GPU (render-bench.mjs --gpu): the
// core says the commands which draw a rectangle of a view (src/Plugins/
// MuPDF/mupdf_renderer.cpp, mupdf_record), and the canvas draws them. A
// glyph comes once, as its coverage, which is kept; the glyph in a colour
// is drawn into a place of a few large canvases (the atlas) the first time
// it is asked for, and copied from there. A small canvas for each glyph and
// colour cost half a millisecond each in Safari (replay-bench.mjs); a page
// of the atlas changed between the copies costs as much, so the glyphs new
// to a frame are written first into the pixels of the pages, kept here, and
// each page is given what changed once, before the frame is drawn. When the
// atlas is full, it is emptied before the next frame, and the glyphs are
// drawn into it again from their coverage. ?gpusync waits for the canvas to
// be done with what it was given, to measure it (it reads a pixel back).
const gpuSync = params.has("gpusync");
state.drawTimes = [];
state.drawParts = [];
state.inksMade = 0;
const glyphCovs = new Map(), inkPlaces = new Map(), colorNames = new Map(), pictures = new Map();
const ATLAS = 1024, ATLAS_PAGES = 8, ATLAS_MAX = 256; // (a larger glyph has a canvas of its own)
const atlas = { pages: [], page: -1, x: 0, y: 0, row: 0 };
function addPictures(buffer) {
	const d = new DataView(buffer), bytes = new Uint8ClampedArray(buffer);
	for (let p = 0; p + 12 <= buffer.byteLength;) {
		const id = d.getInt32(p, true), w = d.getInt32(p + 4, true), h = d.getInt32(p + 8, true);
		p += 12;
		const c = new OffscreenCanvas(w, h);
		c.getContext("2d").putImageData(new ImageData(bytes.slice(p, p + 4 * w * h), w, h), 0, 0);
		pictures.set(id, c);
		p += 4 * w * h;
	}
}
function colorName(v) {
	let c = colorNames.get(v);
	if (!c) {
		const u = v >>> 0;
		c = `rgba(${u >>> 24},${(u >>> 16) & 255},${(u >>> 8) & 255},${(u & 255) / 255})`;
		colorNames.set(v, c);
	}
	return c;
}
function addGlyphs(buffer) {
	const d = new DataView(buffer), bytes = new Uint8Array(buffer);
	for (let p = 0; p + 12 <= buffer.byteLength;) {
		const id = d.getInt32(p, true), w = d.getInt32(p + 4, true), h = d.getInt32(p + 8, true);
		p += 12;
		if (w > 0 && h > 0) glyphCovs.set(id, { w, h, cov: bytes.slice(p, p + w * h) });
		p += w * h;
	}
}
// a place of w × h pixels in the atlas (rows of glyphs, a pixel apart: what
// a transformed glyph samples around it is clear)
function atlasPlace(w, h) {
	if (atlas.page >= 0 && atlas.x + w > ATLAS) { atlas.x = 0; atlas.y += atlas.row + 1; atlas.row = 0; }
	if (atlas.page < 0 || atlas.y + h > ATLAS) {
		atlas.page++;
		atlas.x = atlas.y = atlas.row = 0;
		if (atlas.page === atlas.pages.length) {
			const c = new OffscreenCanvas(ATLAS, ATLAS);
			atlas.pages.push({ c, cx: c.getContext("2d"), img: new ImageData(ATLAS, ATLAS), dirty: null });
		}
	}
	const place = { page: atlas.pages[atlas.page], x: atlas.x, y: atlas.y };
	atlas.x += w + 1;
	atlas.row = Math.max(atlas.row, h);
	return place;
}
// (before a frame: what overflowed the pages during the last one empties it)
function atlasCheck() {
	if (atlas.page < ATLAS_PAGES) return;
	atlas.pages.length = ATLAS_PAGES;
	for (const p of atlas.pages) { p.cx.clearRect(0, 0, ATLAS, ATLAS); p.img.data.fill(0); p.dirty = null; }
	inkPlaces.clear();
	atlas.page = -1;
}
function glyphInk(id, color) {
	const key = id * 4294967296 + (color >>> 0);
	let place = inkPlaces.get(key);
	if (place === undefined) {
		const g = glyphCovs.get(id);
		place = null;
		if (g) {
			const { w, h, cov } = g;
			if (w > ATLAS_MAX || h > ATLAS_MAX) {
				const c = new OffscreenCanvas(w, h);
				place = { page: { c, cx: c.getContext("2d"), img: new ImageData(w, h), dirty: null }, x: 0, y: 0 };
			}
			else place = atlasPlace(w, h);
			place.w = w; place.h = h;
			const page = place.page, px = page.img.data, stride = 4 * page.img.width, u = color >>> 0;
			const r = u >>> 24, gr = (u >>> 16) & 255, b = (u >>> 8) & 255, a = u & 255;
			for (let y = 0, i = 0; y < h; y++)
				for (let x = 0, j = (place.y + y) * stride + 4 * place.x; x < w; x++, i++, j += 4) {
					px[j] = r; px[j + 1] = gr; px[j + 2] = b;
					px[j + 3] = (cov[i] * a + 127) / 255;
				}
			const d = page.dirty;
			page.dirty = d ? [Math.min(d[0], place.x), Math.min(d[1], place.y), Math.max(d[2], place.x + w), Math.max(d[3], place.y + h)]
				: [place.x, place.y, place.x + w, place.y + h];
			if (page.c.width !== ATLAS) atlasGive(page);
			state.inksMade++;
		}
		inkPlaces.set(key, place);
	}
	return place;
}
// what changed in a page of the atlas, to its canvas
function atlasGive(page) {
	const d = page.dirty;
	if (d) page.cx.putImageData(page.img, 0, 0, d[0], d[1], d[2] - d[0], d[3] - d[1]);
	page.dirty = null;
}
// the glyphs of a frame in their colours, all in the atlas before it is drawn
function frameInks(o) {
	for (let i = 0; i < o.length;) {
		const op = o[i];
		if (op === 2) glyphInk(o[i + 1], o[i + 4]);
		if (op === 3) i += 4 + 2 * o[i + 1];
		else if (op === 4) i += 3 + 2 * o[i + 1];
		else if (OP_SIZE[op]) i += OP_SIZE[op];
		else break;
	}
	for (const page of atlas.pages) atlasGive(page);
}
// Where a view is drawn (attachView): a 2D canvas, which a scroll draws on
// itself (a view in a dialog); two canvases, one over the other, for a
// pane: a scroll draws the one shown into the other, which is then shown
// (a canvas drawn on itself took 3.5 ms in Safari for a step); or WebGL
// (?gl, gl.mjs). size (w, h), shift (dx, dy), pixels (m), commands (m),
// bitmap (m): the rectangle which the worker drew (?coregl), and sync ()
// which waits for the canvas (?gpusync).
function canvasSurface(canvas) {
	const ctx = canvas.getContext("2d");
	return {
		size(w, h) { if (canvas.width !== w || canvas.height !== h) { canvas.width = w; canvas.height = h; } },
		shift(dx, dy) { ctx.drawImage(canvas, dx, dy); },
		pixels(m) { ctx.putImageData(new ImageData(new Uint8ClampedArray(m.pixels), m.w, m.h), m.x, m.y); },
		commands(m) { replayCommands(ctx, m); },
		bitmap(m) { ctx.drawImage(m.bitmap, m.x, m.y); m.bitmap.close(); },
		sync() { ctx.getImageData(0, 0, 1, 1); }
	};
}
function pairSurface(canvas) {
	// (the one below has no events: the one above has them, seen or not)
	const below = el("canvas", "tau-canvas-below");
	canvas.before(below);
	const a = { canvas, ctx: canvas.getContext("2d") }, b = { canvas: below, ctx: below.getContext("2d") };
	let shown = a, other = b;
	return {
		size(w, h) {
			for (const c of [canvas, below]) if (c.width !== w || c.height !== h) { c.width = w; c.height = h; }
		},
		shift(dx, dy) {
			other.ctx.globalCompositeOperation = "copy";
			other.ctx.drawImage(shown.canvas, dx, dy);
			other.ctx.globalCompositeOperation = "source-over";
			[shown, other] = [other, shown];
			canvas.classList.toggle("tau-canvas-hidden", shown === b);
		},
		pixels(m) { shown.ctx.putImageData(new ImageData(new Uint8ClampedArray(m.pixels), m.w, m.h), m.x, m.y); },
		commands(m) { replayCommands(shown.ctx, m); },
		bitmap(m) { shown.ctx.drawImage(m.bitmap, m.x, m.y); m.bitmap.close(); },
		sync() { shown.ctx.getImageData(0, 0, 1, 1); }
	};
}
// ?coregl&direct: the panes are drawn by the worker on one canvas behind
// them, given to it (one WebGL context, which cannot share its textures
// with another: one canvas), each view at the place of its pane; the
// canvas of a pane has nothing drawn on it, and has the events. The views
// of the dialogs are pixels, as without it
const direct = params.has("coregl") && params.has("direct") && typeof HTMLCanvasElement.prototype.transferControlToOffscreen === "function";
const directCanvas = direct ? el("canvas", "tau-canvas-all") : null;
if (directCanvas) {
	document.body.classList.add("tau-direct");
	panesElement.prepend(directCanvas);
	const canvas = directCanvas.transferControlToOffscreen();
	worker.postMessage({ t: "canvas", canvas }, [canvas]);
	new ResizeObserver(() => sendLayout()).observe(directCanvas);
}
// where the views are on it, in pixels of the screen
function sendLayout() {
	const density = window.devicePixelRatio || 1, at = directCanvas.getBoundingClientRect();
	const views = [];
	for (const pane of panes.values()) {
		if (!pane.view || !pane.canvas.isConnected) continue;
		const r = pane.canvas.getBoundingClientRect();
		views.push({ view: pane.view, x: Math.round((r.left - at.left) * density), y: Math.round((r.top - at.top) * density) });
	}
	send({ t: "layout", width: Math.max(1, Math.round(directCanvas.clientWidth * density)),
		height: Math.max(1, Math.round(directCanvas.clientHeight * density)), views });
}
function directSurface(canvas) {
	const none = () => {};
	return { shift: none, pixels: none, commands: none, sync: none,
		size(w, h) { if (canvas.width !== w || canvas.height !== h) { canvas.width = w; canvas.height = h; } },
		bitmap(m) { m.bitmap.close(); } };
}
// ?coregl: the views drawn in the worker by the GPU renderer of the core
// (tau_gpu.cpp), what changed given to the page as bitmaps; the page draws
// nothing, it shifts its canvas and puts them in. With ?gl on the WebGL
// surface (in Firefox a 2D canvas shifted takes 5 ms a step; in Safari an
// ImageBitmap into a texture seemed slower: docs/tau-design.md)
const coreGL = params.has("coregl");
// what the WebGL surface takes from here
const useGL = params.has("gl");
const glShared = { glyphCovs, pictures, drawPath, opSize: OP_SIZE_OF };

// how many commands of each kind a frame has (for ?gpusync)
const OP_SIZE = { 1: 6, 2: 5, 5: 10, 6: 5, 7: 5, 8: 5, 9: 7, 10: 1 };
// the number of integers of the command at i (0: not a command)
function OP_SIZE_OF(o, i) {
	const op = o[i];
	return op === 3 ? 4 + 2 * o[i + 1] : op === 4 ? 3 + 2 * o[i + 1] : OP_SIZE[op] || 0;
}
function replayCounts(m) {
	const o = new Int32Array(m.ops), c = {};
	for (let i = 0; i < o.length;) {
		const op = o[i];
		c[op] = (c[op] || 0) + 1;
		if (op === 3) i += 4 + 2 * o[i + 1];
		else if (op === 4) i += 3 + 2 * o[i + 1];
		else if (OP_SIZE[op]) i += OP_SIZE[op];
		else break;
	}
	return c;
}
// a line (3), a polygon (4) or an arc (5) of the commands at i, drawn by a
// 2D canvas (also for the WebGL surface, gl.mjs); the index after it. (The
// ends and the joins are round, as those of the pencils of the core: its
// renderer, and the shell, draw them so)
function drawPath(ctx, o, i) {
	ctx.lineCap = ctx.lineJoin = "round";
	if (o[i] === 5) {
		const x1 = o[i + 1], y1 = o[i + 2], x2 = o[i + 3], y2 = o[i + 4];
		const a = o[i + 5] * Math.PI / (180 * 64), da = o[i + 6] * Math.PI / (180 * 64);
		ctx.beginPath();
		ctx.ellipse((x1 + x2) / 2, (y1 + y2) / 2, Math.max(0, (x2 - x1) / 2), Math.max(0, (y2 - y1) / 2), 0, -a, -a - da, da > 0);
		if (o[i + 9]) { ctx.fillStyle = colorName(o[i + 8]); ctx.fill(); }
		else { ctx.lineWidth = o[i + 7] / 16; ctx.strokeStyle = colorName(o[i + 8]); ctx.stroke(); }
		return i + 10;
	}
	const line = o[i] === 3, k = o[i + 1];
	let p = i + (line ? 4 : 3);
	ctx.beginPath();
	for (let j = 0; j < k; j++, p += 2) j ? ctx.lineTo(o[p], o[p + 1]) : ctx.moveTo(o[p], o[p + 1]);
	if (line) { ctx.lineWidth = o[i + 2] / 16; ctx.strokeStyle = colorName(o[i + 3]); ctx.stroke(); }
	else { ctx.closePath(); ctx.fillStyle = colorName(o[i + 2]); ctx.fill(); }
	return p;
}
// the glyphs and the pictures which a frame of commands names for the first
// time: learnt from every frame, also one for a view or a place which is no
// more (the core sends each once)
function learnDefinitions(m) {
	if (m.glyphs && m.glyphs.byteLength) addGlyphs(m.glyphs);
	if (m.images && m.images.byteLength) addPictures(m.images);
}
function replayCommands(ctx, m) {
	atlasCheck();
	const o = new Int32Array(m.ops), n = o.length, f = new Float32Array(m.ops);
	frameInks(o);
	ctx.save();
	ctx.beginPath(); ctx.rect(m.x, m.y, m.w, m.h); ctx.clip();
	ctx.save();
	// the transformations (9, 10): what is drawn is transformed, the clips
	// are not (they are said in the pixels of the view). The matrix of PDF
	// (y up) of the core is, in the pixels of the canvas (y down), the same
	// with b, c and f of the other sign
	const matrices = [];
	let matrix = null, applied = true;
	const apply = () => { if (!applied) { if (matrix) ctx.setTransform(matrix); else ctx.resetTransform(); applied = true; } };
	for (let i = 0; i < n;) {
		const op = o[i];
		if (op !== 6 && op !== 9 && op !== 10) apply();
		switch (op) {
		case 9: {
			const t = new DOMMatrix([f[i + 1], -f[i + 2], -f[i + 3], f[i + 4], f[i + 5], -f[i + 6]]);
			matrices.push(matrix);
			matrix = matrix ? matrix.multiply(t) : t;
			applied = false;
			i += 7; break;
		}
		case 10:
			matrix = matrices.length ? matrices.pop() : null;
			applied = false;
			i += 1; break;
		case 1:
			ctx.fillStyle = colorName(o[i + 5]);
			ctx.fillRect(o[i + 1], o[i + 2], o[i + 3] - o[i + 1], o[i + 4] - o[i + 2]);
			i += 6; break;
		case 2: {
			const g = glyphInk(o[i + 1], o[i + 4]);
			if (g) ctx.drawImage(g.page.c, g.x, g.y, g.w, g.h, o[i + 2], o[i + 3], g.w, g.h);
			i += 5; break;
		}
		case 3:
			// (a thin line of two points along x or y: the rectangle which
			// its stroke covers, without a path; its round ends are taken as
			// square, less than half a pixel apart)
			if (o[i + 1] === 2 && o[i + 2] <= 32 && (o[i + 4] === o[i + 6] || o[i + 5] === o[i + 7])) {
				const w = o[i + 2] / 16, x1 = o[i + 4], y1 = o[i + 5], x2 = o[i + 6], y2 = o[i + 7];
				ctx.fillStyle = colorName(o[i + 3]);
				if (y1 === y2) ctx.fillRect(Math.min(x1, x2) - w / 2, y1 - w / 2, Math.abs(x2 - x1) + w, w);
				else ctx.fillRect(x1 - w / 2, Math.min(y1, y2) - w / 2, w, Math.abs(y2 - y1) + w);
				i += 8; break;
			}
			// fall through
		case 4: case 5:
			i = drawPath(ctx, o, i);
			break;
		case 6:
			// (the restore takes the transformation away too: given again
			// before what is drawn next)
			ctx.restore(); ctx.save();
			ctx.beginPath(); ctx.rect(o[i + 1], o[i + 2], o[i + 3] - o[i + 1], o[i + 4] - o[i + 2]); ctx.clip();
			applied = !matrix;
			i += 5; break;
		case 8: {
			const pic = pictures.get(o[i + 1]);
			if (pic) {
				ctx.globalAlpha = o[i + 4] / 255;
				ctx.drawImage(pic, o[i + 2], o[i + 3]);
				ctx.globalAlpha = 1;
			}
			i += 5; break;
		}
		case 7:
			ctx.fillStyle = "#d8d8d8";
			ctx.fillRect(o[i + 1], o[i + 2], o[i + 3] - o[i + 1], o[i + 4] - o[i + 2]);
			i += 5; break;
		default: i = n;
		}
	}
	ctx.restore();
	ctx.restore();
}

worker.onmessage = event => {
	const m = event.data;
	if (m.t === "pong") {
		if (m.id === pingId) { pingAt = 0; setBusy(0); } else paceDone(m.id);
		return;
	}
	if (chrome.handle(m) || commands.handle(m)) return;
	switch (m.t) {
	case "status":
		if (!state.started) setStatus(m.text);
		break;
	case "progress":
		app.progress(m);
		break;
	case "log":
		if (verbose) console.log(m.text);
		break;
	case "storage":
		// what was saved could not be written to the browser (no room
		// left): said once, it is true of all that follows
		if (!storageFailed) {
			storageFailed = true;
			notice("The browser could not store your documents (" + m.text + "): what you save now may be lost when this page is closed. Download a copy of your documents, or save a backup.");
		}
		break;
	case "failed":
		setStatus("Tau could not start: " + m.text);
		app.failed("Tau could not start: " + m.text);
		failure(m.text, "Tau could not start");
		break;
	case "ready":
		if (!state.started) setStatus("Tau is ready, no view yet");
		// (the core describes the strip of the compact interface in the
		// place of the icon bars: tau-turn.scm)
		if (compact) send({ t: "compact" });
		sendTheme();
		// another page of Tau keeps the documents and the preferences
		homeKept = !!m.homeKept;
		// (the documents are only in the browser: it is asked not to delete
		// them when it wants room, once)
		if (homeKept && navigator.storage && navigator.storage.persist)
			navigator.storage.persisted().then(yes => yes || navigator.storage.persist())
				.then(yes => { if (verbose) console.log("storage persisted: " + yes); if (!yes) evictionNotice(); }, () => {});
		// (or the browser could not give them: nothing is written over them)
		if (!m.homeKept && m.homeError)
			notice("The documents kept in this browser could not be read (" + m.homeError + "): what is saved here is not kept, and what the browser has is left as it is.");
		else if (!m.homeKept && !params.has("nohome"))
			notice("Tau is open in another page of this browser: what is saved here is not kept when this page is closed.");
		openFromAddress();
		break;
	case "quit":
		// TeXmacs was closed (it asked about what is not saved): it starts
		// again, unless what it wrote could not be stored, which reloading
		// would lose (the files are still in the worker: a backup of them)
		if (m.failed) {
			failure("TeXmacs was closed, but the browser could not store your documents (" + m.failed + "). " +
				"Save a backup before you start Tau again: what was saved since the problem is only in this page.", "Your documents are not stored");
			break;
		}
		leaving = true;
		location.reload();
		break;
	case "saving":
		// what was saved is being written to the browser (tau-pre.js)
		saving = !!m.on;
		break;
	case "storage-erased":
		// another page of Tau forgot what is kept in this browser
		homeKept = false;
		notice("What Tau kept in this browser was deleted from another page: what is saved here is not kept any more. Save a backup to keep it.");
		break;
	case "forget-blocked":
		leaving = false;
		notice("What Tau keeps in this browser is deleted once the other pages of Tau are closed: close them.");
		break;
	case "forget-failed":
		leaving = false;
		notice("The browser did not delete what Tau keeps (" + m.text + ").");
		break;
	case "stopped":
		// (the browser gave no more memory: said as such)
		if (/\bOOM\b|out of memory|Cannot enlarge memory/i.test(m.text))
			failure("Tau ran out of memory: the browser gave it no more (" + m.text + "). Documents which were saved are kept; what was typed since is lost. Closing other tabs, or the documents which are open, may help.", "Tau ran out of memory", m.stack);
		else failure("The program of Tau stopped on an error and cannot go on: " + m.text +
			" Documents which were saved are kept; what was typed since is lost.", undefined, m.stack);
		break;
	case "view": {
		// the view which a window shows: tell it its place, and give it the
		// keyboard if its pane has it
		// (a new pane takes the keyboard; a view which is no longer shown
		// is followed by the one which is, and the core drops what is
		// said to it meanwhile)
		if (m.what !== "shown") break;
		const fresh = !panes.has(m.window);
		const pane = panes.get(m.window) || makePane(m.window);
		pane.view = m.view;
		pane.sendPlace();
		if (fresh || !active) focusView(pane);
		else send({ t: "focus", view: pane.view, focus: focused === pane && document.activeElement === area });
		break;
	}
	case "buffers": {
		// where the main and the mode icon bars are: the preference, or what
		// the address says (?bars=top or left)
		// (a narrow screen, a phone, keeps its width for the document)
		const narrow = window.matchMedia && window.matchMedia("(max-width: 480px)").matches;
		// (the compact interface has its bars in a row)
		document.body.classList.toggle("tau-bars-left", !compact && (params.get("bars") || (narrow ? "top" : m.bars) || "left") === "left");
		// the tabs keep their places: the documents in the order in which
		// the page came to know them
		const known = buffers.map(b => b.name);
		const rank = b => { const i = known.indexOf(b.name); return i < 0 ? known.length : i; };
		buffers = m.buffers.map((b, i) => [b, i]).sort((x, y) => rank(x[0]) - rank(y[0]) || y[1] - x[1]).map(x => x[0]);
		const shown = new Set(m.windows.map(w => w.window));
		for (const pane of Array.from(panes.values())) if (!shown.has(pane.window)) removePane(pane);
		let made = null;
		for (const w of m.windows) {
			let pane = panes.get(w.window);
			if (!pane) made = pane = makePane(w.window);
			pane.buffer = w.buffer;
		}
		for (const pane of panes.values()) showTabs(pane);
		if (made) focusView(made); // a new pane takes the keyboard
		showTitle();
		break;
	}
	case "dlist": case "paint": {
		const masks0 = glyphCovs.size, inks0 = state.inksMade;
		if (m.t === "dlist") learnDefinitions(m);
		const pane = targetOf(m.view);
		if (!pane || m.place !== pane.place) { if (m.bitmap) m.bitmap.close(); break; } // for an older place
		const surface = pane.surface;
		surface.size(m.width, m.height);
		// the rectangle of the canvas which changed: its pixels, or the
		// commands which draw it (the drawing on the GPU)
		const t0 = performance.now();
		// a scroll: what the canvas has is moved first, and the paint has
		// only what came into the view (tau_widget.cpp, shift_pixels)
		if (m.shift && (m.shift.x || m.shift.y)) surface.shift(m.shift.x, m.shift.y);
		// (?gpusync: the canvas is waited for after the shift too, and the
		// time is told in parts: the shift, the calls which say what to draw,
		// the drawing which the canvas does when it is waited for)
		if (gpuSync) surface.sync();
		const t1 = performance.now();
		if (m.bitmap) surface.bitmap(m);
		else if (m.t === "dlist") surface.commands(m);
		else surface.pixels(m);
		const t2 = performance.now();
		if (gpuSync) surface.sync();
		const t3 = performance.now();
		state.drawTimes.push(t3 - t0);
		if (state.drawTimes.length > 500) state.drawTimes.shift();
		if (gpuSync) {
			state.drawParts.push({ shift: t1 - t0, calls: t2 - t1, raster: t3 - t2,
				ops: m.t === "dlist" && !m.bitmap ? replayCounts(m) : null, w: m.w, h: m.h, bitmap: !!m.bitmap,
				masks: glyphCovs.size - masks0, inks: state.inksMade - inks0 });
			if (state.drawParts.length > 500) state.drawParts.shift();
		}
		pane.extents = m.extents; pane.scroll = m.scroll; pane.caret = m.caret;
		if (pane.showScroll) pane.showScroll();
		if (pane === focused && !composing) placeArea();
		state.paints++;
		if (!state.started) {
			app.started();
			// (?gl: the views are drawn by WebGL from the commands of the core;
			// ?coregl: by the core, in the worker)
			if (useGL || coreGL) worker.postMessage({ t: "gpu", on: 1 });
		}
		state.started = true;
		if (params.has("debug"))
			setStatus(`view ${m.view} · ${m.width}×${m.height} · document ${m.extents.width}×${m.extents.height}` +
				` · scroll ${m.scroll.x},${m.scroll.y} · ${state.paints} paints`);
		else if (statusLine.textContent) setStatus("");
		break;
	}
	// (keyboard-focus-on "canvas": the view takes the keyboard back, from
	// a dialog which took it, not from a field being typed in, as that of
	// the search bar, which says so when the bar opens)
	case "keyboard": {
		const a = document.activeElement;
		const field = a && a !== area && a.matches("input:not([type=checkbox]):not([type=radio]), textarea, select, [contenteditable]");
		if (active && !field) focusView(active);
		break;
	}
	case "clipboard": copy(m.text, m.html); break;
	case "paste-request": pasteFromBrowser(); break;
	case "files": files.choose(m); break;
	case "fs": fsAnswer(m); break;
	case "download": download(m); break;
	case "open-pdf": openPdf(m); break;
	case "fullscreen": fullScreen(m.on); break;
	}
};
worker.onerror = event => {
	if (!state.started) {
		// (the worker did not load: nothing will answer, the requests which
		// wait are given up, and the panel of the loading stops)
		const text = "The worker failed: " + (event.message || "it could not be loaded");
		setStatus(text);
		workerGone = true;
		for (const w of fsWaiting.values()) w.reject(new Error("the program of Tau did not start"));
		fsWaiting.clear();
		app.failed("Tau could not start: " + text);
		failure(text, "Tau could not start");
	}
	else if (/RuntimeError|RangeError|call stack/i.test(event.message || "")) failure("The program of Tau stopped on an error and cannot go on: " + event.message);
};

// A line over the views which the user closes
let storageFailed = false;

function notice(text, label, action) {
	const bar = el("div", "tau-notice"), close = el("button", "tau-doc-close", "×");
	bar.setAttribute("role", "status");
	bar.setAttribute("aria-live", "polite");
	close.type = "button";
	close.title = "Close";
	close.addEventListener("click", () => bar.remove());
	bar.append(el("span", "", text));
	if (label) {
		const b = el("button", "tau-button", label);
		b.type = "button";
		b.addEventListener("click", action);
		bar.append(b);
	}
	bar.append(close);
	// (once Tau stopped, in the box which says so: the veil hid it, and
	// what "Forget everything" answered, close the other pages, was not seen)
	if (failureBox) failureBox.insertBefore(bar, failureBox.querySelector(".tau-failure-actions"));
	else panesElement.parentElement.insertBefore(bar, panesElement);
	return bar;
}

// The program stopped: nothing which is typed reaches it any more
let failed = false;
let failureBox = null; // what says so
function failure(text, title, stack) {
	if (failed) return;
	failed = true;
	const box = el("div", "tau-failure"), again = el("button", "tau-button", "Start Tau again");
	failureBox = box;
	again.type = "button";
	again.addEventListener("click", () => { leaving = true; location.reload(); });
	// What is kept in the browser is still within reach: a copy of it, and
	// a way to start from nothing when it is what stops Tau (the worker
	// answers these two without the program)
	const backup = el("button", "tau-button", "Save a backup"), forget = el("button", "tau-button", "Forget everything…");
	backup.type = forget.type = "button";
	backup.addEventListener("click", () => files.backup());
	forget.addEventListener("click", () => {
		if (!confirm("Delete the documents and the preferences which Tau keeps in this browser?")) return;
		leaving = true;
		send({ t: "forget-home" });
	});
	const actions = el("div", "tau-failure-actions");
	actions.append(backup, forget, again);
	box.append(el("div", "tau-failure-title", title || "Tau stopped"), el("div", "", text));
	// (where it happened, for a report: shown on demand, to copy)
	if (stack) {
		const more = el("details", "tau-failure-stack"), pre = el("pre", "", stack);
		more.append(el("summary", "", "Details for a report"), pre);
		box.append(more);
	}
	box.append(actions);
	const veil = el("div", "tau-veil");
	veil.append(box);
	document.body.append(veil);
	again.focus();
}

// Leaving the page with documents which are not saved asks first, and so
// does leaving it while what was saved is still being written to the
// browser (a moment after the save)
let saving = false;
window.addEventListener("beforeunload", event => {
	if (leaving || (failed && !saving) || (!saving && !buffers.some(b => b.modified))) return;
	event.preventDefault();
	event.returnValue = "";
});
