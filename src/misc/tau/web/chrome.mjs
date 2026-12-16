// The interface of Tau around the views (step 3 of docs/tau-design.md):
// the menu bar, the icon bars and the footer, made from the descriptions
// which the core sends ("chrome", in the vocabulary of the menu markup of
// TeXmacs: kernel/gui/menu-serial.scm). The contents of a submenu are asked
// when it opens ("expand"), an entry sends the number of its action
// ("invoke").
//
// The dialogs (step 4) are descriptions too ("dialog"), shown in windows of
// the page: their inputs send their values ("answer"), their parts which
// change come again ("refresh"), and the core takes them away ("close")
// after the page said that the user closed them.

let send = () => {};        // to the core
let afterAction = () => {}; // gives the keyboard back to the view
let makeView = () => null;   // the canvas of a view in a dialog (tau.mjs)
let keyName = () => null;    // a key in the notation of TeXmacs (tau.mjs)

// number of a submenu -> { asked: answers still to come, resolves }. Only
// the answer to the last request is used: the core forgets the numbers of
// the contents it said before when it says them again
const waitingContents = new Map();
const waitingFiles = new Map();    // path -> { promise, resolve }
const popups = [];                 // the open menus, outermost first
const lastItems = {};              // part -> the items it was last described with
let contextAt = { x: 100, y: 100 }; // where the right button was pressed last

export function init(options) {
	send = options.send;
	afterAction = options.afterAction;
	if (options.makeView) makeView = options.makeView;
	if (options.keyName) keyName = options.keyName;
	document.addEventListener("pointerdown", event => {
		if (!event.target.closest(".tau-popup, .tau-bar")) closePopups(0);
	}, true);
	document.addEventListener("keydown", event => {
		if (event.key === "Escape" && popups.length) { closePopups(0); afterAction(); }
		else if (popups.length && menuKey(event)) { event.preventDefault(); event.stopPropagation(); }
	}, true);
	// where the context menu goes: where the right button was pressed
	document.addEventListener("pointerdown", event => {
		if (event.button === 2) contextAt = { x: event.clientX, y: event.clientY };
	}, true);
	initDialogs();
	initFooter();
}

// The messages of the core which concern the interface
export function handle(m) {
	// the icons which come with a description (tau-worker.js)
	if (m.files) for (const path in m.files) {
		const url = URL.createObjectURL(new Blob([m.files[path]], { type: mime(path) }));
		const w = waitingFiles.get(path);
		if (w) w.resolve(url); else waitingFiles.set(path, { promise: Promise.resolve(url), url });
	}
	switch (m.t) {
	case "chrome": {
		const bar = document.getElementById("tau-" + m.part);
		if (!bar) return true;
		// the numbers of the old description are forgotten: a menu opened
		// from this bar goes (one of another bar stays: the bar of the focus
		// is described again when the focus goes to a menu)
		if (popups.length && bar.contains(popups[0].button)) closePopups(0);
		// the tools at the sides and under the views are laid out as dialogs
		const tool = bar.classList.contains("tau-tool");
		// (the menus of the footer: their menus open upwards; the tags are
		// clipped on their left, never scrolled)
		const footer = bar.classList.contains("tau-footer-bar");
		lastItems[m.part] = m.items;
		// (the strip of the compact interface: its buttons show their short
		// names beside their icons, compact-menu.scm)
		const strip = m.part === "icons-1" && document.body.classList.contains("tau-compact");
		// (the panel of the compact interface: the Focus menu, as the
		// entries of a menu, its submenus opening at the side)
		const panel = m.part === "icons-2" && document.body.classList.contains("tau-compact");
		bar.replaceChildren(...renderItems(m.items, tool ? { dialog: true, row: false }
			: panel ? { bar: false, depth: 0, panel: true } : { bar: true, footer, strip }));
		if (!tool && !panel && m.part !== "footer-path") fit(bar);
		if (strip) stripLabels(bar);
		return true;
	}
	case "footer-menus":
		// the interactive footer (docs/vue-interactive-footer.md): its menus
		// in the place of its texts, or the texts again (a message)
		if (!m.on && popups.length && popups[0].button.closest("#tau-footer")) closePopups(0);
		// (the room is told again each time they come back: the core may
		// be another one, started again)
		if (m.on && !document.body.classList.contains("tau-footer-menus")) footerBudget = 0;
		document.body.classList.toggle("tau-footer-menus", !!m.on);
		footerRoom();
		return true;
	case "visible": {
		const bar = document.getElementById("tau-" + m.part);
		if (bar) bar.hidden = !m.visible;
		// "the header" of TeXmacs is the menu bar with the icon bars
		if (m.part === "menu") document.body.classList.toggle("tau-no-header", !m.visible);
		return true;
	}
	case "tooltip": showTooltip(m); return true;
	case "footer": {
		const side = document.getElementById("tau-footer-" + m.part);
		if (side) side.textContent = m.text;
		return true;
	}
	case "contents": {
		const w = waitingContents.get(m.part);
		if (w && --w.asked <= 0) {
			waitingContents.delete(m.part);
			for (const resolve of w.resolves) resolve(m.items);
		}
		return true;
	}
	case "popup": showContextMenu(m.items); return true;
	case "dialog": showDialog(m); return true;
	case "close": removeDialog(m.id); return true;
	case "refresh": {
		const e = document.querySelector(`[data-refresh="${m.number}"]`);
		if (e) {
			const kept = keptField(e);
			e.replaceChildren(...renderItems(m.items, e.tauContext));
			if (kept) restoreField(e, kept);
		}
		// (a menu which changed size stays in the window)
		const popup = e && e.closest(".tau-popup");
		if (popup) keepInWindow(popup);
		return true;
	}
	case "file": {
		const w = waitingFiles.get(m.path);
		if (w) w.resolve(m.bytes ? URL.createObjectURL(new Blob([m.bytes], { type: mime(m.path) })) : null);
		return true;
	}
	}
	return false;
}

// A field being typed in, in a part described again (a dialog refreshed
// when the answer of a server comes: the list of a directory beside the
// field of a name), keeps what was typed and the keyboard: the field which
// replaces it (the same field, the same rank among those of the part) is
// given the text, and the core is told it again when the field tells each
// key (its text was set again from the proposals of the field)
function keptField(part) {
	const a = document.activeElement;
	if (!a || !a.tauEdited || a.tagName !== "INPUT" || !part.contains(a)) return null;
	const same = [...part.querySelectorAll("input.tau-input")].filter(i => i.dataset.field === a.dataset.field);
	return { field: a.dataset.field, rank: same.indexOf(a), value: a.value, start: a.selectionStart, end: a.selectionEnd };
}

function restoreField(part, kept) {
	const same = [...part.querySelectorAll("input.tau-input")].filter(i => i.dataset.field === kept.field);
	const f = same[kept.rank];
	if (!f || f.disabled) return;
	f.value = kept.value;
	f.tauEdited = true;
	f.focus();
	try { f.setSelectionRange(kept.start, kept.end); } catch (error) {}
	if (f.tauRetell) f.tauRetell();
}

function mime(path) {
	return path.endsWith(".svg") ? "image/svg+xml" : path.endsWith(".png") ? "image/png" : "application/octet-stream";
}

// An icon: the core found its file, which is in the file system of the
// worker; its bytes are asked once
// (the pictures of the symbols are larger than they are shown: this brings a
// symbol of 10 points to the size of the text of the menus)
const SYMBOL_SCALE = 0.25;

function iconUrl(path) {
	let w = waitingFiles.get(path);
	if (!w) {
		w = {};
		w.promise = new Promise(resolve => { w.resolve = resolve; });
		waitingFiles.set(path, w);
		send({ t: "file", path });
	}
	return w.promise;
}

function expand(number) {
	return new Promise(resolve => {
		const key = String(number);
		const w = waitingContents.get(key) || { asked: 0, resolves: [] };
		w.asked++;
		w.resolves.push(resolve);
		waitingContents.set(key, w);
		send({ t: "expand", number });
	});
}

function invoke(node, context) {
	closePopups(0);
	send({ t: "invoke", number: node.action });
	// (the keyboard stays in a dialog)
	if (!context || !context.dialog) afterAction();
}

function el(tag, className, text) {
	const e = document.createElement(tag);
	if (className) e.className = className;
	if (text !== undefined) e.textContent = text;
	return e;
}

// the label of an entry or of a submenu: an icon, a text, or both
function label(node, context) {
	const parts = [];
	if (node.icon) {
		const img = el("img", "tau-icon");
		img.alt = "";
		img.draggable = false;
		if (node.file) {
			// at once when the file is there already, so that the bar is
			// not drawn without its icons first
			const known = waitingFiles.get(node.file);
			if (known && known.url) img.src = known.url;
			else iconUrl(node.file).then(url => { if (url) img.src = url; });
		}
		parts.push(img);
	}
	if (node.symbol && node.file) {
		// a symbol of a palette: a picture which the core made of it (the
		// fonts of the browser do not have them all), larger than it is shown
		const img = el("img", "tau-symbol");
		img.alt = node.label || "";
		img.draggable = false;
		img.addEventListener("load", () => {
			img.style.width = (img.naturalWidth * SYMBOL_SCALE) + "px";
			img.style.height = (img.naturalHeight * SYMBOL_SCALE) + "px";
		});
		const known = waitingFiles.get(node.file);
		if (known && known.url) img.src = known.url;
		else iconUrl(node.file).then(url => { if (url) img.src = url; });
		parts.push(img);
	}
	else if (node.symbol && /^<.+>$/.test(node.label || "")) {
		// (a symbol which the fonts of TeXmacs do not have: its name would
		// widen the whole column of the palette)
		const missing = el("span", "tau-symbol tau-symbol-missing", "?");
		missing.title = node.label;
		parts.push(missing);
	}
	else if (node.label !== undefined) parts.push(el("span", node.symbol ? "tau-symbol" : "tau-label", node.label));
	if (node.color !== undefined) {
		// a colour, or a pattern (a picture of the core, as an icon)
		const c = el("span", "tau-color");
		if (node.color) c.style.background = node.color;
		if (node.width) c.style.width = Math.round(node.width * 0.75) + "px";
		if (node.height) c.style.height = Math.round(node.height * 0.75) + "px";
		if (node.pattern && node.file) {
			const known = waitingFiles.get(node.file);
			const show = url => { if (url) c.style.background = `url("${url}") center / cover`; };
			if (known && known.url) show(known.url); else iconUrl(node.file).then(show);
		}
		parts.push(c);
	}
	return parts;
}

function tooltip(node) {
	const parts = [];
	if (node.help) parts.push(node.help);
	else if (node.icon && node.label === undefined) parts.push(node.icon.replace(/^tm_|\.xpm$/g, "").replace(/_/g, " "));
	if (node.shortcut) parts.push("(" + node.shortcut + ")");
	return parts.join(" ");
}

const CHECKS = { v: "✓", o: "●", "*": "●" };

const fieldKinds = new Set(["input", "choice", "toggle"]);

// The elements of a list of nodes, in a bar or in a menu
function renderItems(items, context) {
	const out = [];
	for (const node of items || []) {
		const start = out.length;
		renderOne(node, context, out);
		// (a balloon which is not a text: the nodes of a widget)
		if (node.tip) for (const e of out.slice(start)) attachTip(e, node.tip, context);
	}
	return out;
}

function renderOne(node, context, out) {
	{
		// (the fields are those of a dialog in a bar too: the bar of the
		// focus has some, the label of a tag, its parameters)
		if ((context.dialog || fieldKinds.has(node.kind)) && renderDialogItem(node, context, out)) return;
		switch (node.kind) {
		case "refreshable":
			// the part is kept, to be described again (the palette of the
			// colour menus while the menu is open); in a bar it is no box
			// of its own (the bar is not described again for it: its
			// expansion is the same)
			{
				const e = el(context.bar ? "span" : "div", "tau-refreshable");
				if (context.bar) e.style.display = "contents";
				e.dataset.refresh = node.number;
				e.tauContext = context;
				e.append(...renderItems(node.items, context));
				out.push(e);
			}
			break;
		case "hlist": case "horizontal":
			// a row of a menu (a text and a list to choose from)
			if (!context.bar && !context.tile) {
				const e = el("div", "tau-h tau-menu-row");
				e.append(...renderItems(node.items, { ...context, row: true }));
				out.push(e);
				break;
			}
			out.push(...renderItems(node.items, context));
			break;
		case "enum":
			// a choice in a menu: it does not close the menu
			out.push(labelled(node, renderEnum(node)));
			break;
		case "vertical": case "vlist":
		case "minibar":
			out.push(...renderItems(node.items, context));
			break;
		case "tile": {
			const grid = el("div", "tau-tile");
			grid.style.gridTemplateColumns = `repeat(${node.columns || 8}, auto)`;
			grid.append(...renderItems(node.items, { ...context, tile: true }));
			out.push(grid);
			break;
		}
		case "separator":
			if (context.bar) out.push(el("span", "tau-vsep"));
			else if (!node.vertical) out.push(el("div", "tau-hsep"));
			break;
		case "glue":
			if (context.bar && node.hext) out.push(el("span", "tau-glue"));
			// (a space of a given width: the one before the character at the
			// cursor in the footer)
			else if (context.footer && node.width) {
				const g = el("span", "tau-space");
				g.style.width = Math.round(node.width * 0.75) + "px";
				out.push(g);
			}
			break;
		case "color":
			// a patch of a colour (the colour of the text, in the footer)
			{
				const c = el("span", "tau-swatch");
				c.append(...label(node, context));
				out.push(c);
			}
			break;
		case "group":
			out.push(el(context.bar ? "span" : "div", "tau-group", node.label || ""));
			break;
		case "text":
			if (node.symbol && node.file) {
				// (the picture of a symbol, in a balloon)
				const e = el(context.bar ? "span" : "div", "tau-text");
				e.append(...label(node, context));
				out.push(e);
			}
			else out.push(el(context.bar ? "span" : "div", "tau-text" + (node.bold ? " tau-bold" : ""), node.label || ""));
			break;
		case "entry": out.push(renderEntry(node, context)); break;
		case "submenu": out.push(renderSubmenu(node, context)); break;
		}
	}
}

function renderEntry(node, context) {
	const b = el("button", node.button && context.dialog ? "tau-button" : "tau-entry");
	b.type = "button";
	b.disabled = !node.enabled;
	if (node.bold) b.classList.add("tau-bold");
	if (context.bar || context.tile || context.dialog) {
		b.append(...label(node, context));
		if (context.strip && node.icon && node.help) b.append(el("span", "tau-strip-label", node.help));
		if (node.check) b.classList.add("tau-pressed");
		const tip = tooltip(node);
		if (tip && !node.tip) b.title = tip;
	} else {
		b.append(el("span", "tau-check", CHECKS[node.check] || ""), ...label(node, context),
			el("span", "tau-shortcut", node.shortcut || ""));
		if (node.help && !node.tip) b.title = node.help;
	}
	b.addEventListener("click", () => { commitFields(b); invoke(node, context); });
	b.addEventListener("pointerenter", () => { if (!context.bar) closePopups(context.depth); });
	return b;
}

// A field sends its text when it is left (change), but a button of its
// dialog may be clicked while the field still has the keyboard, or in a
// browser which has not the focus of the system and so never says that
// the field is left: the texts not yet sent go before the button's command
function commitFields(button) {
	const d = button.closest(".tau-dialog");
	if (d) for (const f of d.querySelectorAll("input")) if (f.tauCommit) f.tauCommit();
}

function renderSubmenu(node, context) {
	const b = el("button", "tau-entry tau-submenu");
	b.type = "button";
	b.disabled = !node.enabled;
	if (node.bold) b.classList.add("tau-bold");
	if (context.bar || context.tile || context.dialog) {
		b.append(...label(node, context));
		if (context.strip && node.icon && node.help) b.append(el("span", "tau-strip-label", node.help));
		// (the menus of the footer open upwards)
		if (context.footer) b.append(el("span", "tau-arrow", "▴"));
		else if (node.icon || context.dialog) b.append(el("span", "tau-arrow", "▾"));
		const tip = tooltip(node);
		if (tip && !node.tip) b.title = tip;
	} else {
		b.append(el("span", "tau-check", ""), ...label(node, context), el("span", "tau-shortcut tau-arrow", "▸"));
	}
	const depth = context.bar ? 0 : context.depth || 0;
	// the menu of a bar opens under its button, or at its right when the bar
	// is a column (the icon bars at the left)
	const column = () => document.body.classList.contains("tau-bars-left") && !!b.closest("#tau-icons-0, #tau-icons-1");
	const open = () => openPopup(b, node, depth, context.footer ? "up" : (context.bar || context.dialog) && !column());
	b.tauOpen = open; // (for the keyboard: menuKey)
	// a right click on a tag of the footer selects it (the first entry of
	// its menu, Select), then opens the menu of the view, as a right click
	// in the document does
	if (context.footer) b.addEventListener("contextmenu", event => {
		event.preventDefault();
		if (b.disabled) return;
		closePopups(0);
		expand(node.contents).then(items => {
			const select = (items || []).find(n => n.kind === "entry");
			if (!select || !select.enabled) return;
			send({ t: "invoke", number: select.action });
			send({ t: "context", view: window.tau && window.tau.active ? window.tau.active.view : 0 });
		});
	});
	b.addEventListener("click", () => {
		if (b.classList.contains("tau-open")) closePopups(depth); else open();
	});
	// once a menu of a bar is open, the others open under the pointer
	b.addEventListener("pointerenter", event => {
		// (a finger has no hover: its tap is the click, which would close
		// what its arrival had just opened)
		if (event.pointerType === "touch") return;
		if (context.bar ? popups.length > 0 && !b.classList.contains("tau-open") : true) {
			if (!b.classList.contains("tau-open")) open();
		}
	});
	return b;
}

function closePopups(depth) {
	while (popups.length > depth) {
		const p = popups.pop();
		// (what watched its size goes with it)
		const f = fitted.get(p.element);
		if (f && f.observer) f.observer.disconnect();
		p.element.remove();
		p.button.classList.remove("tau-open");
	}
	if (footerRoomLater && !popups.length) { footerRoomLater = false; footerRoom(); }
}

async function openPopup(button, node, depth, below) {
	closePopups(depth);
	const popup = el("div", "tau-popup");
	popup.append(el("div", "tau-text", "…"));
	document.body.append(popup);
	button.classList.add("tau-open");
	const entry = { element: popup, button };
	popups.push(entry);
	place(popup, button, below);
	// (a menu of items which the page has already, or one asked of the core)
	const items = Array.isArray(node.items) ? node.items : await expand(node.contents);
	if (!popups.includes(entry)) return; // closed meanwhile
	popup.replaceChildren(...renderItems(items, { bar: false, depth: depth + 1 }));
	asMenu(popup);
	fit(popup);
	place(popup, button, below);
}

// The keys of an open menu, for those who do not use the pointer: the
// arrows go up and down its entries, right opens a submenu (or the next
// menu of the bar), left goes back (or to the menu before); Home and End.
// Return and space are those of the entries, which are buttons. True when
// the key was taken.
function entriesOf(popup) {
	return Array.from(popup.querySelectorAll(".tau-entry")).filter(b => !b.disabled && b.offsetParent !== null);
}
function focusEntry(popup, which) {
	const l = entriesOf(popup);
	if (!l.length) return;
	(which === "last" ? l[l.length - 1] : l[0]).focus({ preventScroll: false });
}
// once the contents of a menu came (they are asked of the core)
function whenFilled(entry, then) {
	const tries = Date.now();
	const look = () => {
		if (!popups.includes(entry)) return;
		if (entriesOf(entry.element).length) then(entry.element);
		else if (Date.now() - tries < 10000) setTimeout(look, 30);
	};
	look();
}
function openByKey(button) {
	if (!button.tauOpen) return;
	button.tauOpen();
	const entry = popups[popups.length - 1];
	if (entry && entry.button === button) whenFilled(entry, popup => focusEntry(popup, "first"));
}
function menuKey(event) {
	if (event.isComposing || event.altKey || event.ctrlKey || event.metaKey) return false;
	const key = event.key;
	if (!["ArrowDown", "ArrowUp", "ArrowRight", "ArrowLeft", "Home", "End"].includes(key)) return false;
	const inner = popups[popups.length - 1];
	const here = document.activeElement;
	const within = here && inner.element.contains(here);
	// (the arrows of a field of a menu are its own; the keyboard of the
	// view, which keeps it when a click does not move it, Safari, is not one)
	if (within && here.closest("input, select, textarea")) return false;
	const list = entriesOf(inner.element);
	if (key === "ArrowDown" || key === "ArrowUp" || key === "Home" || key === "End") {
		if (!list.length) return true;
		let i = within ? list.indexOf(here.closest(".tau-entry")) : -1;
		if (key === "Home") i = 0;
		else if (key === "End") i = list.length - 1;
		else if (i < 0) i = key === "ArrowDown" ? 0 : list.length - 1;
		else i = (i + (key === "ArrowDown" ? 1 : list.length - 1)) % list.length;
		list[i].focus();
		return true;
	}
	const bar = popups[0].button.closest("#tau-menu, .tau-bar");
	const tops = bar ? Array.from(bar.querySelectorAll(".tau-submenu")).filter(b => !b.disabled) : [];
	const t = tops.indexOf(popups[0].button);
	if (key === "ArrowRight") {
		const b = within && here.closest(".tau-submenu");
		if (b) { openByKey(b); return true; }
		if (t < 0) return false;
		const next = tops[(t + 1) % tops.length];
		closePopups(0);
		openByKey(next);
		return true;
	}
	// ArrowLeft
	if (popups.length > 1) {
		const back = inner.button;
		closePopups(popups.length - 1);
		back.focus();
		return true;
	}
	if (t < 0) return false;
	const before = tops[(t + tops.length - 1) % tops.length];
	closePopups(0);
	openByKey(before);
	return true;
}

// The context menu of a view, which the core describes when the right
// button is pressed there
function showContextMenu(items) {
	closePopups(0);
	const popup = el("div", "tau-popup");
	popup.append(...renderItems(items, { bar: false, depth: 1 }));
	asMenu(popup);
	document.body.append(popup);
	popups.push({ element: popup, button: el("span") });
	popup.style.maxHeight = (window.innerHeight - 8) + "px";
	fit(popup);
	const w = popup.offsetWidth, h = popup.offsetHeight;
	popup.style.left = Math.max(4, Math.min(contextAt.x, window.innerWidth - 4 - w)) + "px";
	popup.style.top = Math.max(4, Math.min(contextAt.y, window.innerHeight - 4 - h)) + "px";
}

// (for the readers of the screen: a menu and its items)
function asMenu(popup) {
	popup.setAttribute("role", "menu");
	for (const b of popup.querySelectorAll(":scope > .tau-entry, :scope > .tau-refreshable > .tau-entry"))
		b.setAttribute("role", "menuitem");
}

function keepInWindow(popup) {
	const r = popup.getBoundingClientRect();
	if (r.right > window.innerWidth - 4) popup.style.left = Math.max(4, window.innerWidth - 4 - r.width) + "px";
	if (r.bottom > window.innerHeight - 4) popup.style.top = Math.max(4, window.innerHeight - 4 - r.height) + "px";
}

// a menu under its button (in a bar), above it (below is "up": in the
// footer, under which there is no room) or at its right (in a menu), kept
// in the window
function place(popup, button, below) {
	const r = button.getBoundingClientRect();
	if (below === "up") {
		// (above the bar of the button, not only above the button)
		const bar = button.closest("#tau-footer") || button;
		const top = Math.min(r.top, bar.getBoundingClientRect().top);
		popup.style.maxHeight = Math.max(60, top - 8) + "px";
		const w = popup.offsetWidth, h = popup.offsetHeight;
		popup.style.left = Math.max(4, Math.min(r.left, window.innerWidth - 4 - w)) + "px";
		popup.style.top = Math.max(4, top - h) + "px";
		return;
	}
	let x = below ? r.left : r.right - 2, y = below ? r.bottom : r.top - 4;
	popup.style.maxHeight = (window.innerHeight - 8) + "px";
	const w = popup.offsetWidth, h = popup.offsetHeight;
	if (x + w > window.innerWidth - 4) x = below ? Math.max(4, window.innerWidth - 4 - w) : Math.max(4, r.left - w + 2);
	if (y + h > window.innerHeight - 4) y = Math.max(4, window.innerHeight - 4 - h);
	popup.style.left = x + "px";
	popup.style.top = y + "px";
}

// ---------------------------------------------------------------------------
// The interactive footer
// ---------------------------------------------------------------------------

// The core folds the outer tags of the path which do not fit in the room of
// the path (footer-split-path), counted in characters of some 7 pixels as
// it counts them (a name, and 3 for its separator and its chevron); the
// room is told again when it changes. What is still too wide is clipped
// on its left (the tags near the cursor stay in view).
const FOOTER_CHAR = 7;
let footerBudget = 0, footerRoomLater = false;

function footerRoom() {
	const path = document.getElementById("tau-footer-path");
	if (!path || !document.body.classList.contains("tau-footer-menus")) return;
	const room = path.clientWidth;
	if (room <= 0) return;
	const n = Math.max(12, Math.floor(room / FOOTER_CHAR));
	if (n === footerBudget) return;
	// (not while a menu of the footer is open: the core would send the
	// footer again, which closes it; the room is told when it closes. The
	// room changes with the words at the right of the footer, counted
	// when the core is idle, compact-menu.scm)
	if (popups.length && popups[0].button.closest("#tau-footer")) { footerRoomLater = true; return; }
	footerBudget = n;
	send({ t: "footer-budget", n });
}

function initFooter() {
	const path = document.getElementById("tau-footer-path");
	if (path) new ResizeObserver(() => footerRoom()).observe(path);
}

// ---------------------------------------------------------------------------
// Dialogs
// ---------------------------------------------------------------------------

const dialogs = new Map(); // number -> element
let dialogTop = 20;        // z-index of the dialog in front
let listCounter = 0;

function initDialogs() {
	document.addEventListener("keydown", event => {
		const d = event.target.closest && event.target.closest(".tau-dialog");
		if (!d) return;
		if (event.key === "Escape" && !popups.length) {
			event.preventDefault();
			send({ t: "close", id: Number(d.dataset.id) });
		}
	});
}

// a length of TeXmacs ("120px", "30em", "1w") for the style sheet, or none
function cssSize(s) {
	const m = /^(-?\d+(?:\.\d+)?)(px|em|ex|w|h)?$/.exec(s || "");
	if (!m) return null;
	if (m[2] === "w" || m[2] === "h") return Math.round(100 * Number(m[1])) + "%";
	return m[1] + (m[2] || "px");
}

function answer(node, ...args) {
	send({ t: "answer", number: node.answer, args });
}

function box(className, items, context) {
	const e = el("div", className);
	e.append(...renderItems(items, context));
	return e;
}

function labelled(node, control) {
	if (!node.label) return control;
	const row = el("label", "tau-setting");
	row.append(el("span", "tau-setting-label", node.label), control);
	return row;
}

// The element of the node of a dialog, added to out: the layouts are boxes
// there, where a bar or a menu takes their items in a row
function renderDialogItem(node, context, out) {
	const row = { ...context, row: true }, column = { ...context, row: false };
	switch (node.kind) {
	case "class":
		// the tab which is shown, among the tabs of the sections of a tool
		// (section-tabs, menu-define.scm): in the row of the others, marked
		if (node.name === "section-active-tab") {
			const items = renderItems(node.items, row);
			for (const e of items) e.classList.add("tau-section-current");
			out.push(...items);
			break;
		}
		out.push(box("tau-h", node.items, row));
		break;
	case "horizontal": case "hlist": case "minibar":
		out.push(box("tau-h", node.items, row));
		break;
	case "vertical": case "vlist": case "division":
		out.push(box("tau-v" + (node.name === "section-tabs" ? " tau-section-tabs" : ""), node.items, column));
		break;
	case "hsplit": out.push(box("tau-h tau-split", node.items, row)); break;
	case "vsplit": out.push(box("tau-v tau-split", node.items, column)); break;
	case "scrollable": out.push(box("tau-v tau-scrollable", node.items, column)); break;
	case "resize": {
		const e = box("tau-v tau-resize", node.items, column);
		const w = cssSize(node.width), h = cssSize(node.height);
		if (w && !w.endsWith("%")) e.style.width = w;
		if (h && !h.endsWith("%")) e.style.height = h;
		out.push(e);
		break;
	}
	case "box": {
		const e = el("fieldset", "tau-box");
		if (node.label) e.append(el("legend", "", node.label));
		e.append(...renderItems(node.items, column));
		out.push(e);
		break;
	}
	case "refreshable": {
		const e = el("div", "tau-refreshable");
		e.dataset.refresh = node.number;
		e.tauContext = context;
		e.append(...renderItems(node.items, context));
		out.push(e);
		break;
	}
	case "glue": {
		const e = el("div", "tau-space");
		if (context.row ? node.hext : node.vext) e.style.flex = "1";
		if (node.width) e.style.minWidth = node.width + "px";
		if (node.height) e.style.minHeight = node.height + "px";
		out.push(e);
		break;
	}
	case "separator":
		out.push(el("div", node.vertical ? "tau-vline" : "tau-hsep"));
		break;
	case "text": out.push(el("span", "tau-dialog-text", node.label || "")); break;
	case "group": out.push(el("div", "tau-dialog-group", node.label || "")); break;
	case "aligned": {
		const grid = el("div", "tau-aligned");
		for (const r of node.rows) {
			grid.append(box("tau-h tau-aligned-left", r.left, row), box("tau-h", r.right, row));
		}
		out.push(grid);
		break;
	}
	case "tabs": out.push(renderTabs(node, context)); break;
	case "view": { const c = makeView(node); if (c) out.push(c); break; }
	case "input": out.push(renderInput(node)); break;
	case "enum": out.push(labelled(node, renderEnum(node))); break;
	case "choice": out.push(renderChoice(node)); break;
	case "toggle": {
		const c = el("input", "tau-toggle");
		c.type = "checkbox";
		c.checked = node.on;
		c.disabled = !node.enabled;
		c.addEventListener("change", () => answer(node, c.checked));
		out.push(labelled(node, c));
		break;
	}
	case "color-input": out.push(renderColorInput(node)); break;
	case "ink": out.push(renderInk(node)); break;
	default:
		if (!node.unsupported) return false;
		out.push(el("span", "tau-unsupported", "[" + node.kind + "]"));
	}
	return true;
}

// A colour to choose: the picker of the browser, and the colours proposed
function renderColorInput(node) {
	const e = el("div", "tau-color-input");
	const picker = el("input", "tau-color-picker");
	picker.type = "color";
	picker.addEventListener("change", () => answer(node, picker.value));
	e.append(picker);
	for (const c of node.proposals || []) {
		const b = el("button", "tau-color-swatch");
		b.type = "button";
		b.title = c;
		b.style.background = c;
		b.addEventListener("click", () => answer(node, c));
		e.append(b);
	}
	return e;
}

// Ink: strokes drawn with the pointer. After each stroke the command gets
// all of them, each a list of points [x, y] in pixels, y going up (from the
// top of the box, as the other ports give them); a right click erases the
// strokes near the pointer
function renderInk(node) {
	const c = el("canvas", "tau-ink");
	const w = 320, h = 160, density = window.devicePixelRatio || 1;
	c.width = w * density; c.height = h * density;
	c.style.width = w + "px"; c.style.height = h + "px";
	const strokes = [];
	let stroke = null;
	const at = event => { const r = c.getBoundingClientRect(); return [event.clientX - r.left, event.clientY - r.top]; };
	const draw = () => {
		const g = c.getContext("2d");
		g.setTransform(density, 0, 0, density, 0, 0);
		g.clearRect(0, 0, w, h);
		g.strokeStyle = getComputedStyle(c).color || "#000";
		g.lineWidth = 2; g.lineCap = "round"; g.lineJoin = "round";
		for (const s of strokes) {
			g.beginPath();
			g.moveTo(s[0][0], s[0][1]);
			for (const p of s.length > 1 ? s : [s[0], s[0]]) g.lineTo(p[0], p[1]);
			g.stroke();
		}
	};
	const commit = () => answer(node, strokes.map(s => s.map(p => [Math.round(p[0]), -Math.round(p[1])])));
	c.addEventListener("contextmenu", event => event.preventDefault());
	c.addEventListener("pointerdown", event => {
		event.preventDefault();
		const p = at(event);
		if (event.button === 2) {
			const near = s => s.some(q => Math.hypot(q[0] - p[0], q[1] - p[1]) < 8);
			const n = strokes.length;
			for (let i = n - 1; i >= 0; i--) if (near(strokes[i])) strokes.splice(i, 1);
			if (strokes.length !== n) { draw(); commit(); }
			return;
		}
		if (event.button !== 0) return;
		c.setPointerCapture(event.pointerId);
		stroke = [p];
		strokes.push(stroke);
		draw();
	});
	c.addEventListener("pointermove", event => {
		if (!stroke) return;
		const p = at(event), q = stroke[stroke.length - 1];
		if (p[0] !== q[0] || p[1] !== q[1]) { stroke.push(p); draw(); }
	});
	const end = () => { if (stroke) { stroke = null; commit(); } };
	c.addEventListener("pointerup", end);
	c.addEventListener("pointercancel", end);
	return c;
}

function proposals(input, values) {
	if (!values || values.length < 2) return [];
	const list = el("datalist");
	list.id = "tau-list-" + (++listCounter);
	for (const v of values) { const o = el("option"); o.value = v; list.append(o); }
	input.setAttribute("list", list.id);
	return [list];
}

function renderInput(node) {
	const wrap = el("span", "tau-input-wrap");
	const input = el("input", "tau-input");
	// (the type of a field of a form is "name#form-n:type")
	input.type = /(^|:)password$/.test(String(node.type)) ? "password" : "text";
	input.value = node.value;
	input.disabled = !node.enabled;
	input.spellcheck = false;
	input.autocomplete = "off";
	input.dataset.field = String(node.type || "");
	input.addEventListener("input", () => { input.tauEdited = true; }); // (see keptField)
	const w = cssSize(node.width);
	if (w) { wrap.style.width = w; if (w.endsWith("%")) wrap.style.flex = "1"; }
	// the value goes when it is validated or left, as in the other
	// interfaces; return also validates a dialog which asks for values
	if (node.continuous) {
		// the text and the key at each key (the search bar): the keys which
		// do not change the text are told by themselves
		input.addEventListener("input", () => answer(node, [input.value, ""]));
		input.tauRetell = () => answer(node, [input.value, ""]); // (see restoreField)
		input.addEventListener("keydown", event => {
			// (not while an input method composes: its Enter chooses a
			// candidate. And the keys which edit the text of the field are
			// the field's: the arrows and the deletions with any modifier,
			// the start and the end, select all, copy, cut, paste, undo)
			if (event.isComposing || event.keyCode === 229) return;
			const key = keyName(event);
			// (a character is the field's, but for the spell checker the
			// digits choose a suggestion and + adds the word, as elsewhere)
			const spell = /^spell/.test(String(node.type || "").replace(/^[^:]*:/, ""));
			if (!key || ([...key].length === 1 && !(spell && /^[1-9+]$/.test(key)))) return;
			const base = key.replace(/^([SCAM]-)+/, "");
			if (["backspace", "delete", "left", "right", "home", "end", "space"].includes(base)) return;
			if ((event.ctrlKey || event.metaKey) && !event.altKey && ["a", "c", "v", "x", "z", "y"].includes(base.toLowerCase())) return;
			event.preventDefault();
			event.stopPropagation();
			answer(node, [input.value, key]);
		});
		wrap.append(input);
		return wrap;
	}
	let sent = node.value;
	const commit = () => { if (input.value !== sent) { sent = input.value; answer(node, sent); } };
	input.addEventListener("change", commit);
	input.tauCommit = commit; // (see commitFields)
	input.addEventListener("keydown", event => {
		// (the Enter which chooses a candidate of an input method is not
		// the one which validates)
		if (event.key !== "Enter" || event.isComposing || event.keyCode === 229) return;
		sent = input.value;
		answer(node, sent);
		const d = input.closest(".tau-dialog");
		const buttons = d && d.tauSubmit ? d.querySelectorAll(".tau-button") : [];
		if (buttons.length) buttons[buttons.length - 1].click();
	});
	wrap.append(input, ...proposals(input, node.proposals));
	return wrap;
}

function renderEnum(node) {
	if (node.editable) {
		const input = el("input", "tau-input");
		input.value = node.value;
		input.disabled = !node.enabled;
		const wrap = el("span", "tau-input-wrap");
		const w = cssSize(node.width);
		if (w && !w.endsWith("%")) wrap.style.width = w;
		let sent = node.value;
		const commit = () => { if (input.value !== sent) { sent = input.value; answer(node, sent); } };
		input.addEventListener("change", commit);
		input.tauCommit = commit; // (see commitFields)
		wrap.append(input, ...proposals(input, node.values.concat([""])));
		return wrap;
	}
	const select = el("select", "tau-enum");
	select.disabled = !node.enabled;
	for (const v of node.values) {
		const o = el("option", "", v);
		o.value = v;
		o.selected = v === node.value;
		select.append(o);
	}
	const w = cssSize(node.width);
	if (w && !w.endsWith("%")) select.style.width = w;
	select.addEventListener("change", () => answer(node, select.value));
	return select;
}

// a list of which one or several are chosen, with a filter or without
function renderChoice(node) {
	const select = el("select", "tau-choice");
	select.multiple = node.multiple;
	select.disabled = !node.enabled;
	const fill = filter => {
		const shown = node.values.filter(v => !filter || v.toLowerCase().includes(filter.toLowerCase()));
		select.size = Math.max(2, Math.min(shown.length, 12));
		select.replaceChildren(...shown.map(v => {
			const o = el("option", "", v);
			o.value = v;
			o.selected = node.chosen.includes(v);
			return o;
		}));
	};
	if (node.filter === undefined) {
		fill("");
		select.addEventListener("change", () => {
			const chosen = Array.from(select.selectedOptions, o => o.value);
			answer(node, node.multiple ? chosen : chosen[0] || "");
		});
		return select;
	}
	const e = el("div", "tau-v");
	const input = el("input", "tau-input");
	input.value = node.filter;
	input.placeholder = "Filter";
	fill(node.filter);
	input.addEventListener("input", () => fill(input.value));
	select.addEventListener("change", () => answer(node, select.value, input.value));
	e.append(input, select);
	return e;
}

function renderTabs(node, context) {
	const e = el("div", "tau-tabs"), strip = el("div", "tau-tab-strip"), pages = [];
	e.append(strip);
	node.tabs.forEach((tab, i) => {
		const b = el("button", "tau-tab");
		b.type = "button";
		if (tab.icon) b.append(...label({ icon: tab.icon, file: tab.file }, context));
		b.append(...renderItems(tab.label, { ...context, row: true }));
		const page = box("tau-v tau-tab-page", tab.items, { ...context, row: false });
		page.hidden = i !== 0;
		b.classList.toggle("tau-current", i === 0);
		b.addEventListener("click", () => {
			pages.forEach((p, j) => { p.hidden = j !== i; });
			strip.querySelectorAll(".tau-tab").forEach((t, j) => t.classList.toggle("tau-current", j === i));
		});
		strip.append(b);
		pages.push(page);
		e.append(page);
	});
	return e;
}

function showDialog(m) {
	let d = dialogs.get(m.id);
	const made = !d;
	if (!d) {
		d = el("div", "tau-dialog");
		d.dataset.id = m.id;
		const bar = el("div", "tau-dialog-title"), title = el("span", "tau-dialog-name");
		title.id = "tau-dialog-name-" + m.id;
		d.setAttribute("role", "dialog");
		d.setAttribute("aria-labelledby", title.id);
		const close = el("button", "tau-dialog-close", "×");
		close.type = "button";
		close.title = "Close";
		close.addEventListener("click", () => send({ t: "close", id: m.id }));
		bar.append(title, close);
		d.append(bar, el("div", "tau-dialog-body tau-v"));
		document.body.append(d);
		dialogs.set(m.id, d);
		// each new dialog a bit lower than the one before
		const n = dialogs.size - 1;
		d.style.left = `calc(50% + ${24 * n}px)`;
		d.style.top = `${90 + 24 * n}px`;
		d.addEventListener("pointerdown", () => { d.style.zIndex = ++dialogTop; }, true);
		drag(d, bar);
	}
	d.tauSubmit = !!m.submit;
	// (a dialog which is a page, the preferences of the compact interface:
	// over the whole of the views, not moved)
	if (m.page) d.classList.add("tau-dialog-page");
	d.style.zIndex = ++dialogTop;
	d.querySelector(".tau-dialog-name").textContent = m.title;
	const body = d.querySelector(".tau-dialog-body");
	body.replaceChildren(...renderItems(m.items, { dialog: true, row: false }));
	if (!m.page) keepDialogInWindow(d);
	// (the keyboard goes to a dialog when it comes, not when it is sent
	// again: the field which the user types in keeps it)
	if (!made) return;
	const first = body.querySelector("input:not([type=checkbox]):not(:disabled)");
	if (first) { first.focus(); first.select(); }
	else { d.tabIndex = -1; d.focus(); }
}

// A dialog is kept in the window (a short window, a phone): its buttons at
// the bottom stay within reach
function keepDialogInWindow(d) {
	const r = d.getBoundingClientRect(), w = window.innerWidth, h = window.innerHeight;
	if (r.left < 8 || r.right > w - 8) {
		d.style.transform = "none";
		d.style.left = Math.max(8, Math.min(r.left, w - 8 - r.width)) + "px";
	}
	if (r.bottom > h - 8) d.style.top = Math.max(8, h - 8 - r.height) + "px";
}

function removeDialog(id) {
	const d = dialogs.get(id);
	if (!d) return;
	// (the keyboard goes back to the document unless a field of another
	// dialog has it: a view in the dialog which goes typed through the
	// text area of the page, which is not inside it)
	const at = document.activeElement;
	const elsewhere = at && at.closest && at.closest(".tau-dialog") && !d.contains(at);
	dialogs.delete(id);
	d.remove();
	if (!elsewhere) afterAction();
}

// a dialog is moved by its title
function drag(d, bar) {
	bar.addEventListener("pointerdown", event => {
		if (event.target.closest("button")) return;
		const r = d.getBoundingClientRect(), dx = event.clientX - r.left, dy = event.clientY - r.top;
		d.style.transform = "none";
		const move = e => {
			d.style.left = Math.max(0, Math.min(window.innerWidth - 40, e.clientX - dx)) + "px";
			d.style.top = Math.max(0, Math.min(window.innerHeight - 24, e.clientY - dy)) + "px";
		};
		move(event);
		bar.setPointerCapture(event.pointerId);
		bar.addEventListener("pointermove", move);
		// (the end of the drag, or its loss: a touch which the browser takes)
		const end = () => { bar.removeEventListener("pointermove", move); bar.removeEventListener("pointerup", end); bar.removeEventListener("pointercancel", end); };
		bar.addEventListener("pointerup", end);
		bar.addEventListener("pointercancel", end);
	});
}

// ---------------------------------------------------------------------------
// What does not fit
// ---------------------------------------------------------------------------

// A bar or a menu whose items do not fit scrolls (with the wheel too), and
// shows a chevron at each end where there is more: a click moves by most of
// what is seen, holding it goes on, and in a menu the pointer over it is
// enough. The chevrons are items of no size which stick to the ends; they
// are put back when the items are replaced.
const fitted = new WeakMap(); // container -> its two chevrons

function chevron(c, end) {
	const anchor = el("span", "tau-chev tau-chev-" + end), b = el("button", "tau-chevron");
	b.type = "button";
	b.tabIndex = -1;
	anchor.append(b);
	let timer = null;
	const step = amount => {
		const column = c.classList.contains("tau-fit-column"), sign = end === "prev" ? -1 : 1;
		const d = sign * (amount || 0.7 * (column ? c.clientHeight : c.clientWidth));
		c.scrollBy({ left: column ? 0 : d, top: column ? d : 0, behavior: amount ? "auto" : "smooth" });
	};
	const stop = () => { if (timer) { clearInterval(timer); timer = null; } };
	b.addEventListener("pointerdown", event => {
		event.preventDefault();
		event.stopPropagation();
		step();
		stop();
		timer = setInterval(() => { if (b.isConnected) step(12); else stop(); }, 30);
	});
	b.addEventListener("pointerup", stop);
	b.addEventListener("pointercancel", stop);
	b.addEventListener("pointerleave", stop);
	b.addEventListener("click", event => event.stopPropagation());
	// in a menu the pointer over the chevron scrolls
	b.addEventListener("pointerenter", () => {
		if (!c.classList.contains("tau-popup")) return;
		stop();
		// (until the pointer leaves, or the menu goes under it)
		timer = setInterval(() => { if (b.isConnected) step(8); else stop(); }, 30);
	});
	return anchor;
}

function updateFit(c) {
	const f = fitted.get(c);
	if (!f || !f.prev.isConnected) return;
	const column = getComputedStyle(c).flexDirection === "column";
	c.classList.toggle("tau-fit-column", column);
	const at = column ? c.scrollTop : c.scrollLeft;
	const most = column ? c.scrollHeight - c.clientHeight : c.scrollWidth - c.clientWidth;
	f.prev.classList.toggle("tau-shown", at > 1);
	f.next.classList.toggle("tau-shown", at < most - 1);
	f.prev.firstChild.textContent = column ? "▴" : "‹";
	f.next.firstChild.textContent = column ? "▾" : "›";
}

// The menu bar behind one button (the compact interface, ?ui=compact): its
// menus as the entries of one menu, each opening at its side; the button
// opens it, or closes it when it is open
export function menuButton(button) {
	// (the bar comes as rows, a horizontal list: in a menu they would be
	// rows too; its entries are taken out of them, one under the other)
	const column = items => (items || []).flatMap(n =>
		(n.kind === "hlist" || n.kind === "horizontal") ? column(n.items) : [n]);
	const open = () => { if (lastItems.menu) openPopup(button, { items: column(lastItems.menu) }, 0, true); };
	button.addEventListener("click", () => {
		if (popups.length && popups[0].button === button) closePopups(0); else open();
	});
	button.tauOpen = open;
}

// The strip of the compact interface shows the names of its buttons when
// they all fit in the row, else only their icons (their names are their
// tooltips): measured with the names, after each description and when the
// row changes its width
const stripWatched = new WeakSet();
function stripLabels(bar) {
	bar.classList.remove("tau-strip-icons");
	if (bar.scrollWidth > bar.clientWidth + 1) bar.classList.add("tau-strip-icons");
	if (stripWatched.has(bar)) return;
	stripWatched.add(bar);
	let width = bar.clientWidth;
	new ResizeObserver(() => {
		if (bar.clientWidth === width) return;
		width = bar.clientWidth;
		stripLabels(bar);
	}).observe(bar);
}

export function fit(c) {
	let f = fitted.get(c);
	if (!f) {
		f = { prev: chevron(c, "prev"), next: chevron(c, "next") };
		fitted.set(c, f);
		c.addEventListener("scroll", () => updateFit(c), { passive: true });
		f.observer = new ResizeObserver(() => updateFit(c));
		f.observer.observe(c);
		// the wheel moves a row sideways
		c.addEventListener("wheel", event => {
			if (c.classList.contains("tau-fit-column") || !event.deltaY || event.deltaX) return;
			if (c.scrollWidth <= c.clientWidth) return;
			c.scrollLeft += event.deltaY;
			event.preventDefault();
		}, { passive: false });
	}
	f.prev.remove();
	f.next.remove();
	// (a bar with nothing in it stays empty, and is not shown)
	if (!c.firstElementChild) return;
	c.prepend(f.prev);
	c.append(f.next);
	updateFit(c);
}

// ---------------------------------------------------------------------------
// Tooltips
// ---------------------------------------------------------------------------

// A balloon which is not a text (a tip made of widgets, as the nodes of a
// dialog): shown near the item after the pointer rests on it, in the same
// place as a title, and taken away when the pointer leaves.
const TIP_DELAY = 400;
let tipBox = null;

function hideTip() {
	if (tipBox) { tipBox.remove(); tipBox = null; }
}

function attachTip(target, nodes, context) {
	let timer = 0;
	target.addEventListener("pointerenter", event => {
		if (event.pointerType === "touch") return;
		clearTimeout(timer);
		timer = setTimeout(() => {
			hideTip();
			// (its menu may have closed meanwhile)
			if (!target.isConnected) return;
			const box = el("div", "tau-tooltip tau-balloon");
			box.append(...renderItems(nodes, { bar: false, tip: true, depth: 0 }));
			box.style.pointerEvents = "none";
			document.body.append(box);
			tipBox = box;
			const r = target.getBoundingClientRect();
			const w = box.offsetWidth, h = box.offsetHeight;
			box.style.left = Math.max(2, Math.min(r.left, window.innerWidth - w - 8)) + "px";
			const below = r.bottom + 4;
			box.style.top = Math.max(2, below + h > window.innerHeight - 4 ? r.top - h - 4 : below) + "px";
		}, TIP_DELAY);
	});
	const leave = () => { clearTimeout(timer); hideTip(); };
	target.addEventListener("pointerleave", leave);
	target.addEventListener("click", leave);
}

// A tooltip of a document (the text of a reference, a note...): a view
// which the core draws, shown over the view which has the keyboard, at a
// place counted from its top left corner. The core takes it away.
const tooltips = new Map(); // id -> element

function showTooltip(m) {
	const old = tooltips.get(m.id);
	if (old) { old.remove(); tooltips.delete(m.id); }
	if (!m.view) return;
	const canvas = makeView({ view: m.view, width: m.width, height: m.height, input: false });
	if (!canvas) return;
	const box = el("div", "tau-tooltip");
	box.append(canvas);
	document.body.append(box);
	tooltips.set(m.id, box);
	const pane = document.querySelector(".tau-pane.tau-active .tau-canvas") || document.querySelector(".tau-canvas");
	const r = pane ? pane.getBoundingClientRect() : { left: 0, top: 0 };
	const x = r.left + m.x, y = r.top + m.y;
	box.style.left = Math.max(2, Math.min(x, window.innerWidth - m.width - 8)) + "px";
	box.style.top = Math.max(2, Math.min(y, window.innerHeight - m.height - 8)) + "px";
}
