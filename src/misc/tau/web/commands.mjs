// A field in the top row (?ui=compact) which finds any entry of the menus by
// its name and runs it: Ctrl/Cmd-K, or a click in the field. The core gives
// the entries of the menu bar and of all its submenus ("commands": the
// label, the labels of the menus above it, the shortcut, whether it can be
// chosen, the number of its action; menu-serial.scm, tau-index-menu), when
// the field is entered and once after the start; an entry is run as an
// entry of a menu is ("invoke"). The numbers are those of the last index:
// a new one forgets them, so the index is asked again each time the field
// is entered, and the list shows the old one meanwhile.

let send = null, afterAction = () => {};
let entries = [];        // the last index of the core
let asked = false;       // an index is on its way
let field = null, list = null;
let shown = [];          // the entries of the list, in its order
let current = 0;         // the one which Return runs
const RECENT_KEY = "tau-recent-commands";

function el(tag, className, text) {
	const e = document.createElement(tag);
	if (className) e.className = className;
	if (text !== undefined) e.textContent = text;
	return e;
}

// the entries run last, by their label and path (in the storage of the
// browser, when it lets the page have one)
function recent() {
	try { return JSON.parse(localStorage.getItem(RECENT_KEY) || "[]"); } catch (e) { return []; }
}
function remember(entry) {
	const key = keyOf(entry);
	const l = [key, ...recent().filter(k => k !== key)].slice(0, 12);
	try { localStorage.setItem(RECENT_KEY, JSON.stringify(l)); } catch (e) {}
}
const keyOf = e => e.path.join("›") + "›" + e.label;

function ask() {
	if (asked) return;
	asked = true;
	send({ t: "commands" });
}

// the words typed, each in the label or the path, the label first
function search(query) {
	const words = query.toLowerCase().split(/\s+/).filter(Boolean);
	if (!words.length) {
		const byKey = new Map(entries.map(e => [keyOf(e), e]));
		return recent().map(k => byKey.get(k)).filter(Boolean);
	}
	const scored = [];
	for (const e of entries) {
		const label = e.label.toLowerCase(), path = e.path.join(" ").toLowerCase();
		let score = 0, ok = true;
		for (const w of words) {
			if (label.startsWith(w)) score += 6;
			else if (new RegExp("\\b" + w.replace(/[.*+?^${}()|[\]\\]/g, "\\$&")).test(label)) score += 4;
			else if (label.includes(w)) score += 2;
			else if (path.includes(w)) score += 1;
			else { ok = false; break; }
		}
		if (!ok) continue;
		if (!e.enabled) score -= 3;
		score -= e.path.length * 0.1; // (the shallower first)
		scored.push([score, e]);
	}
	scored.sort((a, b) => b[0] - a[0]);
	return scored.slice(0, 40).map(x => x[1]);
}

function render() {
	shown = search(field.value);
	current = Math.min(current, Math.max(0, shown.length - 1));
	list.replaceChildren();
	if (!entries.length) {
		list.append(el("div", "tau-cmd-note", "Reading the menus…"));
	} else if (!shown.length) {
		list.append(el("div", "tau-cmd-note", field.value.trim() ? "No command of that name" : "Type the name of a command"));
	}
	shown.forEach((e, i) => {
		const row = el("button", "tau-cmd-row" + (i === current ? " tau-cmd-current" : ""));
		row.type = "button";
		row.disabled = !e.enabled;
		row.id = "tau-cmd-" + i;
		row.setAttribute("role", "option");
		row.setAttribute("aria-selected", String(i === current));
		const name = el("span", "tau-cmd-label", e.label + (e.check ? "  " + (e.check === "v" ? "✓" : "●") : ""));
		row.append(name, el("span", "tau-cmd-path", e.path.join(" › ")));
		if (e.shortcut) row.append(el("span", "tau-cmd-key", e.shortcut));
		row.addEventListener("pointerdown", event => event.preventDefault()); // (the field keeps the keyboard)
		row.addEventListener("click", () => run(e));
		list.append(row);
	});
	field.setAttribute("aria-activedescendant", shown.length ? "tau-cmd-" + current : "");
	list.hidden = false;
}

function run(e) {
	if (!e || !e.enabled) return;
	remember(e);
	close();
	send({ t: "invoke", number: e.action });
	afterAction();
}

function close() {
	if (list) list.hidden = true;
	if (field) { field.value = ""; field.blur(); }
	collapse();
}

// The search is a button in the row of the strip until it is used: then a
// field over the end of the strip (nothing moves), which goes when it is
// left
let box = null;
function expand() {
	box.classList.add("tau-cmd-open");
	field.focus();
	// (the field which was not shown gets the keyboard without a focus
	// event in some browsers: what entering it does is done here)
	opened();
}
function opened() {
	asked = false;
	ask();
	current = 0;
	render();
	field.setAttribute("aria-expanded", "true");
}
function collapse() {
	if (box) box.classList.remove("tau-cmd-open");
}

export function init(options) {
	send = options.send;
	afterAction = options.afterAction || afterAction;
	const top = document.getElementById("tau-top");
	box = el("div", "tau-cmd");
	const open = el("button", "tau-entry tau-cmd-open-button");
	open.type = "button";
	open.title = "Search the commands (" + (/Mac|iPhone|iPad/.test(navigator.platform) ? "⌘K" : "Ctrl+K") + ")";
	open.setAttribute("aria-label", "Search the commands");
	open.innerHTML = '<svg width="16" height="16" viewBox="0 0 16 16" aria-hidden="true"><circle cx="6.5" cy="6.5" r="4.5" fill="none" stroke="currentColor" stroke-width="1.6"/><path d="M10 10l4.5 4.5" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/></svg>';
	open.addEventListener("click", expand);
	field = el("input", "tau-cmd-field");
	field.type = "search";
	field.placeholder = "Search the commands  (" + (/Mac|iPhone|iPad/.test(navigator.platform) ? "⌘K" : "Ctrl+K") + ")";
	field.setAttribute("aria-label", "Search the commands");
	field.setAttribute("role", "combobox");
	field.setAttribute("aria-controls", "tau-cmd-list");
	field.setAttribute("aria-expanded", "false");
	field.autocomplete = "off";
	field.spellcheck = false;
	list = el("div", "tau-cmd-list");
	list.id = "tau-cmd-list";
	list.setAttribute("role", "listbox");
	list.hidden = true;
	box.append(open, field, list);
	top.insertBefore(box, top.querySelector(".tau-compact-tools"));
	field.addEventListener("focus", () => { if (list.hidden) opened(); });
	field.addEventListener("blur", () => { list.hidden = true; field.setAttribute("aria-expanded", "false"); field.value = ""; collapse(); });
	field.addEventListener("input", () => { current = 0; render(); });
	field.addEventListener("keydown", event => {
		if (event.isComposing) return;
		if (event.key === "ArrowDown") { current = Math.min(current + 1, shown.length - 1); render(); event.preventDefault(); }
		else if (event.key === "ArrowUp") { current = Math.max(current - 1, 0); render(); event.preventDefault(); }
		else if (event.key === "Enter") { run(shown[current]); event.preventDefault(); }
		else if (event.key === "Escape") { close(); afterAction(); event.preventDefault(); }
		// (the keys of the field are its own: the view does not get them)
		event.stopPropagation();
	});
	// Ctrl/Cmd-K, wherever the keyboard is: before the view takes the key
	document.addEventListener("keydown", event => {
		if ((event.ctrlKey || event.metaKey) && !event.altKey && !event.shiftKey && event.key.toLowerCase() === "k") {
			event.preventDefault();
			event.stopPropagation();
			expand();
		}
	}, true);
	// the index once after the start, so that the first search has it
	setTimeout(ask, 4000);
}

// the index which the core sends
export function handle(m) {
	if (m.t !== "commands") return false;
	asked = false;
	entries = (m.entries || []).filter(e => e && e.label && Array.isArray(e.path));
	if (field && document.activeElement === field) render();
	return true;
}
