// The core of Tau on the desktop (src/Tau/tau_native.cpp) without the
// shell and without a display: the messages which the shell sends are
// written to the core, and what it says back (the frames of tau_native.cpp)
// is checked. What is not input goes to Scheme (tau-call in
// TeXmacs/progs/kernel/gui/tau-turn.scm): the buffers of the tabs, a
// context menu, the answers of the dialogs, the bars.
//
//   node misc/tau/test/native-test.mjs --core build-tau-native/tau_core
//        --texmacs TeXmacs [--keep]
//
// (misc/tau/native/Makefile: make native-check.) The home directory is
// made for the run and thrown away after it (--keep keeps it).

import { spawn, execFileSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";

const arg = name => { const i = process.argv.indexOf("--" + name); return i < 0 ? null : process.argv[i + 1]; };
const core = path.resolve(arg("core") || "build-tau-native/tau_core");
const texmacs = path.resolve(arg("texmacs") || "TeXmacs");
const keep = process.argv.includes("--keep");

const root = fs.mkdtempSync(path.join(os.tmpdir(), "tau-native-test-"));
const home = path.join(root, "home");
fs.mkdirSync(home, { recursive: true });

// the core: what it is told on its input, what it says on the descriptor 3
const child = spawn(core, [], {
	env: { ...process.env, TEXMACS_PATH: texmacs, TEXMACS_HOME_PATH: path.join(home, ".TeXmacs"),
		HOME: home, TAU_FD: "3", TAU_DESKTOP: "1" },
	stdio: ["pipe", "pipe", "pipe", "pipe"]
});
let output = "";
child.stdout.on("data", d => { output += d; });
child.stderr.on("data", d => { output += d; });

// the frames: a tag of four letters, a length, the bytes
const messages = [];
let buffer = Buffer.alloc(0);
child.stdio[3].on("data", d => {
	buffer = Buffer.concat([buffer, d]);
	while (buffer.length >= 8) {
		const tag = buffer.toString("latin1", 0, 4), n = buffer.readUInt32LE(4);
		if (buffer.length < 8 + n) break;
		const body = buffer.subarray(8, 8 + n);
		buffer = buffer.subarray(8 + n);
		if (tag === "JSON") {
			const [kind, part, json] = body.toString("utf8").split("\0");
			let m;
			try { m = JSON.parse(json); } catch (e) { m = { notJSON: json }; }
			const one = x => messages.push({ tag, ...x });
			if (kind === "batch" && m.msgs) m.msgs.forEach(one);
			else one({ ...m, t: kind, part });
		}
		else messages.push({ tag, text: tag === "PANT" || tag === "DLST" ? "" : body.toString("utf8") });
	}
});

const say = line => child.stdin.write(line + "\n");
const sleep = ms => new Promise(r => setTimeout(r, ms));
let ended = false;
child.on("exit", () => { ended = true; });

// the first message since index from which fits, within the time
async function waitFor(from, fits, ms = 60000) {
	for (const end = Date.now() + ms; Date.now() < end && !ended; await sleep(50)) {
		const i = messages.findIndex((m, k) => k >= from && fits(m));
		if (i >= 0) return messages[i];
	}
	return null;
}
let pings = 0;
// everything which the core had to do before is done (a ping is answered
// after what came before it)
async function settle() {
	const id = "p" + (++pings), from = messages.length;
	say("ping " + id);
	return await waitFor(from, m => m.tag === "PONG" && m.text === id);
}

const failures = [];
function check(what, ok, got) {
	console.log((ok ? "ok      " : "FAILED  ") + what + (ok || got === undefined ? "" : ": " + JSON.stringify(got).slice(0, 300)));
	if (!ok) failures.push(what);
}

const lastState = () => [...messages].reverse().find(m => m.t === "buffers");

try {
	const hello = await waitFor(0, m => m.tag === "HELO", 120000);
	check("the core says what it is", hello && /^\d+$/.test(hello.text), hello);
	// (started: its first document at a place, with a view)
	const first = await waitFor(0, m => m.t === "buffers" && m.windows && m.windows.length > 0, 120000);
	check("the state of the buffers and of the places", !!first, first);
	if (!first) throw new Error("no state");
	const { window: place, view } = first.windows[0];
	check("a place shows a buffer of the state",
		first.buffers.some(b => b.name === first.windows[0].buffer), first);
	check("the bars of the page are named", typeof first.bars === "string", first.bars);
	const menu = messages.find(m => m.t === "chrome" && m.part === "menu");
	// (its entries in a row: File, Edit, Insert...)
	const top = menu && menu.items && menu.items[0];
	check("the menu bar is described", top && Array.isArray(top.items) &&
		top.items.filter(x => x.kind === "submenu").length > 3, menu);

	// a new document at the place: the state has one buffer more
	let from = messages.length;
	say(`buffer new ${place} ${first.windows[0].buffer}`);
	const two = await waitFor(from, m => m.t === "buffers" && m.buffers.length === first.buffers.length + 1);
	check("a new document from the tabs", !!two, lastState());

	// back to the first one, by its name
	from = messages.length;
	say(`buffer switch ${place} ${first.windows[0].buffer}`);
	const back = await waitFor(from, m => m.t === "buffers" &&
		m.windows.some(w => w.window === place && w.buffer === first.windows[0].buffer));
	check("a buffer shown again from the tabs", !!back, lastState());

	// a name which is no name, and a place which is none: nothing happens
	from = messages.length;
	say(`buffer switch 9999 ${first.windows[0].buffer}`);
	say("buffer switch " + place + " a\\nb");
	check("a wrong buffer message is ignored", !!(await settle()) && !ended);

	// the context menu of the view, as a tag of the footer asks it
	from = messages.length;
	say(`popup ${view}`);
	const popup = await waitFor(from, m => m.t === "popup");
	check("the context menu of a view", popup && popup.part === String(view) && Array.isArray(popup.items), popup);

	// an action and an answer which are no longer kept: the core goes on
	say("invoke 99999999");
	say('answer 99999999 "text" 1 #t (list "a" 2)');
	say("answer 1 (eval \"x\")");
	say("close 99999999");
	check("numbers which are not kept, and answers which are not data", !!(await settle()) && !ended);

	// a bar hidden and shown by Scheme (the outbox, at the end of the turn)
	from = messages.length;
	say('scheme (tau-set-visible "icons-2" #f)');
	const hidden = await waitFor(from, m => m.t === "visible" && m.part === "icons-2");
	check("a bar hidden", hidden && hidden.visible === false, hidden);
	say('scheme (tau-set-visible "icons-2" #t)');
	await settle();

	// the file chosen for no question: the core goes on
	say("chosen 12345 /no/such/file.tm");
	check("a file for no question", !!(await settle()) && !ended);

	// the paper dark on the screen (tau-theme 1, screen_dark_paper), not in
	// a PDF: its page is white (drawn by mutool, when there is one)
	const pdf = path.join(root, "dark-paper.pdf");
	say("scheme (tau-theme 1)");
	say(`scheme (begin (insert "Some text on the paper.") (print-to-file (system->url "${pdf}")))`);
	await settle();
	check("a PDF exported with the paper dark on the screen", fs.existsSync(pdf));
	let mutool = null;
	try { mutool = execFileSync("which", ["mutool"], { encoding: "utf8" }).trim(); } catch (e) {}
	if (mutool && fs.existsSync(pdf)) {
		const pgm = path.join(root, "dark-paper.pgm");
		execFileSync(mutool, ["draw", "-q", "-r", "20", "-c", "gray", "-o", pgm, pdf, "1"]);
		// (P5, the width, the height, the maximum, then a byte a pixel)
		const b = fs.readFileSync(pgm);
		const head = b.toString("latin1", 0, 40).split(/\s+/);
		const w = +head[1], h = +head[2];
		const start = b.length - w * h;
		const at = (x, y) => b[start + y * w + x];
		check("the paper of the PDF is white", at(Math.floor(w / 2), Math.floor(h * 0.9)) > 230, at(Math.floor(w / 2), Math.floor(h * 0.9)));
	}
	say("scheme (tau-theme 0)");
	await settle();
}
catch (error) {
	check("the test ran to its end", false, String(error && error.stack || error));
}

// the end: the input is closed, the core saves aside what is not saved and
// ends
child.stdin.end();
for (const end = Date.now() + 30000; Date.now() < end && !ended; ) await sleep(100);
if (!ended) { child.kill(); check("the core ends when its input is closed", false); }
if (failures.length) console.log(output.split("\n").slice(-30).join("\n"));
if (!keep) fs.rmSync(root, { recursive: true, force: true });
else console.log("home: " + home);
console.log(`native: ${failures.length ? failures.length + " failed" : "all passed"}`);
process.exit(failures.length ? 1 : 0);
