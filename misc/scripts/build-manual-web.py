#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
Build the TeXmacs manuals as a static web site.

The script drives a TeXmacs binary (in particular one built with the new
Scheme interpreter) in order to convert every manual source file (`*.tm`)
below a documentation root into a standalone HTML tree:

    <out>/index.html          landing page + table of contents
    <out>/assets/             local css/js/images (no network needed)
    <out>/main/...            one HTML page per manual source file
    <out>/devel/...
    <out>/about/...

Conversion uses the regular TeXmacs HTML exporter, so the result is the same
as File -> Export -> Html.  A few things are fixed up afterwards:

  * references to texmacs.org style sheets, scripts and logos are redirected
    to the local `assets` directory;
  * absolute `file://` references are rewritten to relative URLs, so that the
    output tree can be served from any directory;
  * a navigation bar (home / manuals / language switcher) is inserted;
  * a landing page with links to all manuals and pages is generated;
  * the `<class>` elements produced by the exporter become `<span>`, and the
    pages get a viewport meta tag.

Formulas can be rendered with MathJax (default), as images, or as plain
HTML/CSS approximations.

Usage examples

    # all languages, MathJax formulas, 4 parallel TeXmacs workers
    misc/scripts/build-manual-web.py

    # only English and Chinese, formulas as images, into build/site
    misc/scripts/build-manual-web.py --langs en,zh --math images \\
        --out build/site

    # explicit binary and data directory
    misc/scripts/build-manual-web.py \\
        --texmacs build/guile-cpp/TeXmacs.app/Contents/MacOS/TeXmacs \\
        --share build/guile-cpp/TeXmacs

Requirements: Python 3.8+, a TeXmacs executable, and a writable TeXmacs
home directory (`--home`, default `build/tm-home`).
"""

from __future__ import annotations

import argparse
import hashlib
import html as html_module
import os
import re
import shutil
import subprocess
import sys
import tempfile
import threading
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from urllib.parse import unquote, urlparse

SCRIPT_DIR = Path(__file__).resolve().parent
DEFAULT_ASSETS = SCRIPT_DIR / "manual-web" / "assets"

LANG_RE = re.compile(r"^(?P<base>.*)\.(?P<lang>[a-z]{2})\.tm$")
PAGE_RE = re.compile(r"^(?P<base>.*)\.(?P<lang>[a-z]{2})\.(?P<ext>html|xhtml)$")
TITLE_RE = re.compile(r"<title[^>]*>(.*?)</title>", re.IGNORECASE | re.DOTALL)
BODY_RE = re.compile(r"<body(?P<attrs>[^>]*)>", re.IGNORECASE)
HEAD_END_RE = re.compile(r"</head>", re.IGNORECASE)
HREF_RE = re.compile(r'(?:href|src)="([^"]+)"')
FILE_URL_ATTR_RE = re.compile(r'(?P<attr>href|src)="(?P<url>file://[^"]*)"')

# Language codes in the order in which they are usually listed.
LANG_ORDER = ["en", "fr", "de", "es", "it", "pt", "pl", "zh"]

LANG_NAMES = {
    "de": "Deutsch", "en": "English", "es": "Español", "fr": "Français",
    "it": "Italiano", "pl": "Polski", "pt": "Português", "zh": "中文",
    "ja": "日本語", "ru": "Русский", "nl": "Nederlands", "ko": "한국어",
}

# Manual entry points, in the order in which they are presented.
MANUAL_KINDS = [
    ("main/man-user-manual", "User manual",
     "Learn how to use GNU TeXmacs, from first steps to advanced editing."),
    ("main/man-manual", "Complete manual",
     "The user manual together with the developer documentation."),
    ("main/man-reference", "Reference guide",
     "The TeXmacs file format, environment variables and primitives."),
]

ABOUT_PAGE = ("about/about", "About TeXmacs",
              "Project philosophy, history, authors and how to contribute.")

MATH_MODES = ("mathjax", "images", "html", "mathml")

# The HTML exporter needs a few fixes that are also useful for other Scheme
# backends; if the data directory has not been regenerated after updating the
# sources we warn instead of silently producing broken pages.
REQUIRED_PROG_MARKERS = {
    "progs/convert/html/tmhtml.scm": "MathJax cannot render",
    "progs/doc/tmweb.scm": "tmweb-convert-file-list",
    "progs/init-texmacs.scm": "tmweb-convert-file-list",
}


# ---------------------------------------------------------------------------
# Small helpers
# ---------------------------------------------------------------------------

def say(msg: str = "") -> None:
    print(msg, flush=True)


def warn(msg: str) -> None:
    print("warning: " + msg, file=sys.stderr, flush=True)


def fail(msg: str) -> None:
    print("error: " + msg, file=sys.stderr, flush=True)
    raise SystemExit(1)


def html_escape(text: str) -> str:
    return html_module.escape(text, quote=True)


def scheme_string(text: str) -> str:
    return '"' + text.replace("\\", "\\\\").replace('"', '\\"') + '"'


def strip_title(text: str) -> str:
    text = re.sub(r"\s+", " ", text or "").strip()
    text = re.sub(r"\s*\(FSF GNU project\)\s*$", "", text)
    return text


def lang_of(path: Path) -> str:
    m = LANG_RE.match(path.name) or PAGE_RE.match(path.name)
    return m.group("lang") if m else "en"


def base_of(path: Path) -> str:
    m = LANG_RE.match(path.name) or PAGE_RE.match(path.name)
    return m.group("base") if m else path.stem


def sort_langs(langs) -> list[str]:
    index = {lang: i for i, lang in enumerate(LANG_ORDER)}
    return sorted(langs, key=lambda lang: (index.get(lang, len(index)), lang))


def lang_label(lang: str) -> str:
    return LANG_NAMES.get(lang, lang.upper())


# ---------------------------------------------------------------------------
# Locating TeXmacs and its data directory
# ---------------------------------------------------------------------------

def is_executable(path: Path) -> bool:
    return path.is_file() and os.access(path, os.X_OK)


def looks_like_share(path: Path) -> bool:
    return (path / "progs" / "init-texmacs.scm").is_file()


def build_dir_of(binary: Path, repo: Path) -> Path | None:
    build_root = (repo / "build").resolve()
    for parent in binary.resolve().parents:
        if parent.parent == build_root:
            return parent
    return None


def scheme_impl_of(binary: Path, repo: Path) -> str | None:
    build_dir = build_dir_of(binary, repo)
    if build_dir is None:
        return None
    cache = build_dir / "CMakeCache.txt"
    if not cache.is_file():
        return None
    try:
        for line in cache.read_text(encoding="utf-8", errors="replace").splitlines():
            if line.startswith("SCHEME_IMPL:STRING="):
                return line.split("=", 1)[1].strip()
    except OSError:
        pass
    return None


def candidate_binaries(repo: Path) -> list[Path]:
    seen: set[Path] = set()
    found: list[Path] = []
    for pattern in ("src/src/Objects/texmacs.bin",
                    "src/TeXmacs/bin/texmacs.bin",
                    "build/*/TeXmacs.app/Contents/MacOS/TeXmacs",
                    "build/*/texmacs.bin",
                    "build/*/TeXmacs",
                    "build/*/*/TeXmacs.app/Contents/MacOS/TeXmacs"):
        for path in repo.glob(pattern):
            resolved = path.resolve()
            if resolved not in seen and is_executable(path):
                seen.add(resolved)
                found.append(path)
    # Prefer builds made with the new Scheme backends, then most recent ones.
    rank = {"guile_cpp": 0, "kernel": 1}

    def score(path: Path):
        impl = scheme_impl_of(path, repo)
        return (rank.get(impl or "", 2), -path.stat().st_mtime)

    return sorted(found, key=score)


def find_texmacs(repo: Path, explicit: str | None) -> Path:
    if explicit:
        path = Path(explicit).expanduser()
        if not is_executable(path):
            fail(f"TeXmacs executable not found or not executable: {path}")
        return path.resolve()

    env = os.environ.get("TEXMACS_BIN")
    if env:
        path = Path(env).expanduser()
        if not is_executable(path):
            fail(f"TEXMACS_BIN is not executable: {path}")
        return path.resolve()

    for path in candidate_binaries(repo):
        return path.resolve()

    found = shutil.which("texmacs")
    if found:
        return Path(found).resolve()

    fail("no TeXmacs executable found; use --texmacs PATH or TEXMACS_BIN")


def find_share(repo: Path, texmacs: Path, explicit: str | None) -> Path:
    candidates: list[Path] = []
    if explicit:
        candidates.append(Path(explicit).expanduser())
    env = os.environ.get("TEXMACS_SHARE")
    if env:
        candidates.append(Path(env).expanduser())
    if texmacs.parent.name == "MacOS":            # macOS .app bundle
        candidates.append(texmacs.parent.parent / "Resources" / "share" / "TeXmacs")
    if texmacs.name == "texmacs.bin":             # autotools build in src/
        candidates.append(texmacs.parents[2] / "TeXmacs")
    # build/<config>/TeXmacs.app/Contents/MacOS/texmacs -> build/<config>/TeXmacs
    if build_dir_of(texmacs, repo) is not None:
        candidates.append(build_dir_of(texmacs, repo) / "TeXmacs")
    for parent in list(texmacs.parents)[:6]:
        candidates.append(parent / "TeXmacs")
        candidates.append(parent / "share" / "TeXmacs")
    candidates.extend(sorted((repo / "build").glob("*/TeXmacs"), reverse=True))

    for cand in candidates:
        if looks_like_share(cand):
            return cand.resolve()

    fail("could not locate the TeXmacs data directory; use --share PATH")


def check_binary(texmacs: Path, share: Path, home: Path) -> None:
    env = dict(os.environ)
    env["TEXMACS_PATH"] = str(share)
    env["TEXMACS_HOME_PATH"] = str(home)
    try:
        res = subprocess.run([str(texmacs), "--version"], env=env,
                             stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                             timeout=120)
    except subprocess.TimeoutExpired:
        fail(f"'{texmacs} --version' timed out")
    if res.returncode != 0:
        fail("'{0} --version' failed:\n{1}".format(
            texmacs, res.stdout.decode("utf-8", "replace")))


def check_scheme_sources(share: Path) -> None:
    missing = [rel for rel, marker in REQUIRED_PROG_MARKERS.items()
               if not (share / rel).is_file()
               or marker not in (share / rel).read_text(encoding="utf-8",
                                                         errors="replace")]
    if missing:
        warn("the TeXmacs data directory does not contain the latest Scheme "
             "sources (" + ", ".join(missing) + ").\n"
             "         Rebuild/reinstall the TeXmacs tree first, e.g.\n"
             "           cmake --build build/guile-cpp --target deploy_texmacs_to_build\n"
             "         Otherwise formulas embedded as pictures and batch "
             "conversion may fail.")


# ---------------------------------------------------------------------------
# Preferences
# ---------------------------------------------------------------------------

def preference_values(mode: str) -> dict[str, str]:
    prefs = {
        # Batch conversion must not try to use the on-screen PDF renderer:
        # embedded snippets are rasterized through Ghostscript/ImageMagick
        # instead.  This also avoids a crash for formulas that embed pictures.
        "native pdf": "off",
        "texmacs->html:css": "on",
        "texmacs->html:images": "on",
        "texmacs->html:mathjax": "off",
        "texmacs->html:mathml": "off",
    }
    if mode == "mathjax":
        prefs["texmacs->html:mathjax"] = "on"
    elif mode == "mathml":
        prefs["texmacs->html:mathml"] = "on"
    elif mode == "html":
        prefs["texmacs->html:images"] = "off"
    return prefs


def write_preferences(home: Path, prefs: dict[str, str]) -> None:
    system = home / "system"
    system.mkdir(parents=True, exist_ok=True)
    lines = ['("%s" "%s")' % (key, value) for key, value in sorted(prefs.items())]
    (system / "preferences.scm").write_text("\n".join(lines) + "\n",
                                            encoding="utf-8")


def make_worker_home(template: Path, worker: int, base: Path) -> Path:
    """Each worker gets its own TeXmacs home.

    TeXmacs wipes `system/cache` and `settings.scm` whenever it finds an
    existing `system/boot_lock`; sharing one home between several concurrent
    `texmacs -C` processes is therefore not safe.
    """
    home = base / f"home-{worker}"
    if home.exists():
        shutil.rmtree(home)
    shutil.copytree(template, home, symlinks=True)
    # A stale lock would make the next start throw away the font and style
    # caches we just copied.
    lock = home / "system" / "boot_lock"
    if lock.exists():
        lock.unlink()
    return home


# ---------------------------------------------------------------------------
# Source staging
# ---------------------------------------------------------------------------

def parse_langs(value: str) -> set[str] | None:
    if not value or value == "all":
        return None
    langs = {p.strip() for p in value.split(",") if p.strip()}
    bad = [p for p in langs if not re.fullmatch(r"[a-z]{2}", p)]
    if bad:
        fail("invalid language code(s): " + ", ".join(bad))
    return langs


def stage_sources(src: Path, staged: Path, langs: set[str] | None) -> tuple[int, int]:
    """Copy the documentation tree to `staged`, optionally filtering languages.

    Returns (number of .tm files, number of other files).
    """
    if staged.exists():
        shutil.rmtree(staged)
    tm_count = other_count = 0
    for path in sorted(src.rglob("*")):
        if not path.is_file():
            continue
        rel = path.relative_to(src)
        if path.suffix == ".tm":
            if langs is not None:
                m = LANG_RE.match(path.name)
                lang = m.group("lang") if m else "en"
                if lang not in langs:
                    continue
            tm_count += 1
        else:
            other_count += 1
        dest = staged / rel
        dest.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(path, dest)
    return tm_count, other_count


def output_name(src_file: Path, staged: Path, suffix: str) -> Path:
    return Path(str(src_file.relative_to(staged))[:-3] + suffix)


# ---------------------------------------------------------------------------
# Conversion
# ---------------------------------------------------------------------------

class Converter:
    """Run TeXmacs in batches and collect conversion failures."""

    def __init__(self, texmacs: Path, share: Path, doc_path: Path,
                 home_template: Path, work: Path, out: Path, jobs: int,
                 chunk: int, timeout: int, prefs: dict[str, str]):
        self.texmacs = texmacs
        self.share = share
        self.doc_path = doc_path
        self.home_template = home_template
        self.work = work
        self.out = out
        self.jobs = max(1, jobs)
        self.chunk = max(1, chunk)
        self.timeout = timeout
        self.prefs = prefs
        self.worker_homes: list[Path] = []
        self.scratch_root = work / "scratch"
        self.log_root = work / "logs"

    # -- environment -------------------------------------------------------

    def env_for(self, home: Path) -> dict[str, str]:
        env = dict(os.environ)
        env["TEXMACS_PATH"] = str(self.share)
        env["TEXMACS_HOME_PATH"] = str(home)
        env["TEXMACS_DOC_PATH"] = str(self.doc_path)
        env.setdefault("LC_ALL", "en_US.UTF-8")
        return env

    def new_scratch(self) -> Path:
        # Temporary `.eps`/`.pdf` snippets are written relative to the cwd.
        self.scratch_root.mkdir(parents=True, exist_ok=True)
        return Path(tempfile.mkdtemp(prefix="tmweb-", dir=str(self.scratch_root)))

    # -- single file -------------------------------------------------------

    def run_one(self, src_file: Path, out_file: Path,
                home: Path) -> tuple[bool, str]:
        out_file.parent.mkdir(parents=True, exist_ok=True)
        scratch = self.new_scratch()
        cmd = [str(self.texmacs), "-H", "-s",
               "-C", str(src_file), str(out_file), "-q"]
        try:
            res = subprocess.run(cmd, cwd=str(scratch), env=self.env_for(home),
                                 stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                 timeout=self.timeout, start_new_session=True)
            ok = res.returncode == 0 and out_file.is_file()
            return ok, res.stdout.decode("utf-8", "replace")
        except subprocess.TimeoutExpired as exc:
            out = exc.stdout.decode("utf-8", "replace") if exc.stdout else ""
            return False, out + f"\n[timeout after {self.timeout}s]"
        except OSError as exc:
            return False, str(exc)
        finally:
            shutil.rmtree(scratch, ignore_errors=True)

    # -- batches -----------------------------------------------------------

    def batch_expression(self, pairs: list[tuple[Path, Path]]) -> str:
        sets = " ".join(f'(set-preference "{key}" "{value}")'
                        for key, value in sorted(self.prefs.items()))
        items = " ".join("(cons {0} {1})".format(scheme_string(str(src)),
                                                 scheme_string(str(dst)))
                         for src, dst in pairs)
        return f"(begin {sets} (tmweb-convert-file-list (list {items})))"

    def run_batch(self, pairs: list[tuple[Path, Path]],
                  home: Path) -> tuple[bool, str]:
        for _src, dst in pairs:
            dst.parent.mkdir(parents=True, exist_ok=True)
        scratch = self.new_scratch()
        expr = self.batch_expression(pairs)
        cmd = [str(self.texmacs), "-H", "-s", "-x", expr, "-q"]
        try:
            res = subprocess.run(cmd, cwd=str(scratch), env=self.env_for(home),
                                 stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                                 timeout=self.timeout, start_new_session=True)
            ok = res.returncode == 0
            return ok, res.stdout.decode("utf-8", "replace")
        except subprocess.TimeoutExpired as exc:
            out = exc.stdout.decode("utf-8", "replace") if exc.stdout else ""
            return False, out + f"\n[timeout after {self.timeout}s]"
        except OSError as exc:
            return False, str(exc)
        finally:
            shutil.rmtree(scratch, ignore_errors=True)

    # -- preparation -------------------------------------------------------

    def prepare(self) -> None:
        """Warm up the TeXmacs home, then give every worker a private copy.

        The first conversion populates the style and font caches; doing it on
        the template home means the workers do not each have to rebuild them.
        """
        first = next(iter(sorted(self.doc_path.rglob("*.tm"))), None)
        if first is None:
            fail(f"no .tm files found below {self.doc_path}")
        out_file = self.out / output_name(first, self.doc_path, ".html")
        ok, log = self.run_one(first, out_file, self.home_template)
        if not ok:
            warn("warm-up conversion failed; continuing anyway\n" + log[-3000:])
        self.worker_homes = [make_worker_home(self.home_template, i, self.work)
                             for i in range(self.jobs)]

    # -- main loop ---------------------------------------------------------

    def convert_all(self, files: list[Path], suffix: str) -> list[tuple[Path, Path]]:
        """Convert all files that are not in place yet.

        Returns the list of (source, destination) pairs still missing.
        """
        todo: list[tuple[Path, Path]] = []
        for path in files:
            dest = self.out / output_name(path, self.doc_path, suffix)
            if not dest.exists():
                todo.append((path, dest))

        if not todo:
            return []

        chunks = [todo[i:i + self.chunk] for i in range(0, len(todo), self.chunk)]
        say(f"Converting {len(todo)} file(s) in {len(chunks)} batch(es) "
            f"with {self.jobs} worker(s) ...")
        self.log_root.mkdir(parents=True, exist_ok=True)
        started = time.time()
        missing: list[tuple[Path, Path]] = []
        done = 0
        progress_lock = threading.Lock()

        # Every worker owns its private TeXmacs home, so a worker must run its
        # batches sequentially; TeXmacs wipes its caches when it sees a second
        # process using the same home.
        per_worker: list[list[tuple[int, list[tuple[Path, Path]]]]] = [
            [] for _ in range(self.jobs)]
        for index, chunk in enumerate(chunks):
            per_worker[index % self.jobs].append((index, chunk))

        def worker_loop(worker: int):
            nonlocal done
            for index, chunk in per_worker[worker]:
                ok, log = self.run_batch(chunk, self.worker_homes[worker])
                (self.log_root / f"batch-{index:04d}.log").write_text(
                    log, encoding="utf-8", errors="replace")
                chunk_missing = [(src, dst) for src, dst in chunk
                                 if not dst.exists()]
                with progress_lock:
                    missing.extend(chunk_missing)
                    done += len(chunk)
                    say(f"  [{done}/{len(todo)}] batch {index + 1}/{len(chunks)}: "
                        f"{len(chunk) - len(chunk_missing)} converted, "
                        f"{len(chunk_missing)} pending")

        with ThreadPoolExecutor(max_workers=self.jobs) as pool:
            futures = [pool.submit(worker_loop, worker)
                       for worker in range(self.jobs)]
            for future in futures:
                future.result()

        say(f"Batch phase finished in {time.time() - started:.1f}s; "
            f"{len(missing)} file(s) need a retry")
        return missing

    def retry_missing(self, missing: list[tuple[Path, Path]]) -> dict[Path, str]:
        failures: dict[Path, str] = {}
        if not missing:
            return failures
        say(f"Retrying {len(missing)} file(s) one by one ...")
        for index, (src_file, dest) in enumerate(missing, 1):
            ok, log = self.run_one(src_file, dest, self.worker_homes[0])
            if not ok or not dest.is_file():
                failures[src_file] = log
                say(f"  [{index}/{len(missing)}] FAILED "
                    f"{src_file.relative_to(self.doc_path)}")
            else:
                say(f"  [{index}/{len(missing)}] ok "
                    f"{src_file.relative_to(self.doc_path)}")
        return failures


# ---------------------------------------------------------------------------
# Post-processing
# ---------------------------------------------------------------------------

NAV_BEGIN = "<!-- tmweb-nav -->"
NAV_RE = re.compile(re.escape(NAV_BEGIN) + r"\s*<div class=\"tmweb-nav\">.*?</div>\s*",
                    re.DOTALL)


def nav_bar(rel: str, current_lang: str, langs: list[str],
            masters: dict[str, dict[str, str]]) -> str:
    parts = [NAV_BEGIN,
             '<div class="tmweb-nav">',
             f'<a class="tmweb-brand" href="{rel}index.html">GNU TeXmacs</a>']
    for key, label in (("main/man-user-manual", "User manual"),
                       ("main/man-reference", "Reference"),
                       ("about/about", "About")):
        target = masters.get(key, {}).get(current_lang)
        if target:
            parts.append(f'<a href="{rel}{target}">{label}</a>')
    parts.append('<span class="tmweb-grow"></span>')
    if len(langs) > 1:
        parts.append('<span class="tmweb-lang">')
        links = []
        for lang in langs:
            if lang == current_lang:
                links.append(f'<a class="current" href="#">{lang_label(lang)}</a>')
            else:
                target = masters.get("__page__", {}).get(lang)
                if target:
                    links.append(f'<a href="{rel}{target}">{lang_label(lang)}</a>')
        parts.append('<span class="dot">·</span>'.join(links))
        parts.append('</span>')
    parts.append('</div>')
    return "".join(parts)


def replace_asset_urls(text: str, rel: str) -> str:
    # texmacs.org style sheet -> local copies
    text = re.sub(
        r'<link[^>]*href="https?://(?:www\.)?texmacs\.org/css/tmdoc\.css"[^>]*>\s*(?:</link>)?',
        (f'<link rel="stylesheet" type="text/css" href="{rel}assets/tmdoc.css"></link>'
         f'<link rel="stylesheet" type="text/css" href="{rel}assets/manual-web.css"></link>'),
        text)
    # website javascript
    text = re.sub(
        r'(<script[^>]*src=")https?://(?:www\.)?texmacs\.org/javascript/'
        r'texmacs_functions\.js("[^>]*>)',
        rf'\1{rel}assets/texmacs_functions.js\2', text)
    # logos in the title bar
    for name in ("tm_gnu1b", "tm_gnu2b"):
        text = re.sub(
            r'https?://(?:www\.)?texmacs\.org/Images/' + name + r'\.png',
            f'{rel}assets/{name}.png', text)
    return text


def fix_tags(text: str) -> str:
    # The HTML exporter emits <class style="..."> for sans-serif text; that is
    # not a valid HTML element, use <span> instead (same rendering).
    return re.sub(r"<(/?)(class)(?=[\s>/])", r"<\1span", text)


def inject_head_and_nav(text: str, nav: str) -> str:
    text = NAV_RE.sub("", text)
    if "viewport" not in text:
        text = HEAD_END_RE.sub(
            '<meta name="viewport" content="width=device-width, initial-scale=1"></meta>\n</head>',
            text, count=1)
    match = BODY_RE.search(text)
    if match:
        text = text[:match.end()] + "\n" + nav + text[match.end():]
    return text


def site_target_for(url_path: Path, out_root: Path) -> Path | None:
    """Map an absolute source path to the corresponding output file.

    Absolute URLs produced by the exporter point into the staged source tree
    (or into an older checkout).  The generated site mirrors that tree, so the
    longest suffix that exists below `out_root` is the right target.
    """
    parts = url_path.parts
    if url_path.is_absolute():
        parts = parts[1:]          # drop the leading "/"
    for index in range(len(parts)):
        candidate = out_root.joinpath(*parts[index:])
        if candidate.is_file():
            return candidate
    return None


def rewrite_local_urls(text: str, page: Path, out_root: Path,
                       media_cache: dict[str, str]) -> str:
    """Turn `file://...` links and images into relative URLs.

    Links to documentation pages are mapped to the corresponding exported
    page; other local files (icons below $TEXMACS_PATH, ...) are copied into
    `assets/media/` so that the site stays self-contained.
    """
    def replace(match: re.Match) -> str:
        attr = match.group("attr")
        parsed = urlparse(match.group("url"))
        url_path = Path(unquote(parsed.path))
        fragment = ("#" + parsed.fragment) if parsed.fragment else ""

        target = site_target_for(url_path, out_root)
        if target is not None:
            relative = os.path.relpath(str(target), str(page.parent))
            return '%s="%s%s"' % (attr, relative.replace(os.sep, "/"), fragment)

        if url_path.is_file():
            key = str(url_path)
            if key not in media_cache:
                digest = hashlib.sha1(url_path.read_bytes()).hexdigest()[:12]
                dest = out_root / "assets" / "media" / f"{digest}-{url_path.name}"
                dest.parent.mkdir(parents=True, exist_ok=True)
                if not dest.exists():
                    shutil.copy2(url_path, dest)
                media_cache[key] = str(dest)
            relative = os.path.relpath(media_cache[key], str(page.parent))
            return '%s="%s%s"' % (attr, relative.replace(os.sep, "/"), fragment)

        return match.group(0)

    return FILE_URL_ATTR_RE.sub(replace, text)


def postprocess_page(path: Path, out_root: Path, langs: list[str],
                     masters: dict[str, dict[str, str]], suffix: str,
                     media_cache: dict[str, str]) -> None:
    text = path.read_text(encoding="utf-8", errors="replace")
    lang = lang_of(path)
    rel = "../" * (len(path.relative_to(out_root).parts) - 1)

    # Language switcher: link to the translation of this very page when it
    # exists, otherwise to the manuals of that language.
    page_masters = dict(masters)
    translations: dict[str, str] = {}
    if PAGE_RE.match(path.name):
        for other in sorted(path.parent.glob(base_of(path) + ".*" + suffix)):
            if other == path:
                continue
            m = PAGE_RE.match(other.name)
            if m:
                translations[m.group("lang")] = other.relative_to(out_root).as_posix()
        page_masters["__page__"] = translations

    text = replace_asset_urls(text, rel)
    text = rewrite_local_urls(text, path, out_root, media_cache)
    text = fix_tags(text)
    text = inject_head_and_nav(text, nav_bar(rel, lang, langs, page_masters))
    path.write_text(text, encoding="utf-8")


def write_assets(out: Path, source: Path) -> None:
    target = out / "assets"
    target.mkdir(parents=True, exist_ok=True)
    # `assets/media` is filled while post-processing pages; keep it when the
    # script is re-run with --postprocess-only.
    for item in target.iterdir():
        if item.name == "media":
            continue
        shutil.rmtree(item) if item.is_dir() else item.unlink()
    for item in source.iterdir():
        dest = target / item.name
        shutil.copytree(item, dest) if item.is_dir() else shutil.copy2(item, dest)


def read_titles(out_root: Path, suffix: str) -> dict[Path, str]:
    titles: dict[Path, str] = {}
    for path in sorted(out_root.rglob("*" + suffix)):
        if path.name == "index.html":
            continue
        try:
            text = path.read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue
        match = TITLE_RE.search(text)
        title = strip_title(html_module.unescape(match.group(1))) if match else ""
        titles[path] = title or path.stem
    return titles


def find_masters(out: Path, langs: list[str], suffix: str) -> dict[str, dict[str, str]]:
    masters: dict[str, dict[str, str]] = {}
    keys = [(key, "", "") for key, _label, _desc in MANUAL_KINDS]
    keys.append((ABOUT_PAGE[0], "", ""))
    for key, _label, _desc in keys:
        entries: dict[str, str] = {}
        for lang in langs:
            candidate = out / f"{key}.{lang}{suffix}"
            if candidate.is_file():
                entries[lang] = f"{key}.{lang}{suffix}"
        if entries:
            masters[key] = entries
    return masters


def build_index(out: Path, langs: list[str], suffix: str,
                titles: dict[Path, str], generated_at: str) -> None:
    css = ('<link rel="stylesheet" type="text/css" href="assets/tmdoc.css"></link>'
           '<link rel="stylesheet" type="text/css" href="assets/manual-web.css"></link>')
    body = ["<!DOCTYPE html>",
            '<html lang="en">',
            "<head>",
            '<meta charset="utf-8">',
            '<meta name="viewport" content="width=device-width, initial-scale=1">',
            "<title>GNU TeXmacs documentation</title>",
            css,
            "</head>",
            '<body class="tmweb-index-page">',
            '<div class="tmweb-nav">'
            '<a class="tmweb-brand" href="index.html">GNU TeXmacs</a>'
            '<span class="tmweb-grow"></span>'
            '<span class="tmweb-lang"><a class="current" href="index.html">'
            "Documentation</a></span>"
            "</div>",
            '<div class="tmweb-index">',
            "<h1>GNU TeXmacs documentation</h1>",
            '<p class="lead">The TeXmacs manuals as a static web site, generated '
            "from the <code>TeXmacs/doc</code> sources with "
            f"<code>misc/scripts/build-manual-web.py</code> on {generated_at}.</p>"]

    if len(langs) > 1:
        body.append('<div class="lang-list">')
        for lang in langs:
            body.append(f'<a href="#lang-{lang}">{html_escape(lang_label(lang))}</a>')
        body.append("</div>")

    for lang in langs:
        name = lang_label(lang)
        body.append(f'<h2 id="lang-{lang}">{html_escape(name)}</h2>')
        cards = []
        for key, label, desc in MANUAL_KINDS:
            rel = f"{key}.{lang}{suffix}"
            if (out / rel).is_file():
                cards.append((rel, label, desc))
        about_rel = f"about/about.{lang}{suffix}"
        if (out / about_rel).is_file():
            cards.append((about_rel, ABOUT_PAGE[1], ABOUT_PAGE[2]))
        if not cards:
            body.append('<p class="lead">No documents available in this language.</p>')
        else:
            body.append('<ul class="manuals">')
            for rel, label, desc in cards:
                body.append(
                    f'<li><a href="{rel}">{html_escape(label)}</a>'
                    f"<span>{html_escape(desc)}</span></li>")
            body.append("</ul>")

        pages = [p for p in titles
                 if PAGE_RE.match(p.name) and lang_of(p) == lang]
        if pages:
            body.append(f'<details><summary>All {len(pages)} pages in '
                        f'{html_escape(name)}</summary>')
            groups: dict[str, list[Path]] = {}
            for page in pages:
                rel = page.relative_to(out)
                group = str(rel.parent) if str(rel.parent) != "." else "top level"
                groups.setdefault(group, []).append(page)
            for group in sorted(groups):
                body.append(f"<p><strong>{html_escape(group)}</strong></p>")
                body.append('<ul class="pages">')
                for page in groups[group]:
                    rel = page.relative_to(out).as_posix()
                    body.append(
                        f'<li><a href="{rel}">{html_escape(titles[page])}</a></li>')
                body.append("</ul>")
            body.append("</details>")

    body += ["</div>",
             '<div class="tmweb-footer">Generated from the TeXmacs sources — the '
             "same content is available inside GNU TeXmacs through the Help "
             "menu.</div>",
             "</body>",
             "</html>", ""]
    (out / "index.html").write_text("\n".join(body), encoding="utf-8")


# ---------------------------------------------------------------------------
# Verification
# ---------------------------------------------------------------------------

def verify_site(out: Path, suffix: str) -> tuple[int, list[str]]:
    missing: list[str] = []
    total = 0
    for page in out.rglob("*" + suffix):
        text = page.read_text(encoding="utf-8", errors="replace")
        for target in HREF_RE.findall(text):
            if target.lower().startswith("file:"):
                total += 1
                missing.append(f"{page.relative_to(out)} -> {target}")
                continue
            if re.match(r"^(?:[a-z]+:|#|//)", target, re.IGNORECASE):
                continue
            clean = target.split("#", 1)[0]
            if not clean:
                continue
            total += 1
            if not (page.parent / clean).resolve().exists():
                missing.append(f"{page.relative_to(out)} -> {target}")
    return total, missing


def postprocess_site(out: Path, suffix: str):
    """Regenerate assets, navigation and index for an existing output tree."""
    write_assets(out, DEFAULT_ASSETS)
    pages = sorted(out.rglob("*" + suffix))
    langs_found = sort_langs({lang_of(p) for p in pages}) or ["en"]
    masters = find_masters(out, langs_found, suffix)
    media_cache: dict[str, str] = {}
    for page in pages:
        postprocess_page(page, out, langs_found, masters, suffix, media_cache)
    titles = read_titles(out, suffix)
    build_index(out, langs_found, suffix, titles, time.strftime("%Y-%m-%d %H:%M"))
    total_links, broken = verify_site(out, suffix)
    return titles, langs_found, total_links, broken


# ---------------------------------------------------------------------------
# Main
# ---------------------------------------------------------------------------

def main(argv: list[str]) -> int:
    repo = SCRIPT_DIR.parents[1]
    parser = argparse.ArgumentParser(
        description="Convert the TeXmacs manuals into a static web site.",
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog=__doc__)
    parser.add_argument("--src", default=str(repo / "src" / "TeXmacs" / "doc"),
                        help="documentation source directory (default: src/TeXmacs/doc)")
    parser.add_argument("--out", default=str(repo / "build" / "manual-web"),
                        help="output directory (default: build/manual-web)")
    parser.add_argument("--work", default=None,
                        help="scratch directory (default: <out>-work)")
    parser.add_argument("--texmacs", default=None,
                        help="TeXmacs executable to use")
    parser.add_argument("--share", default=None,
                        help="TeXmacs data directory (contains progs/, styles/, ...)")
    parser.add_argument("--home", default=None,
                        help="TeXmacs home directory used as a template "
                             "(default: build/tm-home)")
    parser.add_argument("--langs", default="all",
                        help="comma separated language codes, or 'all' (default)")
    parser.add_argument("--math", default="mathjax", choices=MATH_MODES,
                        help="how to render formulas (default: mathjax)")
    parser.add_argument("--jobs", type=int, default=4,
                        help="number of concurrent TeXmacs processes (default: 4)")
    parser.add_argument("--chunk", type=int, default=50,
                        help="files converted per worker process (default: 50)")
    parser.add_argument("--timeout", type=int, default=900,
                        help="timeout per batch/document in seconds (default: 900)")
    parser.add_argument("--no-clean", action="store_true",
                        help="keep the previous output directory")
    parser.add_argument("--postprocess-only", action="store_true",
                        help="only regenerate assets, navigation and index.html "
                             "in an existing --out directory")
    parser.add_argument("--keep-work", action="store_true",
                        help="keep scratch files (staged sources, worker homes)")
    args = parser.parse_args(argv)

    src = Path(args.src).expanduser().resolve()
    out = Path(args.out).expanduser().resolve()
    work = (Path(args.work).expanduser().resolve() if args.work
            else out.parent / (out.name + "-work"))
    home = (Path(args.home).expanduser().resolve() if args.home
            else repo / "build" / "tm-home")

    if not src.is_dir():
        fail(f"source directory not found: {src}")

    langs = parse_langs(args.langs)
    suffix = ".xhtml" if args.math == "mathml" else ".html"

    texmacs = find_texmacs(repo, args.texmacs)
    share = find_share(repo, texmacs, args.share)
    home.mkdir(parents=True, exist_ok=True)
    prefs = preference_values(args.math)

    say(f"repository : {repo}")
    say(f"texmacs    : {texmacs}")
    say(f"data dir   : {share}")
    say(f"source     : {src}")
    say(f"output     : {out}")
    say(f"formulas   : {args.math}")

    check_binary(texmacs, share, home)
    check_scheme_sources(share)
    write_preferences(home, prefs)

    if args.postprocess_only:
        if not out.is_dir():
            fail(f"--postprocess-only requires an existing output directory: {out}")
        titles, langs_found, total_links, broken = postprocess_site(out, suffix)
        say("")
        say("Summary (post-processing only)")
        say(f"  pages         : {len(titles)}")
        say(f"  languages     : {', '.join(langs_found)}")
        say(f"  internal refs : {total_links - len(broken)} ok, {len(broken)} missing")
        say(f"  output        : {out}")
        if broken:
            say("  first missing references:")
            for line in broken[:10]:
                say("    " + line)
        return 0

    if out.exists() and not args.no_clean:
        shutil.rmtree(out)
    out.mkdir(parents=True, exist_ok=True)
    work.mkdir(parents=True, exist_ok=True)

    say("Staging documentation sources ...")
    staged = work / "src"
    tm_count, other_count = stage_sources(src, staged, langs)
    if tm_count == 0:
        fail("no matching .tm files were staged; check --langs")
    say(f"  {tm_count} source file(s), {other_count} auxiliary file(s)")

    # Copy auxiliary files (images, data files, ...) to the output first, so
    # that the exporter keeps the original relative image references.
    for path in staged.rglob("*"):
        if path.is_file() and path.suffix != ".tm":
            dest = out / path.relative_to(staged)
            dest.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(path, dest)

    converter = Converter(texmacs, share, staged, home, work, out,
                          args.jobs, args.chunk, args.timeout, prefs)
    say("Preparing TeXmacs caches ...")
    converter.prepare()

    tm_files = sorted(staged.rglob("*.tm"))
    missing = converter.convert_all(tm_files, suffix)
    failures = converter.retry_missing(missing)

    # Post-processing -------------------------------------------------------
    say("Post-processing ...")
    titles, langs_found, total_links, broken = postprocess_site(out, suffix)
    page_count = len(titles)

    # Report ----------------------------------------------------------------
    say("")
    say("Summary")
    say(f"  pages         : {page_count}")
    say(f"  languages     : {', '.join(langs_found)}")
    say(f"  internal refs : {total_links - len(broken)} ok, {len(broken)} missing")
    say(f"  output        : {out}")
    say(f"  start page    : {out / 'index.html'}")
    if failures:
        say(f"  failed files  : {len(failures)}")
        log_path = out.parent / (out.name + "-failures.log")
        with log_path.open("w", encoding="utf-8") as handle:
            for src_file, log in sorted(failures.items()):
                handle.write(f"=== {src_file.relative_to(staged)}\n{log}\n\n")
        say(f"  failure log   : {log_path}")
    if broken:
        say("  first missing references:")
        for line in broken[:10]:
            say("    " + line)

    if not args.keep_work:
        shutil.rmtree(work, ignore_errors=True)
    return 0 if not failures else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
