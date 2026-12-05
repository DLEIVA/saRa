"""Isolated Flatpak session and DOM interaction."""

from contextlib import contextmanager
import errno
import json
import os
from pathlib import Path
import shutil
import signal
import subprocess
import tempfile
import time

from cdp import CDP

HERE = Path(__file__).parent


def until(probe, description, timeout=30):
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        result = probe()
        if result is not None and result is not False:
            return result
        time.sleep(.15)
    raise TimeoutError(description)


@contextmanager
def temporary_profile(parent=None):
    root = Path(tempfile.mkdtemp(prefix="sara-gui-", dir=parent))
    try:
        yield root
    finally:
        deadline = time.monotonic() + 5
        while True:
            try:
                shutil.rmtree(root)
                break
            except FileNotFoundError:
                if not root.exists():
                    break
            except OSError as error:
                if error.errno != errno.ENOTEMPTY or time.monotonic() >= deadline:
                    raise
            if time.monotonic() >= deadline:
                raise RuntimeError("Temporary profile could not be removed")
            # A Flatpak child may finish writing preferences just after the launcher exits.
            time.sleep(.1)


@contextmanager
def desktop(module, locale, write_fixture, filename="synthetic.csv", *,
            profile_parent=None, logs=None):
    with temporary_profile(profile_parent) as root:
        modules = root / "home/.jamovi/modules"
        modules.mkdir(parents=True)
        shutil.copytree(module, modules / "saRa")
        (modules.parent / "settings.json").write_text(json.dumps({
            "main": {"selectedLanguage": locale}
        }), encoding="utf-8")
        for name in ("config", "cache", "data", "chromium"):
            (root / name).mkdir()
        write_fixture(root / filename)
        launch = subprocess.Popen(
            ["bash", str(HERE / "launch.sh"), str(root), filename], start_new_session=True)
        client = None
        try:
            def port():
                if launch.poll() is not None:
                    # Report only the stage. Logs may contain secrets.
                    raise RuntimeError(f"Isolated desktop exited ({launch.returncode})")
                active = root / "chromium/DevToolsActivePort"
                if active.exists():
                    lines = active.read_text().splitlines()
                    if lines:
                        return int(lines[0])
                return None

            client = CDP(until(port, "CDP endpoint did not become ready"))
            gui = Jamovi(client)
            gui.fixture_path = root / filename
            yield gui
        finally:
            if client:
                client.socket.close()
            try:
                os.killpg(launch.pid, signal.SIGINT)
            except ProcessLookupError:
                pass
            try:
                launch.wait(timeout=10)
            except subprocess.TimeoutExpired:
                os.killpg(launch.pid, signal.SIGKILL)
                launch.wait()
            if logs is not None:
                for name in ("xephyr.log", "jamovi.log"):
                    source = root / name
                    if source.is_file():
                        destination = logs.with_name(f"{logs.name}-{name}")
                        # Keep diagnostics without recording URLs or session credentials.
                        lines = source.read_text(errors="replace").splitlines()
                        destination.write_text("\n".join(
                            line for line in lines if not any(token in line.lower() for token in
                            ("http", "ws:", "wss:", "token", "password", "secret", "auth",
                             "access_key"))
                        ) + "\n")


def element(selector):
    return f"document.querySelector({json.dumps(selector)})"


TABLES = """[...document.querySelectorAll('jmv-results-table')]
    .filter(node => node.querySelector('table')?.getClientRects().length)
    .map(node => {
        const table = node.querySelector('table');
        const read = section => [...table.querySelectorAll(section + ' tr')]
            .map(row => [...row.cells].map(cell => cell.innerText.trim()));
        return {id: node.dataset.name, caption: table.caption?.innerText.trim(),
            header: read('thead'), rows: read('tbody'), footer: read('tfoot')};
    })"""

CONTROL_STATE = """[...document.querySelectorAll('input, button, select, [role=option]')]
    .filter(node => node.checkVisibility({checkOpacity: true, checkVisibilityCSS: true}))
    .map(node => ({
        id: node.dataset.name ?? node.getAttribute('name'),
        role: node.getAttribute('role') ?? node.tagName.toLowerCase(),
        label: node.getAttribute('aria-label') ??
            ([...((node.labels) ?? [])].map(x => x.innerText.trim()).join(' ') ||
            node.innerText.trim() || null),
        text: node.innerText?.trim() || null,
        checked: node.matches('[type=checkbox],[type=radio]') ? node.checked : null,
        enabled: !node.matches(':disabled,[aria-disabled=true]'),
        expanded: node.getAttribute('aria-expanded'),
        selected: node.getAttribute('aria-selected'),
        value: node.matches('select,input[type=number]') ? node.value : null
    }))"""

PAINT = """(() => {
    const visible = node => !!node.getClientRects().length;
    const elements = [...document.querySelectorAll('jmv-results-table table')].filter(visible);
    const fading = elements.some(table => {
        for (let node = table; node; node = node.parentElement) {
            const style = getComputedStyle(node);
            if (Number(style.opacity) < .99 || style.visibility !== 'visible') return true;
        }
        return false;
    });
    const animating = document.getAnimations().some(animation =>
        animation.playState === 'running' &&
        animation.effect?.getTiming().iterations !== Infinity &&
        animation.effect?.target?.getClientRects().length);
    return !fading && !animating && document.fonts.status === 'loaded' &&
        !document.querySelector('[aria-busy=true]');
})()"""


class Jamovi:
    def __init__(self, client):
        self.cdp = client
        target = until(lambda: next((target for target in client.targets()
            if target["type"] == "page" and
            target["url"].startswith("http://127.0.0.1:")), None), "jamovi page")
        self.page = client.attach(target)
        self.worlds = {}

    def js(self, expression, context=None):
        return self.cdp.js(self.page, expression, context)

    def locale(self):
        return self.js("""[...document.querySelectorAll('select')].find(select =>
            ['en','es','ca'].every(lang =>
                [...select.options].some(option => option.value === lang)))?.value""")

    def open(self, identifier):
        module = element("jmv-ribbon-modulemenu[data-name=sara]")
        until(lambda: self.js(f"!!({module})?.getClientRects().length"), "saRa menu")
        self.cdp.click(self.page, module)
        analysis = (f"document.getElementById(({module}).getAttribute('aria-controls'))"
                    f"?.querySelector('[data-name={identifier}][data-ns=saRa]')")
        until(lambda: self.js(f"!!({analysis})?.getClientRects().length"), "analysis menu")
        self.cdp.click(self.page, analysis)

    def world(self, frame):
        key = frame["id"], frame.get("loaderId")
        if key not in self.worlds:
            self.worlds[key] = self.cdp.world(self.page, frame)
        return self.worlds[key]

    def options_frame(self):
        data = self.js("""(() => {
            const frame = document.querySelector('iframe.silky-options-control');
            if (!frame) return null;
            const rect = frame.getBoundingClientRect();
            return [frame.src, rect.x + frame.clientLeft, rect.y + frame.clientTop];
        })()""")
        if data:
            for frame in self.cdp.frames(self.page):
                if frame["url"] == data[0]:
                    return self.world(frame), data[1:]
        return None

    def options(self):
        return until(self.options_frame, "options frame")

    def click_option(self, expression):
        context, offset = self.options()
        until(lambda: self.js(f"!!({expression})?.getClientRects().length", context),
              "visible option")
        self.cdp.click(self.page, expression, offset, context=context)

    def option_text(self, selector, name):
        self.click_option(f"[...document.querySelectorAll({json.dumps(selector)})]"
                          f".find(node => node.innerText.trim() === {json.dumps(name)})")

    def variable(self, name, remove=False):
        side = "target" if remove else "supplier"
        self.option_text(f".silky-variable-{side} [role=option]", name)
        self.click_option(element("button.jmv-variable-transfer[data-name=normal]"))

    def results_context(self):
        fallback = None
        for frame in self.cdp.frames(self.page)[1:]:
            if frame["url"].startswith("http://127.0.0.1:"):
                context = self.world(frame)
                if self.js("!!document.querySelector('jmv-results-group.analysis-selected')",
                           context):
                    return context
                if self.js("!!document.querySelector('jmv-results-table')", context):
                    fallback = context
        return fallback

    def state(self, context):
        options, _ = self.options()
        return {
            "tables": self.js(TABLES, context),
            "controls": self.js(CONTROL_STATE, options),
            "titles": self.js("""[...document.querySelectorAll('h1,h2,h3,h4,[role=heading]')]
                .filter(node => node.getClientRects().length)
                .map(node => node.innerText.trim())""", context),
            "errors": self.js("""[...document.querySelectorAll(
                '[role=alert], .jmv-results-error, .jmv-results-error-message, .jmv-results-error-placement')]
                .filter(node => node.getClientRects().length)
                .map(node => node.innerText.trim()).filter(Boolean)""", context),
        }

    def settle(self, expected):
        context = until(self.results_context, "results frame")
        previous = None
        stable_since = 0

        def ready():
            nonlocal previous, stable_since
            state = self.state(context)
            if state["errors"]:
                raise RuntimeError(f"Visible result errors: {state['errors']}")
            if not expected(state) or not self.js(PAINT, context):
                previous = None
                return None
            if state != previous:
                previous, stable_since = state, time.monotonic()
                return None
            if time.monotonic() - stable_since >= .7:
                return state
            return None

        return context, until(ready, "Expected results did not reach a stable render")

    def tiled(self, context, selector, output, paint_context=None):
        """Scroll real elements into view and verify coverage in the outer viewport."""
        frame_url = self.js("location.href", context)
        owner = ("[...document.querySelectorAll('iframe')]"
                 f".find(frame => frame.src === {json.dumps(frame_url)})")
        expression = f"[...document.querySelectorAll({json.dumps(selector)})].filter(node => " \
                     "node.checkVisibility({checkOpacity:true, checkVisibilityCSS:true}) && " \
                     "node.offsetWidth > 4 && node.offsetHeight > 4)"
        rectangle = """node => {
            const b = node.getBoundingClientRect();
            const inside = (x, y) => {
                for (let parent = node.parentElement; parent; parent = parent.parentElement) {
                    const style = getComputedStyle(parent);
                    const edge = parent.getBoundingClientRect();
                    if (style.overflowX !== 'visible' && (x < edge.left || x > edge.right)) return false;
                    if (style.overflowY !== 'visible' && (y < edge.top || y > edge.bottom)) return false;
                }
                return x >= 0 && y >= 0 && x < innerWidth && y < innerHeight;
            };
            const corners = [[b.left+2,b.top+2], [b.right-2,b.top+2],
                [b.left+2,b.bottom-2], [b.right-2,b.bottom-2]];
            return corners.every(([x,y]) => inside(x,y)) ? corners : null;
        }"""
        count = self.js(f"({expression}).length", context)
        if not count:
            raise RuntimeError(f"No visible elements to capture: {selector}")
        missing = set(range(count))
        tiles = []
        while missing:
            first = min(missing)
            self.js(f"({expression})[{first}].scrollIntoView("
                    "{block:'center', inline:'nearest', behavior:'instant'})", context)
            self.js("new Promise(resolve => requestAnimationFrame(() => "
                    "requestAnimationFrame(() => resolve(true))))", context)
            if paint_context:
                until(lambda: self.js(PAINT, paint_context), "Paint after scrolling")
            corners = self.js(f"({expression}).map({rectangle})", context)
            indices = self.js(f"""(() => {{
                const frame = {owner};
                if (!frame) return null;
                const box = frame.getBoundingClientRect();
                const visible = points => points?.every(([x,y]) =>
                    document.elementFromPoint(box.x + frame.clientLeft + x,
                                              box.y + frame.clientTop + y) === frame);
                return {json.dumps(corners)}.flatMap((points, index) => visible(points) ? [index] : []);
            }})()""")
            if indices is None:
                raise RuntimeError("Unable to locate the iframe in the outer viewport")
            visible = set(indices)
            if len(corners) != count or first not in visible:
                raise RuntimeError(
                    f"Unable to capture complete element {first} of {count}: {selector}")
            path = output.with_name(f"{output.name}-{len(tiles) + 1:02d}.png")
            self.cdp.screenshot(self.page, path)
            tiles.append({"file": path.name, "elements": sorted(visible), "element_count": count})
            missing -= visible
        return tiles
