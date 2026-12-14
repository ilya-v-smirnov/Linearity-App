"""Records man/figures/demo.gif of the README: the synthetic IL-6 ELISA from the import to the report.

Run from the package root, after a change of the interface or of the demonstration analysis, with the app running:
    Rscript -e "shiny::runApp('.', port = 4321, launch.browser = FALSE)"
    python data-raw/make_demo_gif.py [path of Edge or Chrome]

Needs Python with Pillow and websocket-client, and Edge or Chrome, which is driven without a window through the
DevTools protocol. The screens are those of the app; only the cursor and the caption of the step are drawn over them.
"""
import base64
import io
import json
import os
import subprocess
import sys
import tempfile
import time
import urllib.request

import websocket
from PIL import Image

URL = 'http://localhost:4321/?lang=en'
OUT = 'man/figures/demo.gif'
BROWSER = sys.argv[1] if len(sys.argv) > 1 else r'C:\Program Files (x86)\Microsoft\Edge\Application\msedge.exe'
PORT = 9341
WIDTH, HEIGHT = 1280, 800       # window of the app
GIF_WIDTH = 1000

# The cursor, the mark of a click and the caption; no notifications and no transitions
OVERLAY = """(() => {
    const add = (id, css, html) => {
        const e = document.createElement('div');
        e.id = id; e.style.cssText = 'position:fixed;pointer-events:none;' + css; e.innerHTML = html;
        document.body.append(e);
    };
    add('gif-cursor', 'z-index:99999;left:900px;top:430px',
        '<svg width="26" height="32" viewBox="0 0 20 25"><path d="M2 1v18l4.6-4.2 3 7 3-1.3-3-6.8H16z" ' +
        'fill="#111" stroke="#fff" stroke-width="1.5"/></svg>');
    add('gif-click', 'z-index:99998;width:36px;height:36px;margin:-18px 0 0 -18px;border-radius:50%;' +
        'background:rgba(26,140,46,.35);display:none', '');
    add('gif-caption', 'z-index:99997;left:20px;bottom:9px;font:600 19px system-ui;color:#fff;background:#14532d;' +
        'padding:4px 16px;border-radius:18px', '');
    const s = document.createElement('style');
    s.textContent = '#shiny-notification-panel { display: none !important } ' +
        '* { caret-color: transparent !important; transition: none !important }';
    document.head.append(s);
})()"""
# Outputs of the hidden steps are always marked as recalculating: only the visible ones count
BUSY = """document.documentElement.classList.contains('shiny-busy') ||
    [...document.querySelectorAll('.recalculating')].some(x => x.offsetParent !== null)"""
SCROLLED = """[...document.querySelectorAll('.tab-pane.active .card-body')]
    .filter(x => x.offsetParent && x.scrollHeight > x.clientHeight + 20).pop()"""
EXAMPLES = "document.querySelector('.demo-menu [data-bs-toggle]')"
IL6 = "document.querySelector('#import-demo_elisa')"
INFOGRAPHICS = "[...document.querySelectorAll('a.nav-link')].find(a => a.textContent.trim() === 'Infographics')"
PDF = "[...document.querySelectorAll('.btn-danger')].find(x => x.offsetParent)"


def step(name):
    return f"document.querySelector('.navbar a[data-value=\"{name}\"]')"


class Recorder:
    def __init__(self, profile):
        self.process = subprocess.Popen([
            BROWSER, '--headless=new', f'--remote-debugging-port={PORT}', '--remote-allow-origins=*',
            f'--user-data-dir={profile}', '--no-first-run', 'about:blank'])
        self.frames, self.position, self.sent = [], (900, 430), 0
        for _ in range(40):
            try:
                pages = json.load(urllib.request.urlopen(f'http://127.0.0.1:{PORT}/json'))
                page = next(p for p in pages if p['type'] == 'page')
                break
            except (OSError, StopIteration):
                time.sleep(0.5)
        else:
            self.process.terminate()
            raise RuntimeError('The browser does not answer')
        self.socket = websocket.create_connection(page['webSocketDebuggerUrl'], timeout=90)
        self.send('Emulation.setDeviceMetricsOverride', width=WIDTH, height=HEIGHT, deviceScaleFactor=1, mobile=False)

    def send(self, method, **params):
        self.sent += 1
        self.socket.send(json.dumps({'id': self.sent, 'method': method, 'params': params}))
        while True:
            answer = json.loads(self.socket.recv())
            if answer.get('id') == self.sent:
                return answer.get('result', {})

    def js(self, code):
        answer = self.send('Runtime.evaluate', expression=code, awaitPromise=True, returnByValue=True)
        if 'exceptionDetails' in answer:
            raise RuntimeError(f'{code}\n{answer["exceptionDetails"]}')
        return answer.get('result', {}).get('value')

    def wait(self, least=1.0, most=40.0):
        """Waits until the visible outputs stay ready for a second."""
        time.sleep(least)
        end, ready = time.time() + most, 0
        while ready < 4:
            if time.time() > end:
                raise RuntimeError('The app is still busy')
            ready = 0 if self.js(BUSY) else ready + 1
            time.sleep(0.25)

    def snap(self, ms):
        png = base64.b64decode(self.send('Page.captureScreenshot', format='png')['data'])
        self.frames.append((Image.open(io.BytesIO(png)).convert('RGB'), ms))

    def caption(self, text):
        self.js(f"document.getElementById('gif-caption').textContent = {json.dumps(text)}")

    def move(self, element, n=6):
        x1, y1 = self.js(f'(() => {{ const b = ({element}).getBoundingClientRect(); '
                         'return [b.x + Math.min(b.width / 2, 120), b.y + b.height / 2] })()')
        x0, y0 = self.position
        for i in range(1, n + 1):
            k = (i / n)**2 * (3 - 2 * i / n)
            self.js(f"(s => {{ s.left = '{x0 + (x1 - x0) * k}px'; s.top = '{y0 + (y1 - y0) * k}px' }})"
                    "(document.getElementById('gif-cursor').style)")
            self.snap(60)
        self.position = (x1, y1)

    def click(self, element):
        self.move(element)
        x, y = self.position
        mark = "document.getElementById('gif-click').style"
        self.js(f"(s => {{ s.left = '{x}px'; s.top = '{y}px'; s.display = 'block' }})({mark})")
        self.snap(140)
        self.js(f"{mark}.display = 'none'")
        self.js(f'({element}).click()')

    def scroll(self, distance, n):
        for _ in range(n):
            self.js(f'({SCROLLED}).scrollTop += {distance / n}')
            time.sleep(0.15)
            self.snap(70)

    def close(self):
        try:
            self.send('Browser.close')
            self.process.wait(10)
        except Exception:
            self.process.terminate()


def record(r):
    r.send('Page.navigate', url=URL)
    time.sleep(6)
    r.wait()
    r.js(step('data') + '.click()')
    r.wait(2)
    r.js(OVERLAY)

    r.caption('Import the plate')
    r.snap(700)
    r.click(EXAMPLES)
    time.sleep(0.6)
    r.snap(400)
    r.click(IL6)
    r.wait(4)
    r.snap(1900)

    r.click(step('curve'))
    r.caption('Fit the curve')
    r.wait(5)
    r.snap(2300)
    r.scroll(270, 5)
    r.snap(1900)

    r.click(step('summary'))
    r.caption('Check the samples and QC')
    r.wait(4)
    r.snap(200)
    r.click(INFOGRAPHICS)
    r.wait(5)
    r.snap(2200)

    r.click(step('report'))
    r.caption('Get the report')
    r.wait(5)
    r.snap(1400)
    r.scroll(550, 8)
    r.snap(1000)
    r.move(PDF)
    r.snap(2000)


def save(frames):
    size = (GIF_WIDTH, round(HEIGHT * GIF_WIDTH / WIDTH))
    images = [image.resize(size, Image.LANCZOS) for image, _ in frames]
    # One palette for all frames, from the longest of them: the colours do not flicker and the file is smaller
    longest = sorted(range(len(frames)), key=lambda i: -frames[i][1])[:6]
    sheet = Image.new('RGB', (size[0], size[1] * len(longest)))
    for k, i in enumerate(longest):
        sheet.paste(images[i], (0, k * size[1]))
    palette = sheet.quantize(255, method=Image.Quantize.MEDIANCUT)
    images = [image.quantize(palette=palette, dither=Image.Dither.NONE) for image in images]
    images[0].save(OUT, save_all=True, append_images=images[1:], duration=[ms for _, ms in frames], loop=0)
    print(f'{OUT}: {len(frames)} frames, {sum(ms for _, ms in frames) / 1000:.1f} s, '
          f'{os.path.getsize(OUT) / 1e6:.2f} MB')


if __name__ == '__main__':
    with tempfile.TemporaryDirectory(ignore_cleanup_errors=True) as profile:
        recorder = Recorder(profile)
        try:
            record(recorder)
        finally:
            recorder.close()
        save(recorder.frames)
