#!/usr/bin/env python3
# Stop: 応答に mermaid のコードブロックがあれば PNG に描き、Rex でエージェントの横のペインに出す。
# Claude Code の TUI は自分の画面を描き直すので、画像はエージェントのペインには描かず別のペインに出す。
import base64
import fcntl
import json
import os
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import termios
import tty
from pathlib import Path

CHROME = os.environ.get("REX_MERMAID_CHROME", "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome")
OPEN_FENCE = re.compile(r"^([ \t]*)(`{3,}|~{3,})[ \t]*mermaid\b")


def mermaid_blocks(text):
    blocks, body, fence, indent = [], None, "", 0
    for line in text.splitlines():
        if body is None:
            m = OPEN_FENCE.match(line)
            if m:
                indent, fence, body = len(m.group(1)), m.group(2), []
            continue
        stripped = line.strip()
        if stripped and set(stripped) == {fence[0]} and len(stripped) >= len(fence):
            blocks.append("\n".join(body))
            body = None
        else:
            body.append(line[indent:] if line[:indent].strip() == "" else line.lstrip())
    return [b for b in blocks if b.strip()]


def state_dir(block):
    return Path(tempfile.gettempdir()) / "rex-mermaid" / block.replace(":", "_")


def render(blocks, out):
    shutil.rmtree(out, ignore_errors=True)
    out.mkdir(parents=True)
    config = out / "puppeteer.json"
    config.write_text(json.dumps({"executablePath": CHROME, "headless": "new"}))
    for i, src in enumerate(blocks, 1):
        mmd, png = out / f"{i}.mmd", out / f"{i}.png"
        mmd.write_text(src)
        r = subprocess.run(
            ["mmdc", "-q", "-p", str(config), "-i", str(mmd), "-o", str(png), "-s", "2", "-b", "white"],
            capture_output=True, text=True, cwd=out,  # プロジェクトの .node-version に node を切り替えさせない
        )
        if r.returncode != 0:
            (out / f"{i}.err").write_text(r.stderr or r.stdout)


def show(block, out):
    pane_file = out.parent / (out.name + ".pane")
    if pane_file.exists():
        subprocess.run(["rex", "block", "close", pane_file.read_text().strip()], capture_output=True)
    r = subprocess.run(
        ["rex", "split", "-b", block, "--split=right", "--ratio", "40", "--focus=false", "--label", "mermaid",
         "--json", "--", sys.executable, os.path.realpath(__file__), "view", str(out)],
        capture_output=True, text=True,
    )
    if r.returncode == 0:
        pane_file.write_text(json.loads(r.stdout)["block_ids"][0])


def hook():
    block = os.environ.get("REX_BLOCK")
    if not block or not shutil.which("rex") or not shutil.which("mmdc"):
        return
    try:
        message = json.load(sys.stdin).get("last_assistant_message") or ""
    except ValueError:
        return
    blocks = mermaid_blocks(message)
    if not blocks:
        return
    # Chrome の起動を待つとターンの終わりが遅れるので、切り離して返る。
    if os.fork() != 0:
        return
    os.setsid()
    devnull = os.open(os.devnull, os.O_RDWR)
    for fd in (0, 1, 2):
        os.dup2(devnull, fd)
    out = state_dir(block)
    render(blocks, out)
    show(block, out)
    os._exit(0)


def png_size(path):
    with open(path, "rb") as f:
        head = f.read(24)
    return struct.unpack(">II", head[16:24])


def draw(path, cols, rows, cell_w, cell_h):
    w, h = png_size(path)
    scale = min(cols * cell_w / w, rows * cell_h / h, 1.0)
    c, r = max(1, round(w * scale / cell_w)), max(1, round(h * scale / cell_h))
    data = base64.b64encode(path.read_bytes())
    chunks = [data[i:i + 4096] for i in range(0, len(data), 4096)]
    out = sys.stdout.buffer
    for i, chunk in enumerate(chunks):
        head = f"a=T,f=100,q=2,c={c},r={r},".encode() if i == 0 else b""
        more = b"1" if i < len(chunks) - 1 else b"0"
        out.write(b"\x1b_G" + head + b"m=" + more + b";" + chunk + b"\x1b\\")
    out.write(b"\n")


def view(out):
    rows, cols, xpix, ypix = struct.unpack("HHHH", fcntl.ioctl(1, termios.TIOCGWINSZ, b"\0" * 8))
    cell_w, cell_h = (xpix / cols, ypix / rows) if xpix and ypix else (8.0, 16.0)
    for mmd in sorted(Path(out).glob("*.mmd"), key=lambda p: int(p.stem)):
        png, err = mmd.with_suffix(".png"), mmd.with_suffix(".err")
        if png.exists():
            draw(png, cols, rows - 2, cell_w, cell_h)
        else:
            sys.stdout.write(f"[{mmd.stem}] 描画に失敗しました\n{err.read_text() if err.exists() else ''}\n")
    sys.stdout.write("何かキーを押すと閉じます")
    sys.stdout.flush()
    tty.setcbreak(0)
    os.read(0, 1)


if __name__ == "__main__":
    if sys.argv[1:2] == ["view"]:
        view(sys.argv[2])
    else:
        hook()
