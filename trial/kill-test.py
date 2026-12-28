#!/usr/bin/env python3
"""Kill the real program at random moments while files are being edited.

Usage: trial/kill-test.py [ROUNDS [SEED]]
Two shared folders are made in a temporary directory. In each round the program runs
flat out and is killed with SIGKILL, so it gets no chance to tidy up. At the end both
folders must be the same, and everything written must be visible unless a later edit
replaced or deleted it.

This tests the program stopping. It does not test the power failing.
"""
import ctypes
import os
import random
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from pathlib import Path

ROUNDS = int(sys.argv[1]) if len(sys.argv) > 1 else 60
SEED = int(sys.argv[2]) if len(sys.argv) > 2 else random.randrange(10**6)
HERE = Path(__file__).resolve().parent
rng = random.Random(SEED)
top = Path(tempfile.mkdtemp(prefix="samefold-kill-"))
work = top / "t"
sides = [work / "Desktop", work / "Laptop"]
names = ["a.txt", "b.org", "photos/c.png", "photos/d.txt", "deep/er/e.txt", "large.bin"]
subprocess.run([HERE / "samefold-trial", "setup", work], check=True, stdout=subprocess.DEVNULL)

image = top / "image"
lisp = ["sbcl", "--noinform", "--non-interactive", "--no-userinit", "--eval", "(require :asdf)",
        "--eval", '(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))',
        "--eval", f'(push #p"{HERE.parent}/" asdf:*central-registry*)',
        "--eval", "(ql:quickload :samefold/trial :silent t)", "--eval",
        f'''(sb-ext:save-lisp-and-die "{image}" :executable t :toplevel (lambda () (sb-ext:disable-debugger)
             (let ((once (equal "once" (second sb-ext:*posix-argv*))))
               (loop (let ((good (samefold/trial::sync "{work}" t))) (when once (sb-ext:exit :code (if good 0 1))))))))''']
subprocess.run(lisp, check=True, stdout=subprocess.DEVNULL)

written, replaced, count = {}, set(), 0


libc = ctypes.CDLL(None, use_errno=True)


def move(source, target, flags):
    """Rename in one step: 1 refuses to replace, 2 exchanges the two files."""
    return libc.renameat2(-100, os.fsencode(source), -100, os.fsencode(target), flags) == 0


def edit():
    # Look at what actually came out, since the program may have just changed it.
    global count
    side, name = rng.choice(sides), rng.choice(names)
    path, spare = side / name, work / ".spare"
    spare.unlink(missing_ok=True)
    if rng.random() < .2:
        if move(path, spare, 1):
            replaced.add(first_line(spare))
        return
    count += 1
    text = f"text-{count}"
    spare.write_bytes(text.encode() + b"\n" + (os.urandom(3_000_000) if name == "large.bin" else b""))
    path.parent.mkdir(parents=True, exist_ok=True)
    if move(spare, path, 2):
        replaced.add(first_line(spare))
    elif not move(spare, path, 1):
        return      # The program placed a file or removed the empty folder just now.
    written[text] = f"{side.name}/{name}"


def first_line(path):
    return path.read_bytes().split(b"\n", 1)[0].decode()


kills = 0
for _ in range(ROUNDS):
    with open(top / "output", "w") as output:
        program = subprocess.Popen([image], stdout=output, stderr=subprocess.STDOUT)
    end = time.monotonic() + rng.uniform(.15, 1.1)
    while time.monotonic() < end:
        edit()
        time.sleep(rng.uniform(0, .06))
    if program.poll() is not None:
        sys.exit("The program stopped by itself:\n" + (top / "output").read_text()[-3000:])
    program.send_signal(signal.SIGKILL)
    program.wait()
    kills += 1
for _ in range(6):
    done = subprocess.run([image, "once"], stdout=subprocess.PIPE, text=True)
assert done.returncode == 0, done.stdout


def shown(side):
    return {str(p.relative_to(side)): p.read_bytes() for p in side.rglob("*")
            if p.is_file() and ".samefold" not in p.relative_to(side).parts}


one, two = map(shown, sides)
problems = []
if one != two:
    problems.append(f"The folders differ: {sorted(set(one) ^ set(two)) or 'contents'}")
visible = {content.split(b"\n", 1)[0].decode() for content in one.values()}
kept = {first_line(p) for side in sides for p in (side / ".samefold/kept").rglob("*") if p.is_file()}
left = [p for side in sides for p in (side / ".samefold/slots").iterdir()]
if left:
    problems.append(f"Unfinished files: {left}")
lost = [t for t in written if t not in visible and t not in replaced]
if lost:
    problems.append("Not visible: " + ", ".join(
        f"{t} from {written[t]}{' (kept)' if t in kept else ' (gone)'}" for t in lost))
print(f"seed {SEED}: {kills} kills, {len(written)} edits, {len(one)} files at the end, "
      f"{sum('(conflict ' in n for n in one)} conflict copies")
if problems:
    print("\n".join(problems), f"\nLeft in {top}")
    sys.exit(1)
shutil.rmtree(top)
print("Both folders are the same, and nothing was lost.")
