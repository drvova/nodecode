# again.py BINARY PART TIMES SIDE-BY-SIDE: how often a part fails, and where every thread stood
import subprocess, sys, concurrent.futures as cf
binary, part, times, beside = sys.argv[1], sys.argv[2], int(sys.argv[3]), int(sys.argv[4])
code = f"""
import sys, faulthandler, threading, runpy
faulthandler.dump_traceback_later(60, exit=False)
faulthandler.dump_traceback_later = lambda *a, **k: None
sys.argv = ["test/e2e.py", {binary!r}, {part!r}]
runpy.run_path("test/e2e.py", run_name="__main__")
"""
def one(i):
    try: r = subprocess.run([sys.executable, "-X", "utf8", "-c", code], stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=110)
    except subprocess.TimeoutExpired as e: return "TIMEOUT", (e.stdout or b"").decode("utf8", "replace")
    return r.returncode, r.stdout.decode("utf8", "replace")
bad = 0
with cf.ThreadPoolExecutor(beside) as p:
    for code_, said in p.map(one, range(times)):
        if code_: bad += 1; print("=====", part, code_); print(said[-110000:], flush=True)
print(f"===== {part}: {bad} of {times} failed")
