# Runs each organism test alone, and says how its process ended.
import glob, os, re, subprocess, sys, concurrent.futures as cf
exe = sys.argv[1]; src = open("src/organism/organism_test.odin").read() + open("src/organism/cells_test.odin").read()
odin = os.environ["NODECODE_ODIN"]
names = re.findall(r"@\(test\)\n(\w+) ::", src)
cdb = r"C:\Program Files (x86)\Windows Kits\10\Debuggers\x64\cdb.exe"
print("cdb", os.path.exists(cdb), flush=True)
def one(n):
    out = f"{exe}-{n}.exe"
    b = subprocess.run([odin, "build", "src/organism", "-build-mode:test", "-debug", f"-define:ODIN_TEST_NAMES=organism.{n}", "-define:ODIN_TEST_FANCY=false", f"-out:{out}"], capture_output=True, text=True)
    if b.returncode: return n, b.returncode, b.stdout + b.stderr
    try: r = subprocess.run([out], stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=100)
    except subprocess.TimeoutExpired as e: return n, "TIMEOUT", (e.stdout or b"").decode("utf8", "replace")
    said = r.stdout.decode("utf8", "replace")
    if r.returncode not in (0, 1) and os.path.exists(cdb):
        try:
            d = subprocess.run([cdb, "-g", "-G", "-c", "sxd av; .exr -1; .ecxr; k 40; ~*k 12; q", out], stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=100, stdin=subprocess.DEVNULL)
            said += "\n--- cdb\n" + d.stdout.decode("utf8", "replace")[-9000:]
        except subprocess.TimeoutExpired as e: said += "\n--- cdb timeout\n" + (e.stdout or b"").decode("utf8","replace")[-6000:]
    return n, hex(r.returncode & 0xffffffff), said
with cf.ThreadPoolExecutor(3) as p:
    for n, code, said in p.map(one, names):
        print("=====", n, code); print(said if code != "0x0" else "", flush=True)
