#!/usr/bin/env python3
"""Drives the built binary as a person would, against a scripted provider.

usage: e2e.py BINARY    (needs `odin` on PATH, or NODECODE_ODIN)
"""
import http.server
import json
import os
import pty
import select
import signal
import subprocess
import sys
import tempfile
import threading
import time

BINARY = os.path.abspath(sys.argv[1])


class Provider(http.server.BaseHTTPRequestHandler):
    """Answers by the last user text: a tool call for `eval: ...`, else an echo."""

    asked = []

    def log_message(self, *args):
        pass

    def event(self, **chunk):
        self.wfile.write(b"data: " + json.dumps(chunk).encode() + b"\n\n")
        self.wfile.flush()

    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        Provider.asked.append(body)
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()
        last = body["messages"][-1]
        text = last["content"]
        if last["role"] == "user" and "slow" in text:
            self.event(choices=[{"delta": {"content": "thinking it over"}}])
            time.sleep(5)
            return
        if last["role"] == "user" and "eval:" in text:
            arguments = text.split("eval:", 1)[1].strip()
            call = {"index": 0, "id": "c1", "function": {"name": "eval", "arguments": arguments}}
            self.event(choices=[{"delta": {"tool_calls": [call]}}])
            self.event(choices=[{"delta": {}, "finish_reason": "tool_calls"}])
        else:
            self.event(choices=[{"delta": {"content": "heard: " + text}}])
            self.event(choices=[{"delta": {}, "finish_reason": "stop"}])
        self.wfile.write(b"data: [DONE]\n\n")


class Terminal:
    def __init__(self, env, folder):
        self.pid, self.fd = pty.fork()
        if self.pid == 0:
            os.chdir(folder)
            os.execve(BINARY, [BINARY], env)
        self.seen = ""

    def until(self, text, seconds=20):
        deadline = time.time() + seconds
        while text not in self.seen:
            left = deadline - time.time()
            if left <= 0 or not select.select([self.fd], [], [], left)[0]:
                raise AssertionError(f"no {text!r} on the screen:\n{self.seen}")
            try:
                self.seen += os.read(self.fd, 65536).decode(errors="replace")
            except OSError:
                raise AssertionError(f"it left before {text!r}:\n{self.seen}")
        before, _, self.seen = self.seen.partition(text)
        return before

    def say(self, line):
        os.write(self.fd, line.encode() + b"\n")


def main():
    server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Provider)
    threading.Thread(target=server.serve_forever, daemon=True).start()
    with tempfile.TemporaryDirectory() as root:
        home = os.path.join(root, ".nodecode")
        os.makedirs(home)
        with open(os.path.join(home, "config.jsonc"), "w") as f:
            f.write("""{ // a comment
              "general": {"default_model": {"provider": "fake", "model": "m"}},
              "providers": {"fake": {"sdk": "openai-completions", "api_key": "k",
                "base_url": "http://127.0.0.1:%d/v1"}}, }""" % server.server_port)
        env = {**os.environ, "HOME": root, "XDG_CACHE_HOME": os.path.join(root, "cache")}
        for name in ("NODECODE_MODEL", "NODECODE_PROVIDER", "NODECODE_ENDPOINT", "NODECODE_API_KEY"):
            env.pop(name, None)

        def run(*args, stdin=""):
            return subprocess.run([BINARY, *args], input=stdin, env=env, cwd=root, text=True, capture_output=True, timeout=30)

        doctor = run("doctor")
        assert doctor.returncode == 0, doctor.stdout + doctor.stderr

        # One turn from a pipe: the answer alone on stdout.
        once = run(stdin="hello")
        assert (once.returncode, once.stdout.strip()) == (0, "heard: hello"), once

        define = json.dumps({
            "define": 'command_greet :: proc(args: string) -> string { return fmt.tprintf("hello, %s", args) }',
            "run": 'nc.print(command_greet("you"))'})
        kept = run(stdin="eval: " + define)
        assert "hello, you" in kept.stdout and "kept command_greet" in kept.stdout, kept
        assert "command_greet :: proc(args: string) -> string" in run("layer").stdout

        term = Terminal(env, root)
        term.until("› ")
        term.say("/greet again")
        term.until("hello, again")
        # A crash in evaluated code is an answer; the shell goes on.
        term.say("eval: " + json.dumps({"run": "p: ^int; x := p^; nc.print(x)"}))
        term.until("nil pointer")
        term.until("› ")
        # Ctrl-C stops a stream, then an evaluation, and leaves the shell usable.
        for busy, sign in (("slow", "thinking it over"), ("eval: " + json.dumps({"run": 'nc.sh("touch began; sleep 20")'}), None)):
            term.say(busy)
            if sign:
                term.until(sign)
            else:
                while not os.path.exists(os.path.join(root, "began")):
                    time.sleep(0.05)
            started = time.time()
            os.kill(term.pid, signal.SIGINT)
            term.until("stopped", 5)
            term.until("› ")
            assert time.time() - started < 4
        term.say("after")
        term.until("heard: after")
        term.until("› ")
        # Every call in what was sent has its result.
        history = Provider.asked[-1]["messages"]
        calls = [c["id"] for m in history for c in m.get("tool_calls", [])]
        results = [m["tool_call_id"] for m in history if m["role"] == "tool"]
        assert calls == results and len(calls) == 2, history
        assert "command_greet" in history[0]["content"]
        term.say("/quit")
        assert os.waitpid(term.pid, 0)[1] == 0

        # A layer that no longer builds is said, and does not stop the launch.
        with open(os.path.join(home, "odin/layer/broken.odin"), "w") as f:
            f.write("package you\nbroken :: proc( {\n")
        limp = run(stdin="hello")
        assert limp.returncode == 0 and "are not loaded" in limp.stderr, limp

        assert run("serve").returncode == 2
        assert run("-p", "../x", "layer").returncode == 1
    print("e2e: all passed")


if __name__ == "__main__":
    main()
