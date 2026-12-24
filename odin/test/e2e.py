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
    # Refuses a request of more messages than this, as one too long for the model.
    most = 1000

    def log_message(self, *args):
        pass

    def event(self, **chunk):
        self.wfile.write(b"data: " + json.dumps(chunk).encode() + b"\n\n")
        self.wfile.flush()

    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        Provider.asked.append(body)
        if len(body["messages"]) > Provider.most:
            refusal = b'{"error":{"message":"This model\'s maximum context length is 9 tokens"}}'
            self.send_response(400)
            self.send_header("Content-Length", str(len(refusal)))
            self.end_headers()
            self.wfile.write(refusal)
            return
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()
        last = body["messages"][-1]
        # A prompt is one line here; what stands ahead of it may quote older ones.
        text = last["content"].rsplit("\n", 1)[-1] if last["role"] == "user" else last["content"]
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
    def __init__(self, env, folder, *args):
        self.pid, self.fd = pty.fork()
        if self.pid == 0:
            os.chdir(folder)
            os.execve(BINARY, [BINARY, *args], env)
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


def evaluate(run, **more):
    return "eval: " + json.dumps({"run": run, **more})


def sessions(run, env, root):
    """Saved sessions: undo with files, forks, a crash, eviction and recall."""
    work = os.path.join(root, "work")
    os.makedirs(work)

    def write(name, text):
        with open(os.path.join(work, name), "w") as f:
            f.write(text)

    def read(name):
        try:
            with open(os.path.join(work, name)) as f:
                return f.read()
        except FileNotFoundError:
            return None

    def prompts():
        return [m["content"] for m in Provider.asked[-1]["messages"] if m["role"] == "user"]

    write("kept", "before")
    write("mine", "before")
    term = Terminal(env, work)
    term.until("› ")
    term.say("/undo")
    term.until("nothing to undo")
    term.until("› ")
    term.say("first")
    term.until("heard: first")
    term.until("› ")
    term.say(evaluate('nc.write_file("kept", "after"); nc.write_file("mine", "after"); nc.write_file("made", "after"); nc.state_set("k", "set")'))
    term.until("heard: ")
    term.until("› ")
    write("mine", "edited since")
    term.say("/undo")
    said = term.until("› ")
    assert "files put back: kept, made" in said and "something else: mine" in said, said
    assert (read("kept"), read("mine"), read("made")) == ("before", "edited since", None)
    term.say(evaluate('_, found := nc.state_get("k"); nc.print("k is there:", found)'))
    term.until("k is there: false")
    term.until("› ")
    assert len(prompts()) == 2, prompts()
    term.say("/tree")
    said = term.until("› ")
    assert "*   1  first" in said and "    2  eval" in said and ">   3  eval" in said and "(from 1)" in said, said
    term.say("/tree 2")
    said = term.until("› ")
    assert (read("kept"), read("made")) == ("after", "after"), said

    # A fork goes its own way.
    term.say("/fork")
    fork = term.until(" goes on from ").split()[-1]
    original = term.until("\r\n").strip()
    term.until("› ")
    term.say("only in the fork")
    term.until("heard: only in the fork")
    term.until("› ")
    assert len(prompts()) == 3, prompts()
    busy = run("resume", fork, stdin="hello")
    assert busy.returncode == 1 and f"process {term.pid}" in busy.stderr, busy
    listed = run("sessions").stdout
    assert fork in listed and original in listed and work in listed, listed

    # Killed in the middle of an evaluation, the turn is taken up again.
    term.say(evaluate('nc.sh("touch started; sleep 20")'))
    while read("started") is None:
        time.sleep(0.05)
    os.kill(term.pid, signal.SIGKILL)
    os.waitpid(term.pid, 0)
    assert ", unfinished" in run("sessions").stdout
    asked = len(Provider.asked)
    term = Terminal(env, work, "-c")
    term.until("cut off")
    term.until("heard: [interrupted")
    term.until("› ")
    assert len(Provider.asked) == asked + 1
    term.say(evaluate('nc.print(nc.state_get("k")); nc.print(nc.recall("only in the"))'))
    result = term.until("› ")
    assert "  set" in result and "answer" in result, result

    # A request the provider finds too long is sent again without the oldest turns.
    Provider.most = 6
    term.say("squeeze")
    term.until("the oldest history left it")
    term.until("heard: squeeze")
    term.until("› ")
    assert "[history evicted: seq " in prompts()[0], prompts()
    window = prompts()
    Provider.most = 1000
    os.kill(term.pid, signal.SIGINT)
    term.until(f"To resume: nodecode-odin resume {fork}")
    os.waitpid(term.pid, 0)
    again = run("resume", fork, stdin="again")
    assert again.stdout.strip() == "heard: again", again
    assert prompts() == window + ["again"], (prompts(), window)

    before = run("sessions").stdout
    assert run("--ephemeral", stdin="hello").returncode == 0
    assert run("sessions").stdout == before
    assert run("resume", "s-NOSUCH00", stdin="hello").returncode == 1
    assert run("-c", "--ephemeral").returncode == 2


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

        sessions(run, env, root)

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
