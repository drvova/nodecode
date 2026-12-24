#!/usr/bin/env python3
"""Drives the built binary as a person would, against a scripted provider.

usage: e2e.py BINARY [PART]    (needs `odin` on PATH, or NODECODE_ODIN)
"""
import http.server
import json
import os
import pty
import queue
import select
import signal
import socket
import subprocess
import sys
import tempfile
import threading
import time

BINARY = os.path.abspath(sys.argv[1])
# What must not outlive a part that fails.
STARTED = []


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
    # A second client of the session: the shell sees its turn.
    beside = run("resume", fork, stdin="from beside")
    assert (beside.returncode, beside.stdout.strip()) == (0, "heard: from beside"), beside
    term.until("› from beside")
    term.until("heard: from beside")
    term.until("› ")
    listed = run("sessions").stdout
    assert fork in listed and original in listed and work in listed, listed

    # The shell killed in the middle of an evaluation, the turn is taken up again.
    term.say(evaluate('nc.sh("touch started; sleep 20")'))
    while read("started") is None:
        time.sleep(0.05)
    os.kill(term.pid, signal.SIGKILL)
    os.waitpid(term.pid, 0)
    assert ", unfinished" in run("sessions").stdout
    asked = len(Provider.asked)
    term = Terminal(env, work, "-c")
    term.until("was not over")
    term.until("heard: [interrupted")
    term.until("› ")
    assert len(Provider.asked) == asked + 1

    # The organism killed, its client starts another and the turn goes on there.
    os.remove(os.path.join(work, "started"))
    term.say(evaluate('nc.sh("touch started; sleep 20")'))
    while read("started") is None:
        time.sleep(0.05)
    os.kill(organism(root), signal.SIGKILL)
    term.until("the organism went")
    term.until("heard: [interrupted")
    term.until("› ")

    # Background work that ends wakes the model.
    term.say(evaluate('nc.sh("sleep 1"); nc.print("late")', yield_time_ms=100))
    term.until("heard: ")
    term.until("[a background evaluation ended]")
    term.until("heard: [a background evaluation ended]")
    term.until("› ")
    assert "late" in prompts()[-1], prompts()[-1]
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
    assert run("--ephemeral", stdin="hello").stdout.strip() == "heard: hello"
    assert run("sessions").stdout == before
    assert run("resume", "s-NOSUCH00", stdin="hello").returncode == 1
    assert run("-c", "--ephemeral").returncode == 2


def organism(root):
    """The pid of the process that serves the home."""
    with socket.socket(socket.AF_UNIX) as s:
        s.connect(os.path.join(root, ".nodecode/odin/gateway.sock"))
        return json.loads(s.makefile().readline())["payload"]["pid"]


class Program:
    """A client that speaks JSON lines."""

    def __init__(self, env, folder, *args):
        self.process = subprocess.Popen([BINARY, *args], env=env, cwd=folder, text=True, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        self.lines = queue.Queue()
        threading.Thread(target=self.read, daemon=True).start()

    def read(self):
        for line in self.process.stdout:
            self.lines.put(json.loads(line))
        self.lines.put(None)

    def say(self, **message):
        self.process.stdin.write(json.dumps(message) + "\n")
        self.process.stdin.flush()

    def until(self, wanted, seconds=20):
        """The first message that `wanted` holds for, and those before it."""
        before = []
        deadline = time.time() + seconds
        while True:
            try:
                message = self.lines.get(timeout=max(0.01, deadline - time.time()))
            except queue.Empty:
                raise AssertionError(f"not said, after {before}")
            assert message is not None, (before, self.process.stderr.read())
            if wanted(message):
                return message, before
            before.append(message)

    def leave(self):
        self.process.stdin.close()
        return self.process.wait(10)


def serving(env):
    process = subprocess.Popen([BINARY, "serve"], env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True)
    STARTED.append(process)
    return process


def fact(kind):
    return lambda m: m["payload"].get("frame", {}).get("event", {}).get("type") == kind


def result(command):
    return lambda m: m["payload"].get("result", {}).get("command_id") == command


def rpc(run, env, root):
    """The sync protocol: replay, admission, the queue, steering, cancelling."""
    program = Program(env, root, "rpc")
    first = program.until(lambda m: True)[0]
    assert first["payload"]["type"] == "session_stream_resumed" and first["payload"]["accumulated_frames"] == [], first
    session = first["session_id"]
    program.say(type="start_turn", command_id="one", request={"prompt": "hello"})
    done, before = program.until(fact("turn.completed"))
    assert any(result("one")(m) and m["payload"]["result"]["status"] == "accepted" for m in before), before
    kinds = [m["payload"]["frame"]["event"]["type"] for m in before if "frame" in m["payload"]]
    assert kinds == ["turn.started", "turn.input_committed", "turn.assistant_message_completed"], kinds
    sequences = [m["sequence"] for m in [first, *before, done] if m["sequence"]]
    assert sequences == list(range(1, len(sequences) + 1)), sequences

    # One runs, one waits, one is taken back, one cuts in.
    program.say(type="start_turn", command_id="slow", request={"prompt": "slow"})
    program.until(lambda m: m["payload"]["type"] == "item_delta")
    program.say(type="start_turn", command_id="next", request={"prompt": "waits"})
    waiting = program.until(result("next"))[0]["payload"]["result"]
    assert waiting["status"] == "queued" and waiting["response"]["queue_depth"] == 1, waiting
    program.say(type="start_turn", command_id="gone", request={"prompt": "never"})
    gone = program.until(result("gone"))[0]["payload"]["result"]["response"]["turn_id"]
    program.say(type="withdraw_prompt", command_id="back", prompt_id=gone)
    assert program.until(result("back"))[0]["payload"]["result"]["response"]["content"] == "never"
    program.say(type="cancel_turn", command_id="no", turn_id="another")
    assert program.until(result("no"))[0]["payload"]["result"]["code"] == "turn_mismatch"
    program.say(type="get_state", command_id="state")
    state = program.until(result("state"))[0]["payload"]["result"]["response"]
    assert [p["content"] for p in state["pending_prompts"]] == ["waits"] and state["target"]["model"] == "m", state
    program.say(type="cancel_turn", command_id="yes", turn_id=state["turn_id"])
    cancelled = program.until(fact("turn.cancelled"))[0]
    assert cancelled["payload"]["frame"]["turn_id"] == state["turn_id"]
    program.until(fact("turn.completed"))

    # A steering prompt goes ahead of the queue, at the end of the round that runs.
    program.say(type="start_turn", command_id="busy", request={"prompt": evaluate('nc.sh("sleep 1")')})
    running = program.until(fact("turn.tool_call_started"))[0]["payload"]["frame"]["turn_id"]
    program.say(type="start_turn", command_id="later", request={"prompt": "later"})
    program.say(type="steer_turn", command_id="steer", request={"prompt": "sooner", "expected_turn_id": running})
    assert program.until(result("steer"))[0]["payload"]["result"]["message"] == "turn steered"
    asked = [program.until(fact("turn.input_committed"))[0]["payload"]["frame"]["event"]["payload"]["message"]["content"] for _ in range(2)]
    assert asked == ["sooner", "later"], asked
    cursor = program.until(fact("turn.completed"))[0]["cursor"]

    # Lines that are no commands are answered, and end nothing.
    program.process.stdin.write("[]\n{\n")
    program.say(type="nonsense")
    for _ in range(3):
        program.until(lambda m: m["payload"]["type"] == "sync_protocol_error")
    program.say(type="navigate_checkpoint", command_id="undo", direction="undo")
    program.until(lambda m: m["payload"]["type"] == "session_resync_required")
    program.say(type="navigate_checkpoint", command_id="redo", direction="redo")
    assert program.until(result("redo"))[0]["payload"]["result"]["message"] == "session head moved"
    program.say(type="start_turn", command_id="last", request={"prompt": "last"})
    end = program.until(fact("turn.completed"))[0]["cursor"]
    assert program.leave() == 0

    whole = Program(env, root, "rpc", session)
    frames = whole.until(lambda m: True)[0]["payload"]["accumulated_frames"]
    assert [f["event"]["payload"]["message"]["content"] for f in frames if f["event"]["type"] == "turn.input_committed"][-2:] == ["later", "last"]
    # The head moved since, so what was read up to there is not what the session shows.
    moved = Program(env, root, "rpc", session, "--cursor", str(cursor))
    assert "resumed_after" not in moved.until(lambda m: True)[0]["payload"]
    rest = Program(env, root, "rpc", session, "--cursor", str(end))
    resumed = rest.until(lambda m: True)[0]["payload"]
    assert resumed["resumed_after"] == end and resumed["accumulated_frames"] == [], resumed
    assert (whole.leave(), moved.leave(), rest.leave()) == (0, 0, 0)
    assert run("rpc", session, "--cursor", "five").returncode == 2
    assert run("rpc", "s-NOSUCH00").returncode == 1


def tools(run, env, root):
    """Another agent asks over MCP."""
    program = Program(env, root, "mcp")

    def call(id, prompt):
        program.say(jsonrpc="2.0", id=id, method="tools/call", params={"name": "evaluate-in-nodecode", "arguments": {"prompt": prompt}})

    def answer(id):
        return program.until(lambda m: m.get("id") == id)[0]

    program.say(jsonrpc="2.0", id=0, method="initialize", params={})
    assert answer(0)["result"]["protocolVersion"] == "2024-11-05"
    call(1, "early")
    assert answer(1)["error"]["code"] == -32002
    program.say(jsonrpc="2.0", method="notifications/initialized")
    program.say(jsonrpc="2.0", id=2, method="tools/list")
    assert answer(2)["result"]["tools"][0]["name"] == "evaluate-in-nodecode"
    call("three", "hello")
    assert answer("three")["result"] == {"content": [{"type": "text", "text": "heard: hello"}]}
    call(4, "slow")
    call(5, "too many")
    assert answer(5)["error"]["code"] == -32002
    program.say(jsonrpc="2.0", method="notifications/cancelled", params={"requestId": 4})
    deadline = time.time() + 10
    while True:
        call(6, "after")
        said = answer(6)
        if "result" in said:
            break
        assert time.time() < deadline, said
        time.sleep(0.05)
    assert said["result"]["content"][0]["text"] == "heard: after", said
    program.say(jsonrpc="2.0", id=7, method="nonsense")
    assert answer(7)["error"]["code"] == -32601
    assert program.leave() == 0


def editor(run, env, root):
    """An editor's sessions over ACP."""
    program = Program(env, root, "acp")

    def ask(id, method, **params):
        program.say(jsonrpc="2.0", id=id, method=method, params=params)
        return program.until(lambda m: m.get("id") == id)

    def updates(messages, kind):
        return [m["params"]["update"] for m in messages if m.get("method") == "session/update" and m["params"]["update"]["sessionUpdate"] == kind]

    def text(messages, kind="agent_message_chunk"):
        return "".join(u["content"]["text"] for u in updates(messages, kind))

    assert ask(0, "initialize", protocolVersion=1)[0]["result"]["protocolVersion"] == 1
    session = ask(1, "session/new", cwd=root, mcpServers=[])[0]["result"]["sessionId"]
    other = ask(2, "session/new", cwd=root, mcpServers=[])[0]["result"]["sessionId"]
    assert ask(3, "session/new", cwd="here")[0]["error"]["code"] == -32602
    done, said = ask(4, "session/prompt", sessionId=session, prompt=[{"type": "text", "text": "hello"}])
    assert done["result"] == {"stopReason": "end_turn"} and text(said) == "heard: hello", said
    code = evaluate('// look around\nnc.print("seen")')
    done, said = ask(5, "session/prompt", sessionId=session, prompt=[{"type": "text", "text": code}])
    assert updates(said, "tool_call")[0]["title"] == "look around", said
    assert "seen" in updates(said, "tool_call_update")[0]["content"][0]["content"]["text"], said
    # Two sessions at once; one is cancelled.
    program.say(jsonrpc="2.0", id=6, method="session/prompt", params={"sessionId": session, "prompt": [{"type": "text", "text": "slow"}]})
    program.until(lambda m: updates([m], "agent_message_chunk"))
    assert text(ask(7, "session/prompt", sessionId=other, prompt=[{"type": "text", "text": "meanwhile"}])[1]) == "heard: meanwhile"
    program.say(jsonrpc="2.0", method="session/cancel", params={"sessionId": session})
    assert program.until(lambda m: m.get("id") == 6)[0]["result"] == {"stopReason": "cancelled"}
    done, said = ask(8, "session/prompt", sessionId=session, prompt=[{"type": "text", "text": "/usage"}])
    assert "tokens in" in text(said), said
    listed = ask(9, "session/list", cwd=root)[0]["result"]["sessions"]
    assert {session, other} <= {s["sessionId"] for s in listed}, listed
    assert ask(10, "session/close", sessionId=session)[0]["result"] == {}
    assert ask(11, "session/prompt", sessionId=session, prompt=[{"type": "text", "text": "x"}])[0]["error"]["code"] == -32002
    done, said = ask(12, "session/load", sessionId=session, cwd=root, mcpServers=[])
    assert text(said, "user_message_chunk").startswith("hello") and text(said).startswith("heard: hello"), said
    assert program.leave() == 0


def service(run, env, root):
    """serve: it waits for its turn, outlives its clients, and stops in good order."""
    first = serving(env)
    assert " serves " in first.stdout.readline()
    second = serving(env)
    assert f"process {first.pid} serves" in second.stderr.readline()
    assert run(stdin="hello").returncode == 0
    assert organism(root) == first.pid
    socket_mode = os.stat(os.path.join(root, ".nodecode/odin/gateway.sock")).st_mode & 0o777
    assert socket_mode == 0o600, oct(socket_mode)

    # Prompts side by side, each in a session of its own.
    pipes = [subprocess.Popen([BINARY], env=env, cwd=root, stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True) for _ in range(6)]
    for i, pipe in enumerate(pipes):
        pipe.stdin.write(evaluate(f'nc.print("number {i}")'))
        pipe.stdin.close()
    for i, pipe in enumerate(pipes):
        assert pipe.stdout.read().strip() == f"heard: number {i}" and pipe.wait(20) == 0

    # Stopped in the middle of a turn, with one that waits: both are taken up by the next.
    program = Program(env, root, "rpc")
    session = program.until(lambda m: True)[0]["session_id"]
    program.say(type="start_turn", request={"prompt": evaluate('nc.sh("touch halfway; sleep 20")')})
    while not os.path.exists(os.path.join(root, "halfway")):
        time.sleep(0.05)
    program.say(type="start_turn", command_id="queued", request={"prompt": "in line"})
    program.until(result("queued"))
    started = time.time()
    first.send_signal(signal.SIGTERM)
    assert first.wait(10) == 0 and time.time() - started < 5
    assert program.process.wait(10) == 1
    assert " serves " in second.stdout.readline()
    deadline = time.time() + 20
    while ", unfinished" in run("sessions").stdout or not any("in line" in str(b["messages"][-1]["content"]) for b in Provider.asked):
        assert time.time() < deadline
        time.sleep(0.1)
    assert session in run("sessions").stdout
    second.send_signal(signal.SIGINT)
    assert second.wait(10) == 0


def shell(run, env, root):
    """A launch, a pipe, a kept command, a crash, Ctrl-C, and a layer that broke."""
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

    # The shell was the last client, so the organism ends too.
    deadline = time.time() + 10
    while os.path.exists(os.path.join(root, ".nodecode/odin/gateway.sock")):
        assert time.time() < deadline
        time.sleep(0.02)
    # A layer that no longer builds is said, and does not stop the launch.
    with open(os.path.join(root, ".nodecode/odin/layer/broken.odin"), "w") as f:
        f.write("package you\nbroken :: proc( {\n")
    limp = run(stdin="hello")
    assert limp.returncode == 0 and "are not loaded" in limp.stderr, limp

    assert run("nonsense").returncode == 2
    assert run("-p", "../x", "layer").returncode == 1


def drive(part):
    """Runs one part in a home of its own."""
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

        try:
            part(run, env, root)
        finally:
            for process in STARTED:
                process.kill()


PARTS = {part.__name__: part for part in (shell, sessions, rpc, tools, editor, service)}


def main():
    if len(sys.argv) > 2:
        drive(PARTS[sys.argv[2]])
        return
    # Side by side: each has its own home, provider and organism.
    started = {name: subprocess.Popen([sys.executable, __file__, BINARY, name], stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True) for name in PARTS}
    failed = False
    for name, process in started.items():
        said = process.communicate()[0]
        if process.returncode:
            failed = True
            print(f"e2e: {name} failed\n{said}")
    if failed:
        sys.exit(1)
    print("e2e: all passed")


if __name__ == "__main__":
    main()
