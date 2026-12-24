// The one socket to the organism: commands out, each answered by its id, and
// what the gateway tells in between. It comes back by itself.

export class Link {
  constructor(token, { onOpen, onLost, onPayload, onRefused }) {
    Object.assign(this, { token, onOpen, onLost, onPayload, onRefused });
    this.waiting = new Map();
    this.count = 0;
    this.wait = 500;
    this.dial();
  }

  dial() {
    const socket = new WebSocket(`${location.protocol === "https:" ? "wss" : "ws"}://${location.host}/gateway`);
    this.socket = socket;
    // Over the relay the cookie has let this browser in, and there is no token.
    socket.onopen = () => this.token && socket.send(JSON.stringify({ type: "gateway_connect", token: this.token }));
    socket.onmessage = (event) => this.hear(JSON.parse(event.data));
    socket.onclose = () => {
      // From afar a socket that never opened may be one this browser is no
      // longer allowed. A reload then brings the page that asks.
      if (!this.up && !this.token) {
        fetch("/web/").then(({ status }) => status === 401 && location.reload(), () => {});
      }
      this.up = false;
      for (const { reject } of this.waiting.values()) reject(new Error("the organism went before it answered"));
      this.waiting.clear();
      if (this.refused) return;
      this.onLost();
      setTimeout(() => this.dial(), this.wait);
      this.wait = Math.min(this.wait * 2, 10000);
    };
  }

  hear({ session_id: session, cursor, payload }) {
    if (payload.type === "gateway_connect_ack") {
      this.up = true;
      this.wait = 500;
      this.onOpen(payload);
    } else if (payload.type === "gateway_turn_command_result") {
      const { command_id: id, status, message, response } = payload.result;
      const asked = this.waiting.get(id);
      this.waiting.delete(id);
      if (status === "rejected") asked?.reject(Object.assign(new Error(message), { code: payload.result.code }));
      else asked?.resolve({ ...response, session_id: response?.session_id ?? payload.result.session_id });
    } else if (payload.type === "sync_protocol_error" && payload.code === "unauthorized") {
      this.refused = true;
      this.onRefused();
    } else {
      this.onPayload(payload, session ?? payload.session_id, cursor);
    }
  }

  send(command) {
    if (this.up) this.socket.send(JSON.stringify(command));
  }

  ask(type, more = {}) {
    if (!this.up) return Promise.reject(new Error("the organism is not there"));
    const id = `web-${Date.now().toString(36)}-${(this.count += 1)}`;
    return new Promise((resolve, reject) => {
      this.waiting.set(id, { resolve, reject });
      this.send({ type, command_id: id, ...more });
    });
  }
}
