import { Effect } from "effect";
import { afterEach, expect, it, vi } from "vitest";
import { connectSocket } from "./SocketService";

class FakeSocket {
  static OPEN = 1;
  static last: FakeSocket;
  onopen: () => void = () => {};
  onmessage: (message: { data: string }) => void = () => {};
  sent: string[] = [];
  constructor() {
    FakeSocket.last = this;
    queueMicrotask(() => this.onopen());
  }
  send(frame: string) {
    this.sent.push(frame);
  }
}

afterEach(() => {
  vi.unstubAllEnvs();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

it("writes no game message to the console on the live site", async () => {
  vi.stubGlobal("WebSocket", FakeSocket);
  vi.stubEnv("DEV", false);
  const written = (["debug", "log", "info", "warn"] as const).map((level) =>
    vi.spyOn(console, level).mockImplementation(() => {})
  );
  const socket = await Effect.runPromise(connectSocket("ws://x"));
  FakeSocket.last.onmessage({ data: '(room-members "Asha\'s table #q7z" ("asha-k3j2x1@game.local"))' });
  socket.send({ _tag: "JoinRoom", roomName: "Asha's table #q7z", email: "asha-k3j2x1@game.local" });
  expect(FakeSocket.last.sent).toHaveLength(1);
  for (const spy of written) expect(spy).not.toHaveBeenCalled();
});
