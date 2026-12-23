import { Effect, Queue } from "effect";
import { ClientCommand, decodeServerEvent, encodeCommand, ServerEvent } from "./protocol";

export interface GameSocket {
  readonly events: Queue.Queue<ServerEvent>;
  readonly send: (command: ClientCommand) => void;
  readonly close: () => void;
  // unlike close(), the Disconnected event still fires — severs the wire
  // the way a backgrounded phone's OS does (used to test that path)
  readonly drop: () => void;
  // gives the connection up as dead at once: Disconnected fires now, without waiting for a close
  // handshake that a dead network never completes
  readonly sever: () => void;
  readonly isOpen: () => boolean;
  // asks the server for a sign of life, and severs the connection when none comes in time
  readonly probe: (waitMs: number) => void;
  // when the server was last heard from (Date.now() milliseconds), any frame at all
  readonly lastHeard: () => number;
}

export class SocketError {
  readonly _tag = "SocketError";
  // refusal: what the server said when it turned the player away, if it was reached at all
  constructor(readonly message: string, readonly refusal: string | null = null) {}
}

// How long a connection attempt may take. A browser can wait minutes on a network that swallows everything.
export const CONNECT_TIMEOUT_MS = 8_000;

const UNREACHABLE = "Can't reach the game. Check your connection and try again.";

// `live` sees an event as soon as it arrives, and returns true if that's all it needs. The rest wait in
// `events`, for the session to present in its own time.
export const connectSocket = (
  url: string,
  live: (event: ServerEvent) => boolean = () => false
): Effect.Effect<GameSocket, SocketError> =>
  Effect.gen(function* () {
    const events = yield* Queue.unbounded<ServerEvent>();

    const ws = yield* Effect.async<WebSocket, SocketError>((resume) => {
      const socket = new WebSocket(url);
      const abandon = () => {
        clearTimeout(timer);
        socket.onopen = socket.onerror = socket.onclose = null;
        socket.close();
      };
      const fail = () => {
        abandon();
        resume(Effect.fail(new SocketError(UNREACHABLE)));
      };
      const timer = setTimeout(fail, CONNECT_TIMEOUT_MS);
      socket.onopen = () => {
        clearTimeout(timer);
        resume(Effect.succeed(socket));
      };
      socket.onerror = fail;
      socket.onclose = fail;
      return Effect.sync(abandon); // given up on before it opened
    });

    let lastHeard = Date.now();
    ws.onerror = null;
    ws.onmessage = (message) => {
      lastHeard = Date.now();
      try {
        const event = decodeServerEvent(String(message.data));
        if (event) {
          // only while developing: game messages carry the players' IDs and names
          if (import.meta.env.DEV) console.debug("[ws] ←", event);
          if (!live(event)) Queue.unsafeOffer(events, event);
        }
      } catch (error) {
        Queue.unsafeOffer(events, { _tag: "Broken", error }); // the session decides what to do about it
      }
    };
    ws.onclose = () => {
      Queue.unsafeOffer(events, { _tag: "Disconnected" });
    };

    const send = (command: ClientCommand) => {
      const frame = encodeCommand(command);
      // connect-user carries the player's key, which is never logged
      if (import.meta.env.DEV) console.debug("[ws] →", command._tag === "ConnectUser" ? "(connect-user …)" : frame);
      ws.send(frame);
    };
    const sever = () => {
      ws.onclose = null;
      ws.onmessage = null;
      ws.close();
      Queue.unsafeOffer(events, { _tag: "Disconnected" });
    };

    return {
      events,
      send,
      close: () => {
        ws.onclose = null;
        ws.onmessage = null;
        ws.close();
      },
      drop: () => ws.close(),
      sever,
      isOpen: () => ws.readyState === WebSocket.OPEN,
      probe: (waitMs: number) => {
        const asked = Date.now();
        send({ _tag: "Ping" });
        setTimeout(() => {
          if (ws.onmessage === null || ws.readyState !== WebSocket.OPEN || lastHeard >= asked) return;
          console.warn("[ws] no answer to a ping: the connection is dead, reconnecting");
          sever();
        }, waitMs);
      },
      lastHeard: () => lastHeard,
    };
  });
