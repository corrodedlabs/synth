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
  // when the server was last heard from (Date.now() milliseconds), any frame at all
  readonly lastHeard: () => number;
}

export class SocketError {
  readonly _tag = "SocketError";
  constructor(readonly message: string) {}
}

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
      socket.onopen = () => resume(Effect.succeed(socket));
      socket.onerror = () =>
        resume(Effect.fail(new SocketError(`could not connect to ${url} — is the game server running?`)));
    });

    let lastHeard = Date.now();
    ws.onerror = null;
    ws.onmessage = (message) => {
      lastHeard = Date.now();
      const event = decodeServerEvent(String(message.data));
      if (event) {
        // only while developing: game messages carry the players' IDs and names
        if (import.meta.env.DEV) console.debug("[ws] ←", event);
        if (!live(event)) Queue.unsafeOffer(events, event);
      }
    };
    ws.onclose = () => {
      Queue.unsafeOffer(events, { _tag: "Disconnected" });
    };

    return {
      events,
      send: (command: ClientCommand) => {
        const frame = encodeCommand(command);
        // connect-user carries the player's key, which is never logged
        if (import.meta.env.DEV) console.debug("[ws] →", command._tag === "ConnectUser" ? "(connect-user …)" : frame);
        ws.send(frame);
      },
      close: () => {
        ws.onclose = null;
        ws.close();
      },
      drop: () => ws.close(),
      sever: () => {
        ws.onclose = null;
        ws.onmessage = null;
        ws.close();
        Queue.unsafeOffer(events, { _tag: "Disconnected" });
      },
      isOpen: () => ws.readyState === WebSocket.OPEN,
      lastHeard: () => lastHeard,
    };
  });
