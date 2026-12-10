import type { Signal, SignalReader } from "~/common/signal.d.ts";
import type { DiffuseElement } from "~/common/element.js";
import type {
  Collaboration,
  Facet,
  PlaylistItem,
  Setting,
  Track,
} from "~/definitions/types.d.ts";

export type OutputCollectionState<T> =
  | { state: "loading" }
  | { state: "loaded"; data: T }
  | { state: "error" };

export type OutputElement<Encoding = null> =
  & DiffuseElement
  & OutputManagerDeputy<Encoding>;

export type OutputProblemKind =
  | "auth"
  | "config"
  | "network"
  | "quota"
  | "rate-limit"
  | "server"
  | "other";

/**
 * A user-facing reason an output cannot sync.
 *
 * The local store keeps serving data while a problem is present; the problem
 * tells the UI whether the user has to reconnect or whether it is transient.
 */
export type OutputProblem = {
  kind: OutputProblemKind;
  message: string;
  status?: number;
  code?: string;
};

/** Result of a remote storage read or write. */
export type OutputStorageResult<T> =
  | { ok: true; data: T }
  | { ok: false; problem: OutputProblem };

export type OutputManagerDeputy<Encoding = null> =
  & Omit<OutputManager<Encoding>, "signals">
  & {
    ready: SignalReader<boolean>;
    /**
     * A user-facing reason the output cannot sync, or `null` while it can.
     *
     * Outputs that keep a local store report this when their remote side
     * needs attention (an expired session, a missing key, …). The output
     * configurator keeps the selection and a notification orchestrator
     * surfaces the message.
     */
    problem?: SignalReader<OutputProblem | null>;
  };

export type OutputManager<Encoding = null> = {
  collaborations: {
    collection: SignalReader<
      OutputCollectionState<Encoding extends null ? Collaboration[] : Encoding>
    >;
    reload: () => Promise<void>;
    save: (
      collaborations: Encoding extends null ? Collaboration[] : Encoding,
    ) => Promise<void>;
  };
  facets: {
    collection: SignalReader<
      OutputCollectionState<Encoding extends null ? Facet[] : Encoding>
    >;
    reload: () => Promise<void>;
    save: (
      facets: Encoding extends null ? Facet[] : Encoding,
    ) => Promise<void>;
  };
  playlistItems: {
    collection: SignalReader<
      OutputCollectionState<Encoding extends null ? PlaylistItem[] : Encoding>
    >;
    reload: () => Promise<void>;
    save: (
      playlistItems: Encoding extends null ? PlaylistItem[] : Encoding,
    ) => Promise<void>;
  };
  settings: {
    collection: SignalReader<
      OutputCollectionState<Encoding extends null ? Setting[] : Encoding>
    >;
    reload: () => Promise<void>;
    save: (
      settings: Encoding extends null ? Setting[] : Encoding,
    ) => Promise<void>;
  };
  signals: {
    collaborations: Signal<
      Encoding extends null ? Collaboration[] : Encoding
    >;
    facets: Signal<Encoding extends null ? Facet[] : Encoding>;
    playlistItems: Signal<Encoding extends null ? PlaylistItem[] : Encoding>;
    settings: Signal<Encoding extends null ? Setting[] : Encoding>;
    tracks: Signal<Encoding extends null ? Track[] : Encoding>;
  };
  tracks: {
    collection: SignalReader<
      OutputCollectionState<Encoding extends null ? Track[] : Encoding>
    >;
    reload: () => Promise<void>;
    save: (tracks: Encoding extends null ? Track[] : Encoding) => Promise<void>;
  };
};

export type OutputManagerProperties<Encoding = null> = {
  collaborations?: {
    empty(): Encoding extends null ? Collaboration[] : Encoding;
    get(): Promise<Encoding extends null ? Collaboration[] : Encoding>;
    put(
      collaborations: Encoding extends null ? Collaboration[] : Encoding,
    ): Promise<void>;
  };
  facets: {
    empty(): Encoding extends null ? Facet[] : Encoding;
    get(): Promise<Encoding extends null ? Facet[] : Encoding>;
    put(
      facets: Encoding extends null ? Facet[] : Encoding,
    ): Promise<void>;
  };
  init?: () => Promise<boolean>;
  playlistItems: {
    empty(): Encoding extends null ? PlaylistItem[] : Encoding;
    get(): Promise<Encoding extends null ? PlaylistItem[] : Encoding>;
    put(
      playlistItems: Encoding extends null ? PlaylistItem[] : Encoding,
    ): Promise<void>;
  };
  settings: {
    empty(): Encoding extends null ? Setting[] : Encoding;
    get(): Promise<Encoding extends null ? Setting[] : Encoding>;
    put(
      settings: Encoding extends null ? Setting[] : Encoding,
    ): Promise<void>;
  };
  tracks: {
    empty(): Encoding extends null ? Track[] : Encoding;
    get(): Promise<Encoding extends null ? Track[] : Encoding>;
    put(tracks: Encoding extends null ? Track[] : Encoding): Promise<void>;
  };
};

export type OutputWorkerActions<DataType> = {
  get(args: { name: string }): Promise<DataType>;
  put(args: { data: DataType; name: string }): Promise<void>;
};
