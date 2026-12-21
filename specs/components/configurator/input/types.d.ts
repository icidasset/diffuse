import type {InputActions} from "@specs/components/input/types.d.ts"

export type Actions = InputActions & {
  cache(uris: string[]): Promise<void>
  cacheBlob(blob: Blob): Promise<string>
  copyCachedBlobs(
    pairs: { fromUri: string; toUri: string }[],
  ): Promise<void>
  listCached(): Promise<string[]>
  removeFromCache(uris: string[]): Promise<void>
};
