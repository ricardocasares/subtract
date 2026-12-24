export type JsonObject = { [Key in string]?: JsonValue };
export type JsonArray = JsonValue[];

/**
Matches any valid JSON value.
Source: https://github.com/sindresorhus/type-fest/blob/master/source/basic.d.ts
*/
export type JsonValue =
  string | number | boolean | null | JsonObject | JsonArray;

export interface ElmApp {
  ports: {
    interopFromElm: PortFromElm<FromElm>;
    interopToElm: PortToElm<ToElm>;
    [key: string]: UnknownPort;
  };
}

export type FromElm =
  | { tag: "ReleaseFile" }
  | { tag: "RecallFile" }
  | {
      data: { folder: JsonValue | null; name: string; text: string };
      tag: "SaveFile";
    }
  | { data: { file: JsonValue; name: string; text: string }; tag: "WriteFile" }
  | { data: { folder: JsonValue; name: string }; tag: "ReadFile" }
  | { data: { folder: JsonValue; name: string }; tag: "ListFolder" }
  | { tag: "RecallFolder" }
  | { tag: "AcquireFolder" }
  | { data: { peer: JsonValue }; tag: "ReleaseRemoteCam" }
  | { data: { peer: JsonValue }; tag: "AcquireRemoteCam" }
  | { data: { peer: JsonValue }; tag: "ReleaseRemote" }
  | { data: { peer: JsonValue; text: string }; tag: "SendRemote" }
  | { data: { code: string; role: "Guest" | "Host" }; tag: "AcquireRemote" }
  | {
      data: {
        end: number;
        from: number;
        id: string;
        start: number;
        text: string;
        to: number;
      };
      tag: "ReplaceText";
    }
  | { data: { text: string }; tag: "Copy" }
  | { data: { key: string; value: string | null }; tag: "WriteLocalStorage" }
  | { data: { key: string }; tag: "ReadLocalStorage" }
  | { data: { tab: JsonValue }; tag: "ReleaseTab" }
  | { tag: "AcquireTab" }
  | { data: { mic: JsonValue }; tag: "ReleaseMic" }
  | { data: { device: string }; tag: "AcquireMic" }
  | { data: { cam: JsonValue }; tag: "ReleaseCam" }
  | { data: { device: string }; tag: "AcquireCam" }
  | {
      data: { kind: "Mic" | "Cam"; order: "Previous" | "Next" };
      tag: "ListDevices";
    }
  | {
      data: {
        bands: { audio: JsonValue; offset: number }[];
        cams: { binding: number; cam: JsonValue }[];
        capture: boolean;
        gpu: JsonValue;
        peers: { binding: number; peer: JsonValue }[];
        pipeline: JsonValue;
        samplers: number[];
        spectra: { audio: JsonValue; binding: number }[];
        tabs: { binding: number; tab: JsonValue }[];
        uniforms: {
          offset: number;
          scalar: "U32" | "I32" | "F32";
          values: number[];
        }[];
        volumes: { audio: JsonValue; offset: number }[];
      };
      tag: "Draw";
    }
  | {
      data: {
        cams: number[];
        code: string;
        gpu: JsonValue;
        samplers: number[];
        spectra: number[];
      };
      tag: "CompileShader";
    }
  | { data: { canvas: string }; tag: "AcquireGpu" };

export type ToElm =
  | { gpu: JsonValue; tag: "AcquireGpuOk" }
  | { error: string; tag: "AcquireGpuErr" }
  | { code: string; pipeline: JsonValue; tag: "CompileShaderOk" }
  | {
      code: string;
      error: string;
      faults: { end: number; line: number; start: number }[];
      tag: "CompileShaderErr";
    }
  | { error: string; tag: "GpuLost" }
  | { image: string; tag: "CaptureOk" }
  | { error: string; tag: "CaptureErr" }
  | {
      devices: { id: string; label: string }[];
      kind: "Cam" | "Mic";
      order: "Next" | "Previous";
      tag: "ListDevicesOk";
    }
  | { error: string; kind: "Cam" | "Mic"; tag: "ListDevicesErr" }
  | { cam: JsonValue; device: string; tag: "AcquireCamOk" }
  | { device: string; error: string; tag: "AcquireCamErr" }
  | { device: string; tag: "CamLost" }
  | { device: string; mic: JsonValue; tag: "AcquireMicOk" }
  | { device: string; error: string; tag: "AcquireMicErr" }
  | { device: string; tag: "MicLost" }
  | { audio: boolean; tab: JsonValue; tag: "AcquireTabOk" }
  | { error: string; tag: "AcquireTabErr" }
  | { tag: "TabLost" }
  | { key: string; tag: "ReadLocalStorageOk"; value: string | null }
  | { error: string; key: string; tag: "ReadLocalStorageErr" }
  | { key: string; tag: "WriteLocalStorageOk" }
  | { error: string; key: string; tag: "WriteLocalStorageErr" }
  | { tag: "CopyOk" }
  | { error: string; tag: "CopyErr" }
  | { tag: "ReplaceTextOk" }
  | { error: string; tag: "ReplaceTextErr" }
  | { code: string; peer: JsonValue; tag: "AcquireRemoteOk" }
  | { code: string; error: string; tag: "AcquireRemoteErr" }
  | { tag: "RemoteReceived"; text: string }
  | { code: string; tag: "RemoteLost" }
  | { tag: "AcquireRemoteCamOk" }
  | { error: string; tag: "AcquireRemoteCamErr" }
  | { folder: JsonValue; name: string; tag: "AcquireFolderOk" }
  | {
      cause: { tag: "Cancelled" } | { error: string; tag: "PickerFailed" };
      tag: "AcquireFolderErr";
    }
  | { folder: JsonValue; name: string; tag: "RecallFolderOk" }
  | {
      cause: { tag: "Forgotten" } | { error: string; tag: "RecallFailed" };
      tag: "RecallFolderErr";
    }
  | { files: string[]; name: string; tag: "ListFolderOk" }
  | {
      cause: { tag: "Denied" } | { error: string; tag: "AccessFailed" };
      name: string;
      tag: "ListFolderErr";
    }
  | { file: JsonValue; name: string; tag: "ReadFileOk"; text: string }
  | { error: string; name: string; tag: "ReadFileErr" }
  | { name: string; tag: "WriteFileOk" }
  | { error: string; name: string; tag: "WriteFileErr" }
  | { file: JsonValue; inside: boolean; name: string; tag: "SaveFileOk" }
  | {
      cause: { tag: "Cancelled" } | { error: string; tag: "PickerFailed" };
      tag: "SaveFileErr";
    }
  | { file: JsonValue; name: string; tag: "RecallFileOk"; text: string }
  | {
      cause:
        | { tag: "Unremembered" }
        | { name: string; tag: "Ungranted" }
        | { error: string; name: string; tag: "Unreadable" }
        | { error: string; tag: "ReopenFailed" };
      tag: "RecallFileErr";
    };

export type Flags = { platform: "Mac" | "Other" };

export namespace Main {
  function init(options: { node?: HTMLElement | null; flags: Flags }): ElmApp;
}

export as namespace Elm;

export { Elm };

export type UnknownPort = PortFromElm<unknown> | PortToElm<unknown> | undefined;

export type PortFromElm<Data> = {
  subscribe(callback: (fromElm: Data) => void): void;
  unsubscribe(callback: (fromElm: Data) => void): void;
};

export type PortToElm<Data> = { send(data: Data): void };
