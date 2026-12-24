import { Elm, type JsonValue } from "./Main.elm";
import "./UI/elmcn-dialog";

type Gpu = {
  device: GPUDevice;
  context: GPUCanvasContext;
  format: GPUTextureFormat;
  buffer: GPUBuffer;
  sampler: GPUSampler;
  spectra: WeakMap<AnalyserNode, GPUTexture>;
};

type Mic = {
  stream: MediaStream;
  context: AudioContext;
  analyser: AnalyserNode;
};

type Tab = Mic & {
  video: HTMLVideoElement;
};

type Peer = {
  connection: RTCPeerConnection;
  channel: RTCDataChannel;
  video: HTMLVideoElement;
  wake?: WakeLockSentinel;
};

type Folder = {
  handle: FileSystemDirectoryHandle;
};

declare global {
  interface Window {
    showDirectoryPicker?: (options: {
      id: string;
      mode: "readwrite";
    }) => Promise<FileSystemDirectoryHandle>;
    showSaveFilePicker?: (options: {
      startIn?: FileSystemDirectoryHandle;
      suggestedName: string;
      types: { description: string; accept: Record<string, string[]> }[];
    }) => Promise<FileSystemFileHandle>;
  }

  interface FileSystemHandle {
    queryPermission(options: { mode: "readwrite" }): Promise<PermissionState>;
    requestPermission(options: { mode: "readwrite" }): Promise<PermissionState>;
  }
}

//-- INIT

const {
  ports: {
    interopToElm: { send },
    interopFromElm: { subscribe },
  },
} = Elm.Main.init({
  flags: {
    platform: /Mac|iPhone|iPad/.test(navigator.platform) ? "Mac" : "Other",
  },
});

//-- FILES

let queue: Promise<unknown> = Promise.resolve();

const handles = new Promise<IDBDatabase>((resolve, reject) => {
  const opening = indexedDB.open("subtract", 1);

  opening.onupgradeneeded = () => opening.result.createObjectStore("handles");
  opening.onsuccess = () => resolve(opening.result);
  opening.onerror = () => reject(opening.error);
});

handles.catch(() => {});

//-- PORTS:SUBSCRIBE

subscribe(async (msg) => {
  switch (msg.tag) {
    case "AcquireGpu":
      try {
        const adapter = await navigator.gpu.requestAdapter();

        if (!adapter) {
          return send({
            tag: "AcquireGpuErr",
            error: "No GPU adapter available.",
          });
        }

        const device = await adapter.requestDevice();
        const canvas = document.getElementById(msg.data.canvas);

        if (!canvas || !(canvas instanceof HTMLCanvasElement)) {
          return send({ tag: "AcquireGpuErr", error: "No canvas available." });
        }

        const context = canvas.getContext("webgpu");

        if (!context) {
          return send({ tag: "AcquireGpuErr", error: "No WebGPU context." });
        }

        const format = navigator.gpu.getPreferredCanvasFormat();

        context.configure({ device, format });

        const buffer = device.createBuffer({
          size: 256,
          usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST,
        });

        const gpu: Gpu = {
          device,
          context,
          format,
          buffer,
          sampler: device.createSampler({
            magFilter: "linear",
            minFilter: "linear",
          }),
          spectra: new WeakMap(),
        };

        device.lost.then(({ message: error }) =>
          send({ tag: "GpuLost", error }),
        );

        return send({ tag: "AcquireGpuOk", gpu: gpu as unknown as JsonValue });
      } catch (error) {
        return send({ tag: "AcquireGpuErr", error: String(error) });
      }

    case "CompileShader": {
      const { device, format } = msg.data.gpu as unknown as Gpu;

      device.pushErrorScope("validation");

      const entries = device.createBindGroupLayout({
        entries: [
          {
            binding: 0,
            visibility: GPUShaderStage.VERTEX | GPUShaderStage.FRAGMENT,
            buffer: {},
          },
          ...msg.data.cams.map((binding) => ({
            binding,
            visibility: GPUShaderStage.FRAGMENT,
            externalTexture: {},
          })),
          ...msg.data.spectra.map((binding) => ({
            binding,
            visibility: GPUShaderStage.FRAGMENT,
            texture: {},
          })),
          ...msg.data.samplers.map((binding) => ({
            binding,
            visibility: GPUShaderStage.FRAGMENT,
            sampler: {},
          })),
        ],
      });
      const module = device.createShaderModule({ code: msg.data.code });
      const pipeline = device.createRenderPipeline({
        layout: device.createPipelineLayout({ bindGroupLayouts: [entries] }),
        vertex: { module },
        fragment: { module, targets: [{ format }] },
      });

      const error = await device.popErrorScope();

      if (error) {
        const { messages } = await module.getCompilationInfo();

        return send({
          tag: "CompileShaderErr",
          code: msg.data.code,
          error: error.message,
          faults: messages
            .filter(({ type, lineNum }) => type === "error" && lineNum > 0)
            .map(({ lineNum, offset, length }) => ({
              line: lineNum,
              start: offset,
              end: offset + length,
            })),
        });
      }

      return send({
        tag: "CompileShaderOk",
        pipeline: pipeline as unknown as JsonValue,
        code: msg.data.code,
      });
    }

    case "Draw": {
      const { device, context, buffer, sampler, spectra } = msg.data
        .gpu as unknown as Gpu;
      const pipeline = msg.data.pipeline as unknown as GPURenderPipeline;
      const data = new DataView(new ArrayBuffer(buffer.size));

      if (
        msg.data.peers.some(
          ({ peer }) => (peer as unknown as Peer).video.readyState < 2,
        )
      ) {
        return msg.data.capture
          ? send({ tag: "CaptureErr", error: "Nothing to draw yet." })
          : undefined;
      }

      for (const { offset, scalar, values } of msg.data.uniforms) {
        values.forEach((value, index) => {
          switch (scalar) {
            case "F32":
              return data.setFloat32(offset + index * 4, value, true);
            case "I32":
              return data.setInt32(offset + index * 4, value, true);
            case "U32":
              return data.setUint32(offset + index * 4, value, true);
          }
        });
      }

      for (const { offset, audio } of msg.data.volumes) {
        const { analyser } = audio as unknown as Mic;
        const wave = new Uint8Array(analyser.fftSize);

        analyser.getByteTimeDomainData(wave);
        data.setFloat32(
          offset,
          Math.sqrt(
            wave.reduce((sum, sample) => sum + ((sample - 128) / 128) ** 2, 0) /
              wave.length,
          ),
          true,
        );
      }

      for (const { offset, audio } of msg.data.bands) {
        const { analyser, context } = audio as unknown as Mic;
        const bins = new Uint8Array(analyser.frequencyBinCount);
        const edges = [0, 250, 4000, 16000].map((hertz) =>
          Math.round((hertz / (context.sampleRate / 2)) * bins.length),
        );

        analyser.getByteFrequencyData(bins);

        for (let band = 0; band < 3; band++) {
          const slice = bins.subarray(edges[band], edges[band + 1]);

          data.setFloat32(
            offset + band * 4,
            slice.reduce((sum, bin) => sum + bin, 0) / slice.length / 255,
            true,
          );
        }
      }

      device.queue.writeBuffer(buffer, 0, data);

      const heard = msg.data.spectra.map(({ binding, audio }) => {
        const { analyser } = audio as unknown as Mic;
        const bins = new Uint8Array(analyser.frequencyBinCount);
        const texture =
          spectra.get(analyser) ??
          device.createTexture({
            size: [bins.length, 1],
            format: "r8unorm",
            usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST,
          });

        spectra.set(analyser, texture);
        analyser.getByteFrequencyData(bins);
        device.queue.writeTexture({ texture }, bins, {}, [bins.length, 1]);

        return { binding, resource: texture.createView() };
      });

      const encoder = device.createCommandEncoder();
      const pass = encoder.beginRenderPass({
        colorAttachments: [
          {
            view: context.getCurrentTexture().createView(),
            loadOp: "clear",
            storeOp: "store",
          },
        ],
      });

      pass.setPipeline(pipeline);
      pass.setBindGroup(
        0,
        device.createBindGroup({
          layout: pipeline.getBindGroupLayout(0),
          entries: [
            { binding: 0, resource: { buffer } },
            ...msg.data.cams.map(({ binding, cam }) => ({
              binding,
              resource: device.importExternalTexture({
                source: cam as unknown as HTMLVideoElement,
              }),
            })),
            ...msg.data.tabs.map(({ binding, tab }) => ({
              binding,
              resource: device.importExternalTexture({
                source: (tab as unknown as Tab).video,
              }),
            })),
            ...msg.data.peers.map(({ binding, peer }) => ({
              binding,
              resource: device.importExternalTexture({
                source: (peer as unknown as Peer).video,
              }),
            })),
            ...heard,
            ...msg.data.samplers.map((binding) => ({
              binding,
              resource: sampler,
            })),
          ],
        }),
      );
      pass.draw(3);
      pass.end();

      device.queue.submit([encoder.finish()]);

      if (!msg.data.capture) {
        return;
      }

      try {
        const { canvas } = context;
        const scale = Math.min(1, 1024 / Math.max(canvas.width, canvas.height));
        const picture = document.createElement("canvas");
        const flat = picture.getContext("2d");

        if (!flat) {
          return send({ tag: "CaptureErr", error: "No 2D context." });
        }

        picture.width = Math.round(canvas.width * scale);
        picture.height = Math.round(canvas.height * scale);
        flat.drawImage(canvas, 0, 0, picture.width, picture.height);

        return send({
          tag: "CaptureOk",
          image: picture.toDataURL("image/jpeg"),
        });
      } catch (error) {
        return send({ tag: "CaptureErr", error: String(error) });
      }
    }

    case "ListDevices": {
      const { kind, order } = msg.data;
      const input = kind === "Cam" ? "videoinput" : "audioinput";

      try {
        const named = (await navigator.mediaDevices.enumerateDevices()).some(
          (device) => device.kind === input && device.label,
        );

        if (!named) {
          const probe = await navigator.mediaDevices.getUserMedia(
            kind === "Cam" ? { video: true } : { audio: true },
          );

          probe.getTracks().forEach((track) => track.stop());
        }

        return send({
          tag: "ListDevicesOk",
          kind,
          order,
          devices: (await navigator.mediaDevices.enumerateDevices())
            .filter((device) => device.kind === input && device.deviceId)
            .map(({ deviceId, label }) => ({ id: deviceId, label })),
        });
      } catch (error) {
        return send({ tag: "ListDevicesErr", kind, error: String(error) });
      }
    }

    case "AcquireCam": {
      const { device } = msg.data;

      try {
        const video = document.createElement("video");
        const stream = await navigator.mediaDevices.getUserMedia({
          video: { deviceId: { exact: device } },
        });

        video.muted = true;
        video.playsInline = true;
        video.srcObject = stream;

        await video.play();

        stream
          .getTracks()
          .forEach((track) =>
            track.addEventListener("ended", () =>
              send({ tag: "CamLost", device }),
            ),
          );

        return send({
          tag: "AcquireCamOk",
          device,
          cam: video as unknown as JsonValue,
        });
      } catch (error) {
        return send({ tag: "AcquireCamErr", device, error: String(error) });
      }
    }

    case "ReleaseCam": {
      const { srcObject } = msg.data.cam as unknown as HTMLVideoElement;

      if (srcObject instanceof MediaStream) {
        srcObject.getTracks().forEach((track) => track.stop());
      }

      return;
    }

    case "AcquireMic": {
      const { device } = msg.data;

      try {
        const stream = await navigator.mediaDevices.getUserMedia({
          audio: { deviceId: { exact: device } },
        });
        const context = new AudioContext();
        const analyser = context.createAnalyser();

        context.createMediaStreamSource(stream).connect(analyser);

        stream
          .getTracks()
          .forEach((track) =>
            track.addEventListener("ended", () =>
              send({ tag: "MicLost", device }),
            ),
          );

        const mic: Mic = {
          stream,
          context,
          analyser,
        };

        return send({
          tag: "AcquireMicOk",
          device,
          mic: mic as unknown as JsonValue,
        });
      } catch (error) {
        return send({ tag: "AcquireMicErr", device, error: String(error) });
      }
    }

    case "ReleaseMic": {
      const { stream, context } = msg.data.mic as unknown as Mic;

      stream.getTracks().forEach((track) => track.stop());

      return void context.close();
    }

    case "AcquireTab":
      try {
        const stream = await navigator.mediaDevices.getDisplayMedia({
          video: { displaySurface: "browser" },
          audio: true,
        });
        const context = new AudioContext();
        const analyser = context.createAnalyser();
        const video = document.createElement("video");
        const audio = stream.getAudioTracks().length > 0;

        if (audio) context.createMediaStreamSource(stream).connect(analyser);

        video.muted = true;
        video.playsInline = true;
        video.srcObject = stream;

        await video.play();

        stream
          .getVideoTracks()
          .forEach((track) =>
            track.addEventListener("ended", () => send({ tag: "TabLost" })),
          );

        const tab: Tab = {
          stream,
          context,
          analyser,
          video,
        };

        return send({
          tag: "AcquireTabOk",
          tab: tab as unknown as JsonValue,
          audio,
        });
      } catch (error) {
        return send({ tag: "AcquireTabErr", error: String(error) });
      }

    case "ReleaseTab": {
      const { stream, context } = msg.data.tab as unknown as Tab;

      stream.getTracks().forEach((track) => track.stop());

      return void context.close();
    }

    case "ReadLocalStorage": {
      const { key } = msg.data;

      try {
        return send({
          tag: "ReadLocalStorageOk",
          key,
          value: localStorage.getItem(key),
        });
      } catch (error) {
        return send({ tag: "ReadLocalStorageErr", key, error: String(error) });
      }
    }

    case "WriteLocalStorage": {
      const { key, value } = msg.data;

      try {
        if (value === null) localStorage.removeItem(key);
        else localStorage.setItem(key, value);

        return send({ tag: "WriteLocalStorageOk", key });
      } catch (error) {
        return send({ tag: "WriteLocalStorageErr", key, error: String(error) });
      }
    }

    case "Copy":
      try {
        await navigator.clipboard.writeText(msg.data.text);

        return send({ tag: "CopyOk" });
      } catch (error) {
        return send({ tag: "CopyErr", error: String(error) });
      }

    case "ReplaceText": {
      const { id, from, to, text, start, end } = msg.data;
      const field = document.getElementById(id);

      if (!(field instanceof HTMLTextAreaElement)) {
        return send({ tag: "ReplaceTextErr", error: "No text field." });
      }

      const closing = document.querySelector(
        "elmcn-dialog:not([open]) dialog:modal",
      );

      if (closing) {
        await new Promise((resolve) =>
          closing.addEventListener("close", resolve, { once: true }),
        );
      }

      field.focus();
      field.setSelectionRange(from, to);
      field.dataset.replacing = "";

      const wanted = field.value.slice(0, from) + text + field.value.slice(to);

      // PERF: insertText takes a millisecond a line, insertHTML takes them all at once.
      if (
        text.includes("\n") &&
        document.execCommand(
          "insertHTML",
          false,
          text
            .replaceAll("&", "&amp;")
            .replaceAll("<", "&lt;")
            .replaceAll(">", "&gt;"),
        ) &&
        field.value !== wanted
      ) {
        document.execCommand("undo");
        field.setSelectionRange(from, to);
      }

      const refused =
        field.value !== wanted
          ? !document.execCommand(text ? "insertText" : "delete", false, text)
          : false;

      delete field.dataset.replacing;

      if (refused) {
        return send({ tag: "ReplaceTextErr", error: "Edit refused." });
      }

      field.setSelectionRange(start, end);

      return send({ tag: "ReplaceTextOk" });
    }

    case "AcquireRemote": {
      const { code, role } = msg.data;
      const connection = new RTCPeerConnection();
      const video = document.createElement("video");

      video.muted = true;
      video.playsInline = true;

      try {
        const opening = new Promise<RTCDataChannel>((resolve, reject) => {
          const wire = (channel: RTCDataChannel) =>
            channel.readyState === "open"
              ? resolve(channel)
              : (channel.onopen = () => resolve(channel));

          if (role === "Host") {
            wire(connection.createDataChannel("remote"));
            connection.addTransceiver("video", { direction: "recvonly" });
            connection.ontrack = ({ track }) => {
              video.srcObject = new MediaStream([track]);
              video.play().catch(() => {});
            };
          } else {
            connection.ondatachannel = ({ channel }) => wire(channel);
          }

          connection.onconnectionstatechange = () =>
            connection.connectionState === "failed" &&
            reject("The devices could not reach each other.");
        });

        opening.catch(() => {});

        if (role === "Guest") {
          const offered = await fetch(`/api/signal?key=${code}.offer`, {
            cache: "no-store",
          });

          if (!offered.ok) {
            throw offered.status === 404
              ? "No remote is waiting with that code."
              : `Signaling failed with ${offered.status}.`;
          }

          await connection.setRemoteDescription({
            type: "offer",
            sdp: await offered.text(),
          });

          connection
            .getTransceivers()
            .forEach((transceiver) => (transceiver.direction = "sendonly"));
        }

        await connection.setLocalDescription();
        await new Promise<void>((resolve) => {
          if (connection.iceGatheringState === "complete") return resolve();

          connection.onicegatheringstatechange = () =>
            connection.iceGatheringState === "complete" && resolve();
        });

        const told = await fetch(
          `/api/signal?key=${code}.${role === "Host" ? "offer" : "answer"}`,
          { method: "PUT", body: connection.localDescription?.sdp },
        );

        if (!told.ok) throw `Signaling failed with ${told.status}.`;

        if (role === "Host") {
          const answered = await fetch(`/api/signal?key=${code}.answer`, {
            cache: "no-store",
          });

          if (!answered.ok) {
            throw answered.status === 404
              ? "No remote opened the code."
              : `Signaling failed with ${answered.status}.`;
          }

          await connection.setRemoteDescription({
            type: "answer",
            sdp: await answered.text(),
          });
        }

        const channel = await opening;
        const peer: Peer = { connection, channel, video };
        let heard = Date.now();

        const lost = () => {
          clearInterval(pulse);
          channel.onclose = null;
          send({ tag: "RemoteLost", code });
        };

        const pulse = setInterval(() => {
          if (!channel.onclose) return clearInterval(pulse);

          if (channel.readyState !== "open" || Date.now() - heard > 5000) {
            return lost();
          }

          channel.send("");

          if (
            role === "Guest" &&
            document.visibilityState === "visible" &&
            peer.wake?.released !== false
          ) {
            navigator.wakeLock?.request("screen").then(
              (wake) => {
                if (!channel.onclose) return wake.release();

                peer.wake = wake;
              },
              () => {},
            );
          }
        }, 1000);

        channel.onmessage = ({ data }) => {
          heard = Date.now();

          if (data) send({ tag: "RemoteReceived", text: String(data) });
        };
        channel.onclose = lost;
        connection.onconnectionstatechange = () =>
          connection.connectionState === "failed" && channel.close();

        return send({
          tag: "AcquireRemoteOk",
          code,
          peer: peer as unknown as JsonValue,
        });
      } catch (error) {
        connection.close();

        return send({ tag: "AcquireRemoteErr", code, error: String(error) });
      }
    }

    case "SendRemote": {
      const { channel } = msg.data.peer as unknown as Peer;

      if (channel.readyState === "open") channel.send(msg.data.text);

      return;
    }

    case "ReleaseRemote": {
      const { connection, channel, wake } = msg.data.peer as unknown as Peer;

      channel.onclose = null;
      wake?.release();
      connection.getSenders().forEach(({ track }) => track?.stop());

      return connection.close();
    }

    case "AcquireRemoteCam": {
      const { connection } = msg.data.peer as unknown as Peer;

      try {
        if (!navigator.mediaDevices) throw "The camera needs HTTPS.";

        const stream = await navigator.mediaDevices.getUserMedia({
          video: { facingMode: "environment" },
        });

        try {
          await connection.getSenders()[0].replaceTrack(stream.getTracks()[0]);
        } catch (error) {
          stream.getTracks().forEach((track) => track.stop());

          throw error;
        }

        return send({ tag: "AcquireRemoteCamOk" });
      } catch (error) {
        return send({ tag: "AcquireRemoteCamErr", error: String(error) });
      }
    }

    case "ReleaseRemoteCam": {
      const [sender] = (
        msg.data.peer as unknown as Peer
      ).connection.getSenders();

      sender.track?.stop();

      return void sender.replaceTrack(null).catch(() => {});
    }

    case "AcquireFolder":
      try {
        if (!window.showDirectoryPicker) {
          throw "This browser cannot open folders.";
        }

        const handle = await window.showDirectoryPicker({
          id: "shaders",
          mode: "readwrite",
        });
        const folder: Folder = { handle };

        // NOTE: a folder that can't be remembered is still opened.
        handles
          .then((db) =>
            db
              .transaction("handles", "readwrite")
              .objectStore("handles")
              .put(handle, "folder"),
          )
          .catch(() => {});

        return send({
          tag: "AcquireFolderOk",
          folder: folder as unknown as JsonValue,
          name: handle.name,
        });
      } catch (error) {
        return send({
          tag: "AcquireFolderErr",
          cause:
            error instanceof DOMException && error.name === "AbortError"
              ? { tag: "Cancelled" }
              : { tag: "PickerFailed", error: String(error) },
        });
      }

    case "RecallFolder":
      try {
        const db = await handles;
        const handle = await new Promise<FileSystemDirectoryHandle | undefined>(
          (resolve, reject) => {
            const reading = db
              .transaction("handles")
              .objectStore("handles")
              .get("folder");

            reading.onsuccess = () => resolve(reading.result);
            reading.onerror = () => reject(reading.error);
          },
        );

        if (!handle) {
          return send({ tag: "RecallFolderErr", cause: { tag: "Forgotten" } });
        }

        const folder: Folder = { handle };

        return send({
          tag: "RecallFolderOk",
          folder: folder as unknown as JsonValue,
          name: handle.name,
        });
      } catch (error) {
        return send({
          tag: "RecallFolderErr",
          cause: { tag: "RecallFailed", error: String(error) },
        });
      }

    // A remembered folder has to be allowed again, which only a click can ask for.
    case "ListFolder": {
      const { handle } = msg.data.folder as unknown as Folder;
      const { name } = msg.data;

      try {
        if (
          (await handle.queryPermission({ mode: "readwrite" })) !== "granted" &&
          (await handle
            .requestPermission({ mode: "readwrite" })
            .catch(() => "denied")) !== "granted"
        ) {
          return send({ tag: "ListFolderErr", name, cause: { tag: "Denied" } });
        }

        const files: string[] = [];
        const folders: [string, FileSystemDirectoryHandle][] = [["", handle]];

        for (const [path, folder] of folders) {
          for await (const entry of folder.values()) {
            if (entry.kind === "directory" && !entry.name.startsWith(".")) {
              folders.push([`${path}${entry.name}/`, entry]);
            } else if (entry.kind === "file" && entry.name.endsWith(".wgsl")) {
              files.push(path + entry.name);
            }
          }
        }

        return send({ tag: "ListFolderOk", name, files: files.sort() });
      } catch (error) {
        return send({
          tag: "ListFolderErr",
          name,
          cause: { tag: "AccessFailed", error: String(error) },
        });
      }
    }

    // The queue keeps reads and writes in the order Elm asked for them.
    case "ReadFile": {
      const { handle } = msg.data.folder as unknown as Folder;
      const { name } = msg.data;
      const reading = queue.then(async () => {
        const path = name.split("/");
        let parent = handle;

        for (const part of path.slice(0, -1)) {
          parent = await parent.getDirectoryHandle(part);
        }

        const file = await parent.getFileHandle(path[path.length - 1]);

        return { file, text: await (await file.getFile()).text() };
      });

      queue = reading.catch(() => {});

      try {
        const { file, text } = await reading;

        // NOTE: a file that can't be remembered is still opened.
        handles
          .then((db) =>
            db
              .transaction("handles", "readwrite")
              .objectStore("handles")
              .put({ handle: file, name }, "file"),
          )
          .catch(() => {});

        return send({
          tag: "ReadFileOk",
          file: file as unknown as JsonValue,
          name,
          text,
        });
      } catch (error) {
        return send({ tag: "ReadFileErr", name, error: String(error) });
      }
    }

    case "WriteFile": {
      const file = msg.data.file as unknown as FileSystemFileHandle;
      const { name, text } = msg.data;
      const writing = queue.then(async () => {
        const writable = await file.createWritable();

        await writable.write(text);
        await writable.close();
      });

      queue = writing.catch(() => {});

      try {
        await writing;

        return send({ tag: "WriteFileOk", name });
      } catch (error) {
        return send({ tag: "WriteFileErr", name, error: String(error) });
      }
    }

    case "SaveFile": {
      const folder = msg.data.folder as unknown as Folder | null;

      try {
        if (!window.showSaveFilePicker) {
          throw "This browser cannot save files.";
        }

        const file = await window.showSaveFilePicker({
          startIn: folder?.handle,
          suggestedName: msg.data.name,
          types: [
            { description: "WGSL shader", accept: { "text/plain": [".wgsl"] } },
          ],
        });
        const writable = await file.createWritable();

        await writable.write(msg.data.text);
        await writable.close();

        const path = await folder?.handle.resolve(file);
        const name = path ? path.join("/") : file.name;

        // NOTE: a file that can't be remembered is still saved.
        handles
          .then((db) =>
            db
              .transaction("handles", "readwrite")
              .objectStore("handles")
              .put({ handle: file, name }, "file"),
          )
          .catch(() => {});

        return send({
          tag: "SaveFileOk",
          file: file as unknown as JsonValue,
          name,
          inside: Boolean(path),
        });
      } catch (error) {
        return send({
          tag: "SaveFileErr",
          cause:
            error instanceof DOMException && error.name === "AbortError"
              ? { tag: "Cancelled" }
              : { tag: "PickerFailed", error: String(error) },
        });
      }
    }

    // A remembered file has to be allowed again, which only a click can ask for.
    case "RecallFile": {
      let name: string | null = null;

      try {
        const db = await handles;
        const kept = await new Promise<
          { handle: FileSystemFileHandle; name: string } | undefined
        >((resolve, reject) => {
          const reading = db
            .transaction("handles")
            .objectStore("handles")
            .get("file");

          reading.onsuccess = () => resolve(reading.result);
          reading.onerror = () => reject(reading.error);
        });

        if (!kept) {
          return send({ tag: "RecallFileErr", cause: { tag: "Unremembered" } });
        }

        name = kept.name;

        if (
          (await kept.handle.queryPermission({ mode: "readwrite" })) !==
            "granted" &&
          (await kept.handle
            .requestPermission({ mode: "readwrite" })
            .catch(() => "denied")) !== "granted"
        ) {
          return send({
            tag: "RecallFileErr",
            cause: { tag: "Ungranted", name },
          });
        }

        return send({
          tag: "RecallFileOk",
          file: kept.handle as unknown as JsonValue,
          name,
          text: await (await kept.handle.getFile()).text(),
        });
      } catch (error) {
        return send({
          tag: "RecallFileErr",
          cause:
            name === null
              ? { tag: "ReopenFailed", error: String(error) }
              : { tag: "Unreadable", name, error: String(error) },
        });
      }
    }

    case "ReleaseFile":
      return void handles
        .then((db) =>
          db
            .transaction("handles", "readwrite")
            .objectStore("handles")
            .delete("file"),
        )
        .catch(() => {});
  }
});
