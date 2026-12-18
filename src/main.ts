import { Elm, type JsonValue } from "./Main.elm";

type Gpu = {
  device: GPUDevice;
  context: GPUCanvasContext;
  format: GPUTextureFormat;
  layout: GPUPipelineLayout;
  buffer: GPUBuffer;
  group: GPUBindGroup;
};

//-- INIT

const {
  ports: {
    interopToElm: { send },
    interopFromElm: { subscribe },
  },
} = Elm.Main.init({
  node: document.getElementById("app"),
  flags: null,
});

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

        const entries = device.createBindGroupLayout({
          entries: [
            {
              binding: 0,
              visibility: GPUShaderStage.VERTEX | GPUShaderStage.FRAGMENT,
              buffer: {},
            },
          ],
        });

        const buffer = device.createBuffer({
          size: 256,
          usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST,
        });

        const gpu: Gpu = {
          device,
          context,
          format,
          layout: device.createPipelineLayout({ bindGroupLayouts: [entries] }),
          buffer,
          group: device.createBindGroup({
            layout: entries,
            entries: [{ binding: 0, resource: { buffer } }],
          }),
        };

        device.lost.then(({ message: error }) =>
          send({ tag: "GpuLost", error }),
        );

        return send({ tag: "AcquireGpuOk", gpu: gpu as unknown as JsonValue });
      } catch (error) {
        return send({ tag: "AcquireGpuErr", error: String(error) });
      }

    case "CompileShader": {
      const { device, format, layout } = msg.data.gpu as unknown as Gpu;

      device.pushErrorScope("validation");

      const module = device.createShaderModule({ code: msg.data.code });
      const pipeline = device.createRenderPipeline({
        layout,
        vertex: { module },
        fragment: { module, targets: [{ format }] },
      });

      const error = await device.popErrorScope();

      if (error) {
        return send({ tag: "CompileShaderErr", error: error.message });
      }

      return send({
        tag: "CompileShaderOk",
        pipeline: pipeline as unknown as JsonValue,
        code: msg.data.code,
      });
    }

    case "Draw": {
      const { device, context, buffer, group } = msg.data.gpu as unknown as Gpu;
      const data = new DataView(new ArrayBuffer(buffer.size));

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

      device.queue.writeBuffer(buffer, 0, data);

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

      pass.setPipeline(msg.data.pipeline as unknown as GPURenderPipeline);
      pass.setBindGroup(0, group);
      pass.draw(3);
      pass.end();

      return device.queue.submit([encoder.finish()]);
    }
  }
});
