import elm from "vite-plugin-elm";
import css from "@tailwindcss/vite";
import { defineConfig } from "vite";
import signal from "./api/signal";

export default defineConfig({
  plugins: [
    css(),
    elm(),
    {
      name: "signal",
      configureServer: ({ middlewares }) =>
        void middlewares.use("/api/signal", async (req, res) => {
          const chunks: Buffer[] = [];

          for await (const chunk of req) chunks.push(chunk);

          const response = await signal.fetch(
            new Request(`http://localhost${req.originalUrl}`, {
              method: req.method,
              body: req.method === "PUT" ? Buffer.concat(chunks) : undefined,
            }),
          );

          res.statusCode = response.status;
          res.end(await response.text());
        }),
    },
  ],
  server: {
    // Signing in to ChatGPT and asking Codex go through here: chatgpt.com doesn't let other origins call it.
    proxy: {
      "/openai/auth": {
        target: "https://auth.openai.com",
        changeOrigin: true,
        rewrite: (path) => path.replace(/^\/openai\/auth/, ""),
      },
      "/openai/chatgpt": {
        target: "https://chatgpt.com/backend-api",
        changeOrigin: true,
        rewrite: (path) => path.replace(/^\/openai\/chatgpt/, ""),
      },
    },
  },
});
