import elm from "vite-plugin-elm";
import css from "@tailwindcss/vite";
import { defineConfig } from "vite";

export default defineConfig({
  plugins: [css(), elm()],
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
