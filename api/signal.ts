const slots = new Map<string, { sdp: string; at: number }>();

export default {
  async fetch(request: Request) {
    const key = new URL(request.url).searchParams.get("key") ?? "";
    const [code, kind] = key.split(".");
    const now = Date.now();

    if (!/^\d{4}\.(offer|answer)$/.test(key)) {
      return new Response(null, { status: 400 });
    }

    for (const [old, { at }] of slots) {
      if (now - at > 300_000) slots.delete(old);
    }

    if (request.method === "PUT") {
      const sdp = await request.text();

      if (sdp.length > 16_384 || slots.size >= 1_000) {
        return new Response(null, { status: 413 });
      }

      slots.delete(`${code}.${kind === "offer" ? "answer" : "offer"}`);

      slots.set(key, { sdp, at: now });

      return new Response(null, { status: 204 });
    }

    const fresh = () => {
      const held = slots.get(key);

      return held && (kind === "answer" || Date.now() - held.at < 20_000)
        ? held
        : undefined;
    };

    for (let waited = 0; waited < 250 && !fresh(); waited++) {
      await new Promise((resolve) => setTimeout(resolve, 100));
    }

    const slot = fresh();

    return slot
      ? new Response(slot.sdp, { headers: { "Cache-Control": "no-store" } })
      : new Response(null, { status: 404 });
  },
};
