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

      if (kind === "offer") slots.delete(`${code}.answer`);

      slots.set(key, { sdp, at: now });

      return new Response(null, { status: 204 });
    }

    const slot = slots.get(key);

    return slot
      ? new Response(slot.sdp, { headers: { "Cache-Control": "no-store" } })
      : new Response(null, { status: 404 });
  },
};
