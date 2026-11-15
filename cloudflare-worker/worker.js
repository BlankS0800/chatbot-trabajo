// Cloudflare Worker Proxy para Gemini API (uso seguro desde GitHub Pages)
// Configura en Cloudflare -> Settings -> Variables and Secrets:
//   GEMINI_API_KEY (Secret)
//   GEMINI_MODEL   (Opcional, ej. "gemini-2.5-flash" o "gemini-3.5-flash-lite")

const ALLOWED_ORIGINS = [
  "https://blanks0800.github.io",
  "http://127.0.0.1:3838",
  "http://localhost:3838"
];

function corsHeaders(origin) {
  const allow = ALLOWED_ORIGINS.includes(origin) ? origin : ALLOWED_ORIGINS[0];
  return {
    "Access-Control-Allow-Origin": allow,
    "Access-Control-Allow-Methods": "POST, OPTIONS",
    "Access-Control-Allow-Headers": "Content-Type",
    "Vary": "Origin"
  };
}

export default {
  async fetch(request, env) {
    const origin = request.headers.get("Origin") || "";
    const headers = corsHeaders(origin);

    if (request.method === "OPTIONS") {
      return new Response(null, { status: 204, headers });
    }

    if (request.method !== "POST") {
      return new Response(JSON.stringify({ error: "Method not allowed" }), {
        status: 405,
        headers: { ...headers, "Content-Type": "application/json" }
      });
    }

    if (!env.GEMINI_API_KEY) {
      return new Response(JSON.stringify({ error: "GEMINI_API_KEY not configured on Worker" }), {
        status: 500,
        headers: { ...headers, "Content-Type": "application/json" }
      });
    }

    try {
      const body = await request.json();
      const systemPrompt = String(body.systemPrompt || "");
      const userPrompt = String(body.userPrompt || "").trim();

      if (!userPrompt) {
        return new Response(JSON.stringify({ error: "Empty prompt" }), {
          status: 400,
          headers: { ...headers, "Content-Type": "application/json" }
        });
      }

      const cleanEnv = (v) => String(v || "").trim().replace(/^["']|["']$/g, "");
      const apiKey = cleanEnv(env.GEMINI_API_KEY);
      const model = cleanEnv(env.GEMINI_MODEL) || "gemini-2.5-flash";
      const endpoint = `https://generativelanguage.googleapis.com/v1beta/models/${encodeURIComponent(model)}:generateContent?key=${encodeURIComponent(apiKey)}`;

      const gemResp = await fetch(endpoint, {
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify({
          system_instruction: systemPrompt ? { parts: [{ text: systemPrompt }] } : undefined,
          contents: [{ role: "user", parts: [{ text: userPrompt }] }],
          generationConfig: { temperature: 0.4 }
        })
      });

      const data = await gemResp.json();
      if (!gemResp.ok) {
        return new Response(JSON.stringify({ error: data?.error?.message || "Gemini API error" }), {
          status: gemResp.status,
          headers: { ...headers, "Content-Type": "application/json" }
        });
      }

      const text = data?.candidates?.[0]?.content?.parts?.[0]?.text || "";
      return new Response(JSON.stringify({ text }), {
        status: 200,
        headers: { ...headers, "Content-Type": "application/json" }
      });
    } catch (err) {
      return new Response(JSON.stringify({ error: err.message || "Worker error" }), {
        status: 500,
        headers: { ...headers, "Content-Type": "application/json" }
      });
    }
  }
};

