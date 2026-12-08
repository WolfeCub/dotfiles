import { readFileSync } from "node:fs";
import { join } from "node:path";
import { getAgentDir, type ExtensionAPI } from "@earendil-works/pi-coding-agent";

// Decision models answer on /v1/systemone, not chat completions.
const CLASSIFIERS = new Set(["kev-0.8b"]);

export default async function (pi: ExtensionAPI) {
  const auth = JSON.parse(readFileSync(join(getAgentDir(), "auth.json"), "utf8"));
  const { key, env } = auth["llama-swap"];
  const SERVER = env.LLAMA_BASE_URL;

  const res = await fetch(`${SERVER}/v1/models`, {
    headers: { Authorization: `Bearer ${key}` },
    signal: AbortSignal.timeout(3000),
  });
  const { data } = await res.json();
  const chat = data.filter((m: any) => !CLASSIFIERS.has(m.id));
  const classifiers = data.filter((m: any) => CLASSIFIERS.has(m.id));

  pi.registerProvider("llama-swap", {
    name: "llama-swap",
    baseUrl: `${SERVER}/v1`,
    apiKey: key,
    api: "openai-completions",
    models: [
      ...classifiers.map((m: any) => ({
        id: m.id,
        name: m.id,
        type: "classifier" as const,
        api: "typesafe-system-one",
        baseUrl: `${SERVER}/upstream/${m.id}/v1`,
        input: ["text"],
        contextWindow: m.context_length,
        cost: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0 },
      })),
      ...chat.map((m: any) => ({
        id: m.id,
        name: m.id,
        // llama-swap doesn't report thinking support.
        reasoning: true,
        thinkingLevelMap: { off: "off", minimal: null, low: null, medium: "medium", high: null, xhigh: null },
        input: m.capabilities?.vision ? ["text", "image"] : ["text"],
        contextWindow: m.context_length,
        maxTokens: m.context_length,
        cost: { input: 0, output: 0, cacheRead: 0, cacheWrite: 0 },
        // Same compat pi's built-in llama.cpp provider uses.
        compat: {
          supportsStore: false,
          supportsReasoningEffort: false,
          supportsStrictMode: false,
          maxTokensField: "max_tokens",
          thinkingFormat: "qwen-chat-template",
        },
      })),
    ],
  });
}
