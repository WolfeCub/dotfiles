import { readFileSync } from "node:fs";
import { join } from "node:path";
import { builtinProviders } from "@earendil-works/pi-ai/providers/all";
import { getAgentDir, type ExtensionAPI, type ProviderModelConfig } from "@earendil-works/pi-coding-agent";

interface Auth {
  "llama-swap": { key: string; env: { LLAMA_BASE_URL: string } };
}

interface LlamaSwapModel {
  id: string;
  context_length: number;
  capabilities?: { vision?: boolean };
}

// Decision models answer on /v1/systemone, not chat completions.
const CLASSIFIERS = new Set(["kev-0.8b"]);
const FREE = { input: 0, output: 0, cacheRead: 0, cacheWrite: 0 };

export default async function (pi: ExtensionAPI) {
  const auth: Auth = JSON.parse(readFileSync(join(getAgentDir(), "auth.json"), "utf8"));
  const { key, env } = auth["llama-swap"];
  const SERVER = env.LLAMA_BASE_URL;

  const res = await fetch(`${SERVER}/v1/models`, {
    headers: { Authorization: `Bearer ${key}` },
    signal: AbortSignal.timeout(3000),
  });
  const { data }: { data: LlamaSwapModel[] } = await res.json();
  const chatModels = data.filter((m) => !CLASSIFIERS.has(m.id));
  const classifierModels = data.filter((m) => CLASSIFIERS.has(m.id));
  // Extensions can't import pi-ai/api/*.
  const typesafe = builtinProviders().find((p) => p.id === "typesafe")!;

  pi.registerProvider("llama-swap", {
    name: "llama-swap",
    baseUrl: `${SERVER}/v1`,
    apiKey: key,
    api: "openai-completions",
    models: [
      ...classifierModels.map((m): ProviderModelConfig => ({
        id: m.id,
        name: m.id,
        type: "classifier",
        api: "typesafe-system-one",
        baseUrl: `${SERVER}/upstream/${m.id}/v1`,
        input: ["text"],
        contextWindow: m.context_length,
        cost: FREE,
      })),
      ...chatModels.map((m): ProviderModelConfig => ({
        id: m.id,
        name: m.id,
        // llama-swap doesn't report thinking support.
        reasoning: true,
        thinkingLevelMap: { off: "off", minimal: null, low: null, medium: "medium", high: null, xhigh: null },
        input: m.capabilities?.vision ? ["text", "image"] : ["text"],
        contextWindow: m.context_length,
        maxTokens: m.context_length,
        cost: FREE,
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
    classifiers: {
      "typesafe-system-one": { classify: typesafe.classify! },
    },
  });
}
