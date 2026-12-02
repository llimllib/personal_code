/**
 * Sandbox Extension - OS-level sandboxing for bash commands
 *
 * Uses @anthropic-ai/sandbox-runtime to enforce filesystem and network
 * restrictions on bash commands at the OS level (sandbox-exec on macOS,
 * bubblewrap on Linux).
 *
 * Note: this example intentionally overrides the built-in `bash` tool to show
 * how built-in tools can be replaced. Alternatively, you could sandbox `bash`
 * via `tool_call` input mutation without replacing the tool.
 *
 * Config files (merged, project takes precedence):
 * - ~/.pi/agent/extensions/sandbox.json (global)
 * - <cwd>/.pi/sandbox.json (project-local)
 *
 * Example .pi/sandbox.json:
 * ```json
 * {
 *   "enabled": true,
 *   "network": {
 *     "allowedDomains": ["github.com", "*.github.com"],
 *     "deniedDomains": []
 *   },
 *   "filesystem": {
 *     "denyRead": ["~/.ssh", "~/.aws"],
 *     "allowWrite": [".", "/tmp"],
 *     "denyWrite": [".env"]
 *   }
 * }
 * ```
 *
 * Usage:
 * - `pi -e ./sandbox` - sandbox enabled with default/config settings
 * - `pi -e ./sandbox --no-sandbox` - disable sandboxing
 * - `/sandbox` - show current sandbox configuration
 *
 * Setup:
 * 1. Copy sandbox/ directory to ~/.pi/agent/extensions/
 * 2. Run `npm install` in ~/.pi/agent/extensions/sandbox/
 *
 * Linux also requires: bubblewrap, socat, ripgrep
 */

import { spawn } from "node:child_process";
import { existsSync, readFileSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";
import {
  SandboxManager,
  type SandboxRuntimeConfig,
  type NetworkConfig,
  type FilesystemConfig,
} from "@anthropic-ai/sandbox-runtime";
import type { ExtensionAPI } from "@mariozechner/pi-coding-agent";
import {
  type BashOperations,
  createBashTool,
  getAgentDir,
} from "@mariozechner/pi-coding-agent";

// Extract array-valued keys from a type. If a new array field is added to
// NetworkConfig or FilesystemConfig, TypeScript will error here until it's
// added to the corresponding key union and to deepMerge below.
type ArrayKeys<T> = {
  [K in keyof T]-?: NonNullable<T[K]> extends Array<unknown> ? K : never;
}[keyof T];

// Mutual assignability. The tuple wrappers stop TS from distributing over the
// unions, so this compares them whole rather than member by member.
type Exact<A, B> = [A] extends [B] ? ([B] extends [A] ? true : false) : false;
// The `extends true` constraint is what makes a failure a compile ERROR. An
// assertion that merely resolves to `never` is silently accepted when nothing
// consumes the alias, which is how deniedResolvedAddresses slipped in.
type Assert<T extends true> = T;

// List every array field so deepMerge handles them. Checked in BOTH directions:
// a field added upstream and a field removed upstream each fail the build.
// (Intentionally "unused" — they exist only for the type-level assertion.)
type _CheckNetArrays = Assert<
  Exact<
    ArrayKeys<NetworkConfig>,
    | "allowedDomains"
    | "deniedDomains"
    | "deniedResolvedAddresses"
    | "allowUnixSockets"
    | "allowMachLookup"
  >
>;
type _CheckFsArrays = Assert<
  Exact<
    ArrayKeys<FilesystemConfig>,
    "denyRead" | "allowRead" | "allowWrite" | "denyWrite"
  >
>;

interface SandboxConfig extends SandboxRuntimeConfig {
  enabled?: boolean;
}

const DEFAULT_CONFIG: SandboxConfig = {
  enabled: true,
  network: {
    allowedDomains: [
      "npmjs.org",
      "*.npmjs.org",
      "registry.npmjs.org",
      "registry.yarnpkg.com",
      "pypi.org",
      "*.pypi.org",
      "github.com",
      "*.github.com",
      "api.github.com",
      "raw.githubusercontent.com",
    ],
    deniedDomains: [],
  },
  filesystem: {
    denyRead: ["~/.ssh", "~/.aws", "~/.gnupg"],
    allowWrite: [".", "/tmp"],
    denyWrite: [".env", ".env.*", "*.pem", "*.key"],
  },
};

function loadConfig(cwd: string): SandboxConfig {
  const projectConfigPath = join(cwd, ".pi", "sandbox.json");
  const globalConfigPath = join(getAgentDir(), "extensions", "sandbox.json");

  let globalConfig: Partial<SandboxConfig> = {};
  let projectConfig: Partial<SandboxConfig> = {};

  if (existsSync(globalConfigPath)) {
    try {
      globalConfig = JSON.parse(readFileSync(globalConfigPath, "utf-8"));
    } catch (e) {
      console.error(`Warning: Could not parse ${globalConfigPath}: ${e}`);
    }
  }

  if (existsSync(projectConfigPath)) {
    try {
      projectConfig = JSON.parse(readFileSync(projectConfigPath, "utf-8"));
    } catch (e) {
      console.error(`Warning: Could not parse ${projectConfigPath}: ${e}`);
    }
  }

  return deepMerge(deepMerge(DEFAULT_CONFIG, globalConfig), projectConfig);
}

function mergeArrays<T>(
  base: T[] | undefined,
  overrides: T[] | undefined,
): T[] | undefined {
  if (!base && !overrides) return undefined;
  if (!base) return overrides;
  if (!overrides) return base;
  return [...new Set([...base, ...overrides])];
}

function deepMerge(
  base: SandboxConfig,
  overrides: Partial<SandboxConfig>,
): SandboxConfig {
  const result: SandboxConfig = { ...base, ...overrides };

  // Deep merge nested objects, concatenating arrays rather than replacing them
  // Spread carries all scalar fields; array fields are explicitly merged (concat + dedupe).
  // The _CheckNetArrays / _CheckFsArrays assertions above guarantee we don't miss any.
  if (base.network || overrides.network) {
    result.network = {
      ...base.network,
      ...overrides.network,
      allowedDomains:
        mergeArrays(
          base.network?.allowedDomains,
          overrides.network?.allowedDomains,
        ) ?? [],
      deniedDomains:
        mergeArrays(
          base.network?.deniedDomains,
          overrides.network?.deniedDomains,
        ) ?? [],
      deniedResolvedAddresses: mergeArrays(
        base.network?.deniedResolvedAddresses,
        overrides.network?.deniedResolvedAddresses,
      ),
      allowUnixSockets: mergeArrays(
        base.network?.allowUnixSockets,
        overrides.network?.allowUnixSockets,
      ),
      allowMachLookup: mergeArrays(
        base.network?.allowMachLookup,
        overrides.network?.allowMachLookup,
      ),
    };
  }
  if (base.filesystem || overrides.filesystem) {
    result.filesystem = {
      ...base.filesystem,
      ...overrides.filesystem,
      denyRead:
        mergeArrays(
          base.filesystem?.denyRead,
          overrides.filesystem?.denyRead,
        ) ?? [],
      allowRead: mergeArrays(
        base.filesystem?.allowRead,
        overrides.filesystem?.allowRead,
      ),
      allowWrite:
        mergeArrays(
          base.filesystem?.allowWrite,
          overrides.filesystem?.allowWrite,
        ) ?? [],
      denyWrite:
        mergeArrays(
          base.filesystem?.denyWrite,
          overrides.filesystem?.denyWrite,
        ) ?? [],
    };
  }

  return result;
}

// The sandbox can't read ~/.ssh, so sign agent commits with a dedicated key
// registered as a GitHub signing key. agent@billmill.org is a verified email
// on the account, so the commits show as Verified. If the key is missing,
// disable signing rather than failing every commit.
const AGENT_SIGNING_KEY = join(
  process.env.XDG_DATA_HOME || join(homedir(), ".local", "share"),
  "agent-ssh",
  "id_ed25519.pub",
);

function agentGitEnv(): Record<string, string> {
  const identity = {
    GIT_AUTHOR_NAME: "Bill Mill (agent)",
    GIT_AUTHOR_EMAIL: "agent@billmill.org",
    GIT_COMMITTER_NAME: "Bill Mill (agent)",
    GIT_COMMITTER_EMAIL: "agent@billmill.org",
  };
  const config: Array<[string, string]> = [
    existsSync(AGENT_SIGNING_KEY)
      ? ["user.signingkey", AGENT_SIGNING_KEY]
      : ["commit.gpgsign", "false"],
  ];
  // The sandbox proxy's credentials ride in HTTPS_PROXY, and after every
  // successful request git asks credential.helper (osxkeychain) to store
  // them. The sandbox can't write the keychain, so each helper prints
  // "fatal: failed to store: 100001" (EPERM). An empty helper scoped to the
  // proxy URL clears the helper list for it only; github.com is unaffected.
  // The URL must include the port: git's urlmatch won't match without it.
  const proxyPort = SandboxManager.getProxyPort();
  if (proxyPort !== undefined) {
    config.push([`credential.http://localhost:${proxyPort}.helper`, ""]);
  }
  const env: Record<string, string> = {
    ...identity,
    GIT_CONFIG_COUNT: String(config.length),
  };
  config.forEach(([key, value], i) => {
    env[`GIT_CONFIG_KEY_${i}`] = key;
    env[`GIT_CONFIG_VALUE_${i}`] = value;
  });
  return env;
}

// Patch 003 lets Chromium register its MachPortRendezvousServer, and the
// matching allowMachLookup entries let its helpers find it. Only advertise
// Playwright support when that config is present, so the advice stays true.
const CHROMIUM_RENDEZVOUS = "org.chromium.Chromium.MachPortRendezvousServer.*";

const PLAYWRIGHT_GUIDANCE = `Bash commands run inside an OS sandbox. Playwright (Chromium) works in it, with two requirements:
- Keep Chromium's own sandbox off (Playwright's default; pass --no-sandbox if launching chrome-headless-shell directly). macOS cannot nest sandboxes.
- Pass the sandbox proxy to launch() with credentials split out; Chromium drops credentials embedded in the URL and ignores proxy env vars on macOS. Without this, every non-localhost page times out:
    const u = new URL(process.env.HTTPS_PROXY);
    chromium.launch({ proxy: { server: \`\${u.protocol}//\${u.host}\`, username: decodeURIComponent(u.username), password: decodeURIComponent(u.password) } });
Pages on domains outside the sandbox allowlist fail with ERR_TUNNEL_CONNECTION_FAILED; that is the sandbox, not a bug. If Playwright reports a missing browser executable, the sandbox cannot download one; ask the user to run \`npx playwright install\` or pass executablePath to an installed build under ~/Library/Caches/ms-playwright.`;

// DuckDB can't parse the credentials SRT embeds in the proxy URL
// (https://github.com/duckdb/duckdb/issues/25606)
const DUCKDB_GUIDANCE = `DuckDB fails every HTTP read in the sandbox with "Failed to parse http_proxy": it can't parse the credentials in the proxy variables. Unset http_proxy/https_proxy/HTTP_PROXY/HTTPS_PROXY if the command doesn't need the network; otherwise SET http_proxy='host:port', http_proxy_username and http_proxy_password (URL-decoded) from HTTPS_PROXY.`;

function createSandboxedBashOps(): BashOperations {
  return {
    async exec(command, cwd, { onData, signal, timeout }) {
      if (!existsSync(cwd)) {
        throw new Error(`Working directory does not exist: ${cwd}`);
      }

      const wrappedCommand = await SandboxManager.wrapWithSandbox(command);

      return new Promise((resolve, reject) => {
        const child = spawn("bash", ["-c", wrappedCommand], {
          cwd,
          env: { ...process.env, ...agentGitEnv() },
          detached: true,
          stdio: ["ignore", "pipe", "pipe"],
        });

        let timedOut = false;
        let timeoutHandle: NodeJS.Timeout | undefined;

        if (timeout !== undefined && timeout > 0) {
          timeoutHandle = setTimeout(() => {
            timedOut = true;
            if (child.pid) {
              try {
                process.kill(-child.pid, "SIGKILL");
              } catch {
                child.kill("SIGKILL");
              }
            }
          }, timeout * 1000);
        }

        child.stdout?.on("data", onData);
        child.stderr?.on("data", onData);

        child.on("error", (err) => {
          if (timeoutHandle) clearTimeout(timeoutHandle);
          reject(err);
        });

        const onAbort = () => {
          if (child.pid) {
            try {
              process.kill(-child.pid, "SIGKILL");
            } catch {
              child.kill("SIGKILL");
            }
          }
        };

        signal?.addEventListener("abort", onAbort, { once: true });

        child.on("close", (code) => {
          if (timeoutHandle) clearTimeout(timeoutHandle);
          signal?.removeEventListener("abort", onAbort);

          if (signal?.aborted) {
            reject(new Error("aborted"));
          } else if (timedOut) {
            reject(new Error(`timeout:${timeout}`));
          } else {
            resolve({ exitCode: code });
          }
        });
      });
    },
  };
}

export default function (pi: ExtensionAPI) {
  pi.registerFlag("no-sandbox", {
    description: "Disable OS-level sandboxing for bash commands",
    type: "boolean",
    default: false,
  });

  const localCwd = process.cwd();
  const localBash = createBashTool(localCwd);

  let sandboxEnabled = false;
  let sandboxInitialized = false;
  let playwrightSupported = false;

  pi.registerTool({
    ...localBash,
    label: "bash (sandboxed)",
    async execute(id, params, signal, onUpdate, _ctx) {
      if (!sandboxEnabled || !sandboxInitialized) {
        return localBash.execute(id, params, signal, onUpdate);
      }

      const sandboxedBash = createBashTool(localCwd, {
        operations: createSandboxedBashOps(),
      });
      return sandboxedBash.execute(id, params, signal, onUpdate);
    },
  });

  pi.on("before_agent_start", (event) => {
    if (sandboxEnabled && sandboxInitialized && playwrightSupported) {
      event.systemPromptOptions.sections.sandbox_playwright =
        PLAYWRIGHT_GUIDANCE;
    } else {
      delete event.systemPromptOptions.sections.sandbox_playwright;
    }
    if (sandboxEnabled && sandboxInitialized) {
      event.systemPromptOptions.sections.sandbox_duckdb = DUCKDB_GUIDANCE;
    } else {
      delete event.systemPromptOptions.sections.sandbox_duckdb;
    }
  });

  pi.on("user_bash", () => {
    if (!sandboxEnabled || !sandboxInitialized) return;
    return { operations: createSandboxedBashOps() };
  });

  pi.on("session_start", async (_event, ctx) => {
    const noSandbox = pi.getFlag("no-sandbox") as boolean;

    if (noSandbox) {
      sandboxEnabled = false;
      ctx.ui.notify("Sandbox disabled via --no-sandbox", "warning");
      return;
    }

    const config = loadConfig(ctx.cwd);

    if (!config.enabled) {
      sandboxEnabled = false;
      ctx.ui.notify("Sandbox disabled via config", "info");
      return;
    }

    const platform = process.platform;
    if (platform !== "darwin" && platform !== "linux") {
      sandboxEnabled = false;
      ctx.ui.notify(`Sandbox not supported on ${platform}`, "warning");
      return;
    }

    try {
      const { enabled: _, ...runtimeConfig } = config;
      await SandboxManager.initialize(runtimeConfig as SandboxRuntimeConfig);

      sandboxEnabled = true;
      sandboxInitialized = true;
      playwrightSupported =
        platform === "darwin" &&
        (config.network?.allowMachLookup ?? []).includes(CHROMIUM_RENDEZVOUS);

      const networkCount = config.network?.allowedDomains?.length ?? 0;
      const writeCount = config.filesystem?.allowWrite?.length ?? 0;
      ctx.ui.setStatus(
        "sandbox",
        ctx.ui.theme.fg(
          "accent",
          `🔒 Sandbox: ${networkCount} domains, ${writeCount} write paths`,
        ),
      );
      ctx.ui.notify("Sandbox initialized", "info");
    } catch (err) {
      sandboxEnabled = false;
      ctx.ui.notify(
        `Sandbox initialization failed: ${err instanceof Error ? err.message : err}`,
        "error",
      );
    }
  });

  pi.on("session_shutdown", async () => {
    if (sandboxInitialized) {
      try {
        await SandboxManager.reset();
      } catch {
        // Ignore cleanup errors
      }
    }
  });

  pi.registerCommand("sandbox", {
    description: "Show sandbox configuration",
    handler: async (_args, ctx) => {
      if (!sandboxEnabled) {
        ctx.ui.notify("Sandbox is disabled", "info");
        return;
      }

      const config = loadConfig(ctx.cwd);
      const lines = [
        "Sandbox Configuration:",
        "",
        "Network:",
        `  Allowed: ${config.network?.allowedDomains?.join(", ") || "(none)"}`,
        `  Denied: ${config.network?.deniedDomains?.join(", ") || "(none)"}`,
        "",
        "Filesystem:",
        `  Deny Read: ${config.filesystem?.denyRead?.join(", ") || "(none)"}`,
        `  Allow Write: ${config.filesystem?.allowWrite?.join(", ") || "(none)"}`,
        `  Deny Write: ${config.filesystem?.denyWrite?.join(", ") || "(none)"}`,
      ];
      ctx.ui.notify(lines.join("\n"), "info");
    },
  });
}
