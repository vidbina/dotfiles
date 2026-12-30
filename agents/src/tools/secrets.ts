import { execFile } from 'child_process';
import type { SecretRef, SecretValue, WorkspaceTools } from '../workspace.js';

function execFilePromise(cmd: string, args: string[]): Promise<string> {
  return new Promise((resolve, reject) => {
    execFile(cmd, args, (err, stdout) => {
      if (err) reject(err);
      else resolve(stdout as string);
    });
  });
}

/**
 * Resolve a secret value. Priority:
 * 1. Environment variable override (envVar)
 * 2. Plain string literal
 * 3. Name-only reference: the environment variable it names, set out of band
 * 4. 1Password reference via `op read`
 */
export async function resolveSecret(value: SecretValue, envVar?: string): Promise<string> {
  if (envVar && process.env[envVar]) return process.env[envVar]!;
  if (typeof value === 'string') return value;
  const ref = value as SecretRef;
  if ('env' in ref) {
    const resolved = process.env[ref.env];
    if (!resolved) {
      throw new Error(`${ref.env} is not set; provide it out of band (for example with secretspec run or op run)`);
    }
    return resolved;
  }
  const args = ['read', ref.op];
  const account = process.env['OP_ACCOUNT'];
  if (account) args.push('--account', account);
  const stdout = await execFilePromise('op', args);
  return stdout.trim();
}

export interface ResolvedSecrets {
  linearApiKey?: string;
  githubToken?: string;
  anthropicApiKey?: string;
}

export async function resolveWorkspaceSecrets(tools: WorkspaceTools): Promise<ResolvedSecrets> {
  const [linearApiKey, githubToken, anthropicApiKey] = await Promise.all([
    tools.linear   ? resolveSecret(tools.linear.apiKey,    'LINEAR_API_KEY')   : undefined,
    tools.github   ? resolveSecret(tools.github.token,     'GITHUB_TOKEN')     : undefined,
    tools.anthropic? resolveSecret(tools.anthropic.apiKey, 'ANTHROPIC_API_KEY'): undefined,
  ]);
  return { linearApiKey, githubToken, anthropicApiKey };
}
