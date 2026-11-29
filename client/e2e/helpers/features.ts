import { execSync } from 'child_process';
import { drushEnv } from './device';

/**
 * The site feature flags e2e tests switch; the full list is in
 * hedley_admin_get_available_features(). A device reads them from the sync
 * response, so pair the device after changing one.
 */
export type Feature =
  | 'healthy_start'
  | 'ncda'
  | 'stock_management_hc'
  | 'stock_management_village'
  | 'tuberculosis_management';

function variableName(feature: Feature): string {
  return `hedley_admin_feature_${feature}_enabled`;
}

/**
 * Read a feature flag, or null when it is unset.
 *
 * Note: execSync with a fixed command; the flag name comes from `Feature`.
 */
export function readFeatureFlag(feature: Feature): string | null {
  const { drushCmd, cwd } = drushEnv();
  const output = execSync(
    `${drushCmd} eval 'echo json_encode(variable_get("${variableName(feature)}", null));'`,
    { cwd, timeout: 15000, encoding: 'utf-8', stdio: 'pipe' },
  ).trim();
  const value = JSON.parse(output);
  if (value === null) {
    return null;
  }
  // Answer in the 1/0 the flags are set with, reading the stored value the
  // way PHP's variable_get() callers do, so a restore never writes anything
  // else back.
  return [false, 0, '', '0'].includes(value) ? '0' : '1';
}

/**
 * Set a feature flag, or unset it with null.
 *
 * The value goes into a shell command, so only the 1/0 the feature flags
 * are set with is accepted, and anything else is refused rather than run.
 */
export function setFeatureFlag(feature: Feature, value: string | null) {
  if (value !== null && value !== '0' && value !== '1') {
    throw new Error(`Refusing to set the ${feature} flag to ${value}`);
  }
  const { drushCmd, cwd } = drushEnv();
  const command = value === null
    ? `${drushCmd} vdel -y ${variableName(feature)}`
    : `${drushCmd} vset ${variableName(feature)} ${value}`;
  execSync(command, { cwd, timeout: 15000, encoding: 'utf-8', stdio: 'pipe' });
}
