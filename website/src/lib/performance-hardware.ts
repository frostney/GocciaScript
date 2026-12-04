// Runner hardware and machine-class metadata carried by retained AWFY and
// JetStream summaries and rendered on the Performance Barometer.
// Older reports published before CPU recording carry no `hardware` (or lack
// `cpuModel`), so every helper treats null/partial records gracefully.

export type RunnerHardware = {
  os: string | null;
  arch: string | null;
  cpus: number | null;
  cpuModel: string | null;
  cpuVendor?: string | null;
  cpuFamily?: number | null;
  cpuModelId?: number | null;
  cpuStepping?: number | null;
  hypervisor?: string | null;
  machineVendor?: string | null;
  machineProduct?: string | null;
  cloud?: string | null;
  mixed?: boolean;
  cpuModels?: string[];
};

export type HardwareClassOption = {
  key: string;
  label: string;
  shortLabel: string;
  recorded: boolean;
  mixed: boolean;
  totalRuns: number;
  completeRuns: number;
  latestCreatedAt: string;
};

export const UNRECORDED_HARDWARE_KEY = "unrecorded";
export const UNRECORDED_HARDWARE_LABEL = "Unrecorded runner CPU";
export const ALL_HARDWARE_KEY = "all";

const GENERIC_PRODUCTS = new Set([
  "",
  "default string",
  "none",
  "not applicable",
  "not specified",
  "oem",
  "system manufacturer",
  "system product name",
  "to be filled by o.e.m.",
  "unknown",
  "virtual machine",
]);

function cleanText(value: unknown): string | null {
  if (typeof value !== "string") return null;
  const cleaned = value.replace(/\s+/g, " ").trim();
  return cleaned.length > 0 ? cleaned : null;
}

function nonNegativeInt(value: unknown): number | null {
  if (typeof value === "number" && Number.isSafeInteger(value) && value >= 0) {
    return value;
  }
  return null;
}

function specificMachineProduct(value: unknown): string | null {
  const cleaned = cleanText(value);
  if (!cleaned) return null;
  return GENERIC_PRODUCTS.has(cleaned.toLowerCase()) ? null : cleaned;
}

function cloudFromFields(
  cloud: unknown,
  machineVendor: string | null,
  hypervisor: string | null,
  release: string | null,
): string | null {
  const explicit = cleanText(cloud)?.toLowerCase() ?? null;
  if (explicit === "azure" || explicit === "aws" || explicit === "gcp") {
    return explicit;
  }
  if (
    (machineVendor && /microsoft/i.test(machineVendor)) ||
    (hypervisor && /^microsoft$/i.test(hypervisor)) ||
    (release && /-azure\b/i.test(release))
  ) {
    return "azure";
  }
  if (
    (machineVendor && /amazon/i.test(machineVendor)) ||
    (release && /-aws\b/i.test(release))
  ) {
    return "aws";
  }
  if (
    (machineVendor && /google/i.test(machineVendor)) ||
    (release && /-gcp\b/i.test(release))
  ) {
    return "gcp";
  }
  return null;
}

// Extracts compact, public-safe runner hardware metadata from a report's
// `metadata.platform` object or a stored daily summary's `hardware` object.
// Returns null when the input has no recorded CPU model and is not marked
// mixed, so legacy reports keep a clean null rather than synthetic fields.
export function extractRunnerHardware(value: unknown): RunnerHardware | null {
  if (!value || typeof value !== "object") return null;
  const raw = value as Record<string, unknown>;
  const mixed = raw.mixed === true;
  const cpuModel = cleanText(raw.cpuModel);
  const cpuModels = Array.isArray(raw.cpuModels)
    ? [
        ...new Set(
          raw.cpuModels.map(cleanText).filter((v): v is string => v !== null),
        ),
      ].sort()
    : [];
  if (!cpuModel && !mixed) return null;

  const os = cleanText(raw.os);
  const arch = cleanText(raw.arch);
  const cpus = nonNegativeInt(raw.cpus);
  const cpuVendor = cleanText(raw.cpuVendor);
  const cpuFamily = nonNegativeInt(raw.cpuFamily);
  const cpuModelId = nonNegativeInt(raw.cpuModelId);
  const cpuStepping = nonNegativeInt(raw.cpuStepping);
  const hypervisor = cleanText(raw.hypervisor);
  const machineVendor = cleanText(raw.machineVendor);
  const machineProduct = cleanText(raw.machineProduct);
  const release = cleanText(raw.release);
  const cloud = cloudFromFields(raw.cloud, machineVendor, hypervisor, release);

  const hardware: RunnerHardware = {
    os,
    arch,
    cpus,
    cpuModel: mixed ? null : cpuModel,
  };
  if (cpuVendor !== null) hardware.cpuVendor = cpuVendor;
  if (cpuFamily !== null) hardware.cpuFamily = cpuFamily;
  if (cpuModelId !== null) hardware.cpuModelId = cpuModelId;
  if (cpuStepping !== null) hardware.cpuStepping = cpuStepping;
  if (hypervisor !== null) hardware.hypervisor = hypervisor;
  if (machineVendor !== null) hardware.machineVendor = machineVendor;
  if (machineProduct !== null) hardware.machineProduct = machineProduct;
  if (cloud !== null) hardware.cloud = cloud;
  if (mixed) {
    hardware.mixed = true;
    if (cpuModels.length > 0) hardware.cpuModels = cpuModels;
  }
  return hardware;
}

export function isRecordedSingleHardware(
  hardware: RunnerHardware | null | undefined,
): hardware is RunnerHardware & { cpuModel: string } {
  return Boolean(hardware && !hardware.mixed && cleanText(hardware.cpuModel));
}

// Canonical grouping key for like-for-like hardware comparison. Excludes
// kernel patch release and CPU stepping so routine OS updates do not fragment
// a CPU class, while separating different CPU models, vCPU counts, OS/arch,
// cloud providers and specific cloud VM instance types.
export function hardwareClassKey(
  hardware: RunnerHardware | null | undefined,
): string {
  if (!hardware) return UNRECORDED_HARDWARE_KEY;
  if (hardware.mixed) {
    const models = Array.isArray(hardware.cpuModels)
      ? [
          ...new Set(
            hardware.cpuModels
              .map(cleanText)
              .filter((v): v is string => v !== null),
          ),
        ].sort()
      : [];
    return `mixed:${JSON.stringify(models)}`;
  }
  const cpuModel = cleanText(hardware.cpuModel);
  if (!cpuModel) return UNRECORDED_HARDWARE_KEY;
  return JSON.stringify({
    os: cleanText(hardware.os),
    arch: cleanText(hardware.arch),
    cpus: nonNegativeInt(hardware.cpus),
    cpuModel,
    cpuFamily: nonNegativeInt(hardware.cpuFamily),
    cpuModelId: nonNegativeInt(hardware.cpuModelId),
    cloud: cleanText(hardware.cloud)?.toLowerCase() ?? null,
    machineProduct: specificMachineProduct(hardware.machineProduct),
  });
}

function hostQualifier(hardware: RunnerHardware): string | null {
  const cloud = cleanText(hardware.cloud)?.toLowerCase() ?? null;
  const product = specificMachineProduct(hardware.machineProduct);
  const cloudLabel =
    cloud === "azure"
      ? "Azure"
      : cloud === "aws"
        ? "AWS"
        : cloud === "gcp"
          ? "GCP"
          : null;
  if (cloudLabel && product) return `${cloudLabel} ${product}`;
  if (cloudLabel) return cloudLabel;
  if (product) return product;
  const os = cleanText(hardware.os);
  const arch = cleanText(hardware.arch);
  if (os && arch && !(os === "linux" && arch === "x64")) {
    return `${os}/${arch}`;
  }
  return null;
}

export function shortCpuName(cpuModel: string): string {
  return cpuModel
    .replace(/\(R\)/g, "")
    .replace(/\(TM\)/g, "")
    .replace(/\s+\d+-Core\s+Processor$/i, "")
    .replace(/\s+CPU\s+@\s+[0-9.]+GHz$/i, "")
    .replace(/\s+Processor$/i, "")
    .replace(/\s+/g, " ")
    .trim();
}

export function hardwareClassLabel(
  hardware: RunnerHardware | null | undefined,
): string {
  if (!hardware) return UNRECORDED_HARDWARE_LABEL;
  if (hardware.mixed) {
    const models = Array.isArray(hardware.cpuModels)
      ? hardware.cpuModels.map(cleanText).filter((v): v is string => v !== null)
      : [];
    return models.length > 0
      ? `Mixed CPUs (${models.map(shortCpuName).join(", ")})`
      : "Mixed runner CPUs";
  }
  const cpuModel = cleanText(hardware.cpuModel);
  if (!cpuModel) return UNRECORDED_HARDWARE_LABEL;
  const parts = [cpuModel];
  const cpus = nonNegativeInt(hardware.cpus);
  if (cpus !== null && cpus > 0) parts.push(`${cpus} vCPU`);
  const host = hostQualifier(hardware);
  if (host) parts.push(host);
  return parts.join(" · ");
}

export function hardwareClassShortLabel(
  hardware: RunnerHardware | null | undefined,
): string {
  if (!hardware) return "Unrecorded CPU";
  if (hardware.mixed) return "Mixed CPUs";
  const cpuModel = cleanText(hardware.cpuModel);
  if (!cpuModel) return "Unrecorded CPU";
  const parts = [shortCpuName(cpuModel)];
  const host = hostQualifier(hardware);
  if (host) parts.push(host);
  const cpus = nonNegativeInt(hardware.cpus);
  if (!host && cpus !== null && cpus > 0) parts.push(`${cpus} vCPU`);
  return parts.join(" · ");
}

export type HardwareTaggedPoint = {
  createdAt: string;
  complete: boolean;
  hardware: RunnerHardware | null;
  hardwareClassKey: string;
  hardwareLabel: string;
};

// Summarizes distinct hardware classes present in a timeline slice, ordered
// with recorded single-CPU classes first (most complete runs, then most
// recent), followed by mixed-CPU runs and unrecorded legacy history.
export function summarizeHardwareClasses(
  points: readonly HardwareTaggedPoint[],
): HardwareClassOption[] {
  const byKey = new Map<string, HardwareClassOption>();
  for (const point of points) {
    const key = point.hardwareClassKey || UNRECORDED_HARDWARE_KEY;
    const existing = byKey.get(key);
    if (existing) {
      existing.totalRuns += 1;
      if (point.complete) existing.completeRuns += 1;
      if (Date.parse(point.createdAt) >= Date.parse(existing.latestCreatedAt)) {
        existing.latestCreatedAt = point.createdAt;
      }
      continue;
    }
    const mixed = Boolean(point.hardware?.mixed);
    const recorded = isRecordedSingleHardware(point.hardware);
    byKey.set(key, {
      key,
      label: point.hardwareLabel || UNRECORDED_HARDWARE_LABEL,
      shortLabel: hardwareClassShortLabel(point.hardware),
      recorded,
      mixed,
      totalRuns: 1,
      completeRuns: point.complete ? 1 : 0,
      latestCreatedAt: point.createdAt,
    });
  }

  const sorted = [...byKey.values()].sort((left, right) => {
    const rank = (option: HardwareClassOption) =>
      option.recorded ? 0 : option.mixed ? 1 : 2;
    const rankDiff = rank(left) - rank(right);
    if (rankDiff !== 0) return rankDiff;
    if (right.completeRuns !== left.completeRuns) {
      return right.completeRuns - left.completeRuns;
    }
    if (right.totalRuns !== left.totalRuns) {
      return right.totalRuns - left.totalRuns;
    }
    return Date.parse(right.latestCreatedAt) - Date.parse(left.latestCreatedAt);
  });

  // Disambiguate colliding short labels (e.g. 4 vCPU vs 8 vCPU on the same CPU
  // and cloud, or multiple mixed-CPU combinations) so every filter button has a
  // distinct visible and accessible name.
  const labelCounts = new Map<string, number>();
  for (const option of sorted) {
    labelCounts.set(
      option.shortLabel,
      (labelCounts.get(option.shortLabel) ?? 0) + 1,
    );
  }
  for (const option of sorted) {
    if ((labelCounts.get(option.shortLabel) ?? 0) > 1) {
      option.shortLabel = option.label;
    }
  }
  return sorted;
}

// Selects the default hardware class for like-for-like trend comparison.
// Picks the recorded single-CPU class with the most complete runs once at
// least two complete runs share a recorded CPU class (or when no unrecorded
// runs remain). Otherwise falls back to "all" so Day-0 legacy history stays
// visible while compatibilityKey still prevents lines from crossing classes.
export function defaultHardwareClassKey(
  points: readonly HardwareTaggedPoint[],
): string {
  const options = summarizeHardwareClasses(points);
  const recorded = options.filter((option) => option.recorded);
  const multiRun = recorded.find((option) => option.completeRuns >= 2);
  if (multiRun) return multiRun.key;
  const hasUnrecordedComplete = options.some(
    (option) => !option.recorded && !option.mixed && option.completeRuns > 0,
  );
  if (recorded.length > 0 && !hasUnrecordedComplete) {
    return recorded[0].key;
  }
  return ALL_HARDWARE_KEY;
}

export function filterPointsByHardwareClass<T extends HardwareTaggedPoint>(
  points: readonly T[],
  selectedKey: string,
): T[] {
  if (selectedKey === ALL_HARDWARE_KEY) return [...points];
  return points.filter((point) => point.hardwareClassKey === selectedKey);
}

export function resolveHardwareSelection<T extends HardwareTaggedPoint>(
  points: readonly T[],
  explicitKey: string | null,
): {
  options: HardwareClassOption[];
  selectedKey: string;
  selectedOption: HardwareClassOption | null;
  visiblePoints: T[];
} {
  const options = summarizeHardwareClasses(points);
  const selectedKey =
    options.length === 1
      ? options[0].key
      : explicitKey === ALL_HARDWARE_KEY
        ? ALL_HARDWARE_KEY
        : explicitKey && options.some((option) => option.key === explicitKey)
          ? explicitKey
          : defaultHardwareClassKey(points);
  const selectedOption =
    options.find((option) => option.key === selectedKey) ?? null;
  return {
    options,
    selectedKey,
    selectedOption,
    visiblePoints: filterPointsByHardwareClass(points, selectedKey),
  };
}
