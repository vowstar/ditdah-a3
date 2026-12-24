#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Package deterministic DitDah-A3 scenario-based release archives."""

from __future__ import annotations

import argparse
import gzip
import hashlib
import io
import json
import os
from pathlib import Path, PurePosixPath
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
from typing import Any

REPO_ROOT = Path(__file__).resolve().parents[1]
PRESET_DIR = REPO_ROOT / "configs" / "release"

VERSION_RE = re.compile(
    r"v(?:0|[1-9][0-9]*)\.(?:0|[1-9][0-9]*)\.(?:0|[1-9][0-9]*)(?:-[0-9A-Za-z.-]+)?"
)
PRESET_NAME_RE = re.compile(r"[a-z0-9-]+")
ALLOWED_TOPS = frozenset({"DitDahA3", "DitDahA3Cluster"})

KNOWN_PARAM_KEYS = frozenset(
    {
        "resetVector",
        "hartCount",
        "fetchWidth",
        "decodeWidth",
        "renameWidth",
        "retireWidth",
        "archRegs",
        "intPrfEntries",
        "fpPrfEntries",
        "robEntries",
        "intIqEntries",
        "fpIqEntries",
        "branchCheckpoints",
        "enableM",
        "enableA",
        "enableF",
        "enableD",
        "enableC",
        "enableBitManip",
        "enableZicond",
        "enableZcb",
        "enableZfa",
        "enableZfhmin",
        "enableVector",
        "vectorVlen",
        "vectorDlen",
        "vectorQueueEntries",
        "vectorMemBits",
        "vectorFmaPipes",
        "vectorPrfEntries",
        "enableZvfhmin",
        "enableZvfh",
        "enableZvfbfmin",
        "enableZvfbfwma",
        "enableZvbb",
        "enableZvkt",
        "enableSupervisor",
        "enableHypervisor",
        "pmpEntries",
        "btbEntries",
        "tageEntries",
        "rasEntries",
        "ftqEntries",
        "lqEntries",
        "sqEntries",
        "l1DMshrEntries",
        "physicalAddressBits",
        "virtualAddressBits",
        "l1ITlbEntries",
        "l1DTlbEntries",
        "l2TlbEntries",
        "asidBits",
        "vmidBits",
        "enableSvinval",
        "enableSvpbmt",
        "enableSvnapot",
        "enableSsnpm",
        "axiDataBits",
        "l1IBytes",
        "l1DBytes",
        "l2CacheBytes",
        "l3CacheBytes",
        "chiInterconnect",
        "chiTopology",
        "chiNodeIdBits",
        "chiDataBits",
        "chiLCreditDepth",
        "chiPipelineStages",
        "chiEnableDct",
        "chiEnableDmt",
        "enableChiSysco",
        "externalChiMode",
        "externalAxi5",
        "enableCoherentDma",
        "enableDebug",
        "jtagIdcode",
        "debugTriggers",
        "enablePowerCtrl",
        "enableDftPins",
        "enableExternalResetVector",
        "enablePerHartReset",
        "enableSmrnmi",
        "rnmiVector",
        "enableTrace",
        "enableFormalLayers",
        "memoryRegions",
    }
)


def resolve_known_param_keys() -> frozenset[str]:
    scala_path = REPO_ROOT / "ditdah_a3" / "src" / "DitDahA3Parameter.scala"
    if not scala_path.is_file():
        return KNOWN_PARAM_KEYS
    src = scala_path.read_text(encoding="utf-8")
    match = re.search(r"case class DitDahA3Parameter\((.*?)\)\s+extends Parameter", src, re.S)
    if not match:
        return KNOWN_PARAM_KEYS
    parsed = set(re.findall(r"(?m)^\s+([A-Za-z0-9_]+)\s*:", match.group(1)))
    return frozenset(parsed) if parsed else KNOWN_PARAM_KEYS

KNOWN_REGION_KEYS = frozenset(
    {
        "base",
        "size",
        "readable",
        "writable",
        "executable",
        "device",
        "atomic",
        "dataCacheable",
    }
)

RVA23_REQUIRED_FLAGS = (
    "enableM",
    "enableA",
    "enableF",
    "enableD",
    "enableC",
    "enableBitManip",
    "enableZbc",
    "enableZicond",
    "enableZcb",
    "enableZfa",
    "enableZfhmin",
    "enableZicbom",
    "enableZicboz",
    "enableVector",
    "enableZvfhmin",
    "enableZvfh",
    "enableZvfbfmin",
    "enableZvbb",
    "enableZvkt",
    "enableSupervisor",
    "enableHypervisor",
    "enableSvinval",
    "enableSvpbmt",
    "enableSvnapot",
    "enableSsnpm",
    "enableSmstateen",
    "enableSscofpmf",
)

FORBIDDEN_PATH_TOKENS = (
    "/" + "home/",
    "/" + "Users/",
    "/" + "data/",
    "/" + "tmp/",
    "/" + "var/tmp/",
    "/" + "nix/store/",
    "/" + "github/workspace/",
    "@[",
)

FORBIDDEN_SVA_RE = re.compile(
    r"\b(?:assert|assume|cover)\s+property\b|^\s*bind\s+[A-Za-z_]",
    re.MULTILINE,
)
FORBIDDEN_TOKEN_RE = re.compile(r"(?:_DV\b|_Formal\b)")
FORBIDDEN_FILENAME_RE = re.compile(
    r"(?:^|/)(?:dv|formal)/|(?:^|/)(?:layers-|ref_)|(?:_DV|-DV|_Formal|-Formal)\.sv$"
)
UNPATCHED_X_RE = re.compile(
    r"Memory\s*\[_(?:R0_addr|RW0_raddr)_d0\]\s*:\s*(?:[0-9]*'bx|'x)\s*;"
)
RAW_MEMORY_ARRAY_RE = re.compile(
    r"(?m)^\s*reg\s+(?:\[[0-9]+:0\]\s+)?Memory\s*\[0:[0-9]+\]\s*;"
)


def sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def archive_filename(version: str, preset: str) -> str:
    return f"ditdah-a3-{version}-{preset}.tar.gz"


def archive_prefix(version: str, preset: str) -> str:
    return f"ditdah-a3-{version}-{preset}"


def discover_presets(preset_dir: Path = PRESET_DIR) -> dict[str, Path]:
    if not preset_dir.is_dir():
        raise FileNotFoundError(f"Missing release preset directory: {preset_dir}")
    found: dict[str, Path] = {}
    for path in sorted(preset_dir.glob("*.json")):
        name = path.stem
        if not PRESET_NAME_RE.fullmatch(name):
            raise ValueError(f"Invalid preset filename: {path.name}")
        found[name] = path
    if not found:
        raise ValueError(f"No preset JSON files found in {preset_dir}")
    return found


def load_preset(path: Path) -> dict[str, Any]:
    raw = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(raw, dict):
        raise ValueError(f"Preset {path.name} must contain a JSON object")
    if "parameters" in raw:
        params = raw["parameters"]
        top = raw.get("top", "DitDahA3")
        preset_name = raw.get("preset", path.stem)
        description = raw.get("description", "")
        expect_rva23 = bool(raw.get("expectRva23", False))
    else:
        params = raw
        top = "DitDahA3Cluster" if raw.get("chiInterconnect") else "DitDahA3"
        preset_name = path.stem
        description = ""
        expect_rva23 = False

    if preset_name != path.stem:
        raise ValueError(f"Preset name {preset_name!r} does not match filename {path.stem!r}")
    if top not in ALLOWED_TOPS:
        raise ValueError(f"Preset {preset_name} has unsupported top module: {top!r}")
    if not isinstance(params, dict):
        raise ValueError(f"Preset {preset_name} parameters must be a JSON object")

    validate_parameters(preset_name, top, params, expect_rva23)
    return {
        "preset": preset_name,
        "path": path,
        "top": top,
        "description": description,
        "expectRva23": expect_rva23,
        "parameters": params,
    }


def validate_parameters(
    preset: str, top: str, params: dict[str, Any], expect_rva23: bool
) -> None:
    unknown = sorted(set(params) - resolve_known_param_keys())
    if unknown:
        raise ValueError(f"Preset {preset} has unknown parameter keys: {unknown}")

    if params.get("enableTrace", False) is not False:
        raise ValueError(f"Preset {preset} must set enableTrace=false")
    if params.get("enableFormalLayers", False) is not False:
        raise ValueError(f"Preset {preset} must set enableFormalLayers=false")

    harts = params.get("hartCount", 1)
    if not isinstance(harts, int) or not (1 <= harts <= 16):
        raise ValueError(f"Preset {preset} hartCount must be 1..16, got {harts!r}")

    for width_key in ("fetchWidth", "decodeWidth", "renameWidth", "retireWidth"):
        if params.get(width_key, 4) != 4:
            raise ValueError(f"Preset {preset} requires {width_key} == 4")

    l1i = params.get("l1IBytes", 32768)
    l1d = params.get("l1DBytes", 32768)
    l2 = params.get("l2CacheBytes", 0)
    l3 = params.get("l3CacheBytes", 0)
    if l1i not in (0, 4096, 16384, 32768, 65536):
        raise ValueError(f"Preset {preset} l1IBytes must be 0, 4096, 16384, 32768, or 65536 (got {l1i})")
    if l3 not in (0, 8192, 65536, 524288, 1048576, 2097152, 4194304, 8388608):
        raise ValueError(f"Preset {preset} l3CacheBytes invalid: {l3}")
    if l1d not in (0, 4096, 32768, 65536):
        raise ValueError(f"Preset {preset} l1DBytes must be 0, 4096, 32768, or 65536 (got {l1d})")
    if l2 not in (0, 8192, 65536, 131072, 262144, 524288):
        raise ValueError(f"Preset {preset} l2CacheBytes invalid: {l2}")
    if params.get("axiDataBits", 128) != 128:
        raise ValueError(f"Preset {preset} requires axiDataBits == 128")

    enable_vec = params.get("enableVector", True)
    vlen = params.get("vectorVlen", 128)
    dlen = params.get("vectorDlen", 128)
    vmem = params.get("vectorMemBits", 128)
    if vlen not in (128, 256, 512) or dlen not in (64, 128, 256, 512) or dlen > vlen:
        raise ValueError(f"Preset {preset} invalid vectorVlen/vectorDlen: {vlen}/{dlen}")
    if vmem not in (64, 128, 256, 512) or vmem > dlen:
        raise ValueError(f"Preset {preset} invalid vectorMemBits: {vmem}")
    if not enable_vec:
        for flag in (
            "enableZvfhmin",
            "enableZvfh",
            "enableZvfbfmin",
            "enableZvfbfwma",
            "enableZvbb",
            "enableZvkt",
        ):
            if params.get(flag, False):
                raise ValueError(f"Preset {preset} sets {flag}=true with enableVector=false")

    chi = params.get("chiInterconnect", False)
    if top == "DitDahA3Cluster" and not chi:
        raise ValueError(f"Preset {preset} uses DitDahA3Cluster without chiInterconnect=true")
    if chi and l1d == 0:
        raise ValueError(f"Preset {preset} chiInterconnect requires l1DBytes > 0")
    if params.get("chiTopology", "Crossbar") not in ("Crossbar", "Ring"):
        raise ValueError(f"Preset {preset} chiTopology must be Crossbar or Ring")
    if not chi:
        if l3 != 0:
            raise ValueError(f"Preset {preset} sets l3CacheBytes > 0 without chiInterconnect=true")
        for flag in ("enableChiSysco", "externalAxi5", "enableCoherentDma"):
            if params.get(flag, False):
                raise ValueError(f"Preset {preset} sets {flag}=true without chiInterconnect=true")
        if params.get("externalChiMode", "None") != "None":
            raise ValueError(f"Preset {preset} sets externalChiMode without chiInterconnect=true")

    if expect_rva23:
        missing = [f for f in RVA23_REQUIRED_FLAGS if params.get(f) is not True]
        if missing:
            raise ValueError(f"Preset {preset} missing RVA23S64 flags: {missing}")
        if params.get("virtualAddressBits") != 48:
            raise ValueError(f"Preset {preset} must set virtualAddressBits=48 for RVA23S64")

    regions = params.get("memoryRegions")
    if regions is not None:
        if not isinstance(regions, list) or not regions:
            raise ValueError(f"Preset {preset} memoryRegions must be a non-empty list")
        pa_limit = 1 << params.get("physicalAddressBits", 48)
        reset_vec = int(params.get("resetVector", 0))
        parsed: list[tuple[int, int, dict[str, Any]]] = []
        in_exec = False
        for idx, reg in enumerate(regions):
            if not isinstance(reg, dict):
                raise ValueError(f"Preset {preset} memoryRegions[{idx}] must be an object")
            bad = sorted(set(reg) - KNOWN_REGION_KEYS)
            if bad:
                raise ValueError(f"Preset {preset} memoryRegions[{idx}] unknown keys: {bad}")
            base = int(reg["base"])
            size = int(reg["size"])
            if base < 0 or (base & 7) != 0 or size <= 0 or (size & 7) != 0:
                raise ValueError(f"Preset {preset} memoryRegions[{idx}] misaligned base/size")
            if base + size > pa_limit:
                raise ValueError(f"Preset {preset} memoryRegions[{idx}] exceeds physicalAddressBits")
            if reg.get("executable", True):
                if (base & 15) != 0 or (size & 15) != 0:
                    raise ValueError(
                        f"Preset {preset} executable memoryRegions[{idx}] must be 16-byte aligned"
                    )
                if not reg.get("device", False) and base <= reset_vec and reset_vec + 4 <= base + size:
                    in_exec = True
            if reg.get("device", False) and (
                reg.get("executable", False)
                or reg.get("atomic", False)
                or reg.get("dataCacheable", False)
            ):
                raise ValueError(f"Preset {preset} device memoryRegions[{idx}] has invalid flags")
            parsed.append((base, size, reg))
        parsed.sort(key=lambda item: item[0])
        for (b0, s0, _), (b1, _, _) in zip(parsed, parsed[1:]):
            if b0 + s0 > b1:
                raise ValueError(f"Preset {preset} has overlapping memoryRegions")
        if not in_exec:
            raise ValueError(f"Preset {preset} resetVector is not inside executable non-device memory")


def validate_rel_path(rel: str) -> None:
    if (
        not rel
        or rel.startswith("/")
        or rel.endswith("/")
        or "\\" in rel
        or any(seg in ("", ".", "..") for seg in rel.split("/"))
        or PurePosixPath(rel).as_posix() != rel
    ):
        raise ValueError(f"Unsafe archive member path: {rel!r}")


def audit_rtl_tree(rtl_dir: Path, top: str, *, require_fpga_replaced: bool) -> list[str]:
    if (rtl_dir / "dv").exists() or (rtl_dir / "formal").exists():
        raise ValueError(f"DV or Formal directory leaked into {rtl_dir}")
    fl_path = rtl_dir / "filelist.f"
    if not fl_path.is_file():
        raise ValueError(f"Missing filelist.f in {rtl_dir}")
    entries = [line.strip() for line in fl_path.read_text(encoding="utf-8").splitlines() if line.strip()]
    if not entries or f"{top}.sv" not in entries:
        raise ValueError(f"filelist.f in {rtl_dir} is missing top module {top}.sv")

    sv_names = sorted(p.name for p in rtl_dir.glob("*.sv"))
    if sorted(entries) != sv_names:
        raise ValueError(f"filelist.f entries do not match emitted .sv files in {rtl_dir}")

    for path in sorted(rtl_dir.rglob("*")):
        if not path.is_file():
            continue
        rel = path.relative_to(rtl_dir).as_posix()
        if FORBIDDEN_FILENAME_RE.search(rel):
            raise ValueError(f"Forbidden DV/Formal file leaked: {rel}")
        text = path.read_text(encoding="utf-8")
        for token in FORBIDDEN_PATH_TOKENS:
            if token in text:
                raise ValueError(f"Private path token {token!r} leaked in {rel}")
        if path.suffix == ".sv":
            if FORBIDDEN_SVA_RE.search(text):
                raise ValueError(f"SVA or bind directive leaked in {rel}")
            if FORBIDDEN_TOKEN_RE.search(text):
                raise ValueError(f"DV/Formal identifier leaked in {rel}")
            if require_fpga_replaced:
                if UNPATCHED_X_RE.search(text):
                    raise ValueError(f"Unpatched behavioral StorageArray X-read in {rel}")
                if RAW_MEMORY_ARRAY_RE.search(text):
                    raise ValueError(f"Unannotated StorageArray reg Memory[...] in {rel}")
    return entries


def collect_bundle_files(bundle_dir: Path) -> dict[str, bytes]:
    collected: dict[str, bytes] = {}
    for path in sorted(bundle_dir.rglob("*")):
        if path.is_dir():
            continue
        if path.is_symlink():
            raise ValueError(f"Symlink not permitted in release bundle directory: {path}")
        rel = path.relative_to(bundle_dir).as_posix()
        validate_rel_path(rel)
        collected[rel] = path.read_bytes()
    return collected


def write_deterministic_tar_gz(
    archive_path: Path, prefix: str, files: dict[str, bytes], mtime: int
) -> None:
    archive_path.parent.mkdir(parents=True, exist_ok=True)
    tmp_path = archive_path.with_suffix(".tar.gz.tmp")
    if tmp_path.exists():
        tmp_path.unlink()
    try:
        with (
            tmp_path.open("wb") as raw_out,
            gzip.GzipFile(fileobj=raw_out, filename="", mode="wb", mtime=mtime) as gz_out,
            tarfile.open(fileobj=gz_out, mode="w", format=tarfile.GNU_FORMAT) as tar,
        ):
            for rel_name in sorted(files):
                data = files[rel_name]
                info = tarfile.TarInfo(f"{prefix}/{rel_name}")
                info.size = len(data)
                info.mode = 0o644
                info.mtime = mtime
                info.uid = 0
                info.gid = 0
                info.uname = ""
                info.gname = ""
                tar.addfile(info, io.BytesIO(data))
        tmp_path.replace(archive_path)
    finally:
        if tmp_path.exists():
            tmp_path.unlink()


def verify_archive(archive_path: Path, version: str, preset_meta: dict[str, Any]) -> dict[str, Any]:
    preset = preset_meta["preset"]
    top = preset_meta["top"]
    prefix = archive_prefix(version, preset)
    extracted: dict[str, bytes] = {}

    with tarfile.open(archive_path, mode="r:gz") as tar:
        members = tar.getmembers()
        if not members:
            raise ValueError(f"Archive {archive_path.name} is empty")
        names = [m.name for m in members]
        if names != sorted(names) or len(names) != len(set(names)):
            raise ValueError(f"Archive {archive_path.name} members are unsorted or duplicated")
        for member in members:
            if not member.isfile() or member.issym() or member.islnk():
                raise ValueError(f"Non-regular member in {archive_path.name}: {member.name}")
            if not member.name.startswith(prefix + "/"):
                raise ValueError(f"Archive member outside {prefix}/: {member.name}")
            if member.uid != 0 or member.gid != 0 or member.mode != 0o644:
                raise ValueError(f"Non-deterministic tar metadata on {member.name}")
            rel = member.name[len(prefix) + 1 :]
            validate_rel_path(rel)
            if FORBIDDEN_FILENAME_RE.search(rel):
                raise ValueError(f"Forbidden DV/Formal file in archive: {rel}")
            fh = tar.extractfile(member)
            if fh is None:
                raise ValueError(f"Failed to read archive member: {member.name}")
            extracted[rel] = fh.read()

    for required in ("LICENSE", "REUSE.toml", "manifest.json", "rtl/filelist.f", f"rtl/{top}.sv"):
        if required not in extracted:
            raise ValueError(f"Archive {archive_path.name} missing required file: {required}")

    manifest = json.loads(extracted["manifest.json"].decode("utf-8"))
    if (
        manifest.get("version") != version
        or manifest.get("preset") != preset
        or manifest.get("top") != top
    ):
        raise ValueError(f"Manifest metadata mismatch in {archive_path.name}")

    expected_files = {
        rel: sha256_bytes(data) for rel, data in sorted(extracted.items()) if rel != "manifest.json"
    }
    if manifest.get("files") != expected_files:
        raise ValueError(f"Manifest file SHA-256 mismatch in {archive_path.name}")

    skip_fpga = bool(manifest.get("skipFpga", False))
    if not skip_fpga:
        for required in (
            "rtl_fpga/filelist.f",
            f"rtl_fpga/{top}.sv",
            "rtl_fpga/fpga_memory_manifest.json",
        ):
            if required not in extracted:
                raise ValueError(f"Archive {archive_path.name} missing FPGA file: {required}")

    for rel, data in sorted(extracted.items()):
        text = data.decode("utf-8")
        for token in FORBIDDEN_PATH_TOKENS:
            if token in text:
                raise ValueError(f"Private path token {token!r} leaked in archive member {rel}")
        if rel.endswith(".sv"):
            if FORBIDDEN_SVA_RE.search(text):
                raise ValueError(f"SVA or bind directive leaked in archive member {rel}")
            if FORBIDDEN_TOKEN_RE.search(text):
                raise ValueError(f"DV/Formal identifier leaked in archive member {rel}")
            if rel.startswith("rtl_fpga/"):
                if UNPATCHED_X_RE.search(text) or RAW_MEMORY_ARRAY_RE.search(text):
                    raise ValueError(f"Raw behavioral StorageArray leaked in {rel}")

    return manifest


def git_commit_sha() -> str:
    try:
        return subprocess.check_output(
            ["git", "rev-parse", "HEAD"], cwd=REPO_ROOT, text=True
        ).strip()
    except (OSError, subprocess.CalledProcessError):
        return "0" * 40


def build_rtl_command(top: str, config_path: Path, out_dir: Path) -> list[str]:
    exe = shutil.which("build-ditdah-a3")
    base = [exe] if exe else [sys.executable, str(REPO_ROOT / "scripts" / "build_rtl.py")]
    return [
        *base,
        "--top",
        top,
        "--config",
        str(config_path),
        "--no-trace",
        "--no-formal-layers",
        "--output",
        str(out_dir),
    ]


def fpga_replace_command(rtl_dir: Path, fpga_dir: Path) -> list[str]:
    return [
        sys.executable,
        "-B",
        str(REPO_ROOT / "scripts" / "replace_memories_fpga.py"),
        "--input",
        str(rtl_dir),
        "--output",
        str(fpga_dir),
    ]


def package_preset(
    preset_meta: dict[str, Any],
    version: str,
    output_dir: Path,
    *,
    skip_fpga: bool,
    mtime: int,
    commit: str,
) -> Path:
    preset = preset_meta["preset"]
    top = preset_meta["top"]
    cfg_path = preset_meta["path"]
    out_archive = output_dir / archive_filename(version, preset)

    with tempfile.TemporaryDirectory(prefix=f"ditdah-a3-pkg-{preset}-") as tmp:
        bundle_dir = Path(tmp) / archive_prefix(version, preset)
        rtl_dir = bundle_dir / "rtl"
        fpga_dir = bundle_dir / "rtl_fpga"
        bundle_dir.mkdir(parents=True, exist_ok=True)

        subprocess.run(
            build_rtl_command(top, cfg_path, rtl_dir),
            cwd=REPO_ROOT,
            check=True,
        )
        rtl_entries = audit_rtl_tree(rtl_dir, top, require_fpga_replaced=False)

        fpga_manifest: dict[str, Any] | None = None
        if not skip_fpga:
            subprocess.run(
                fpga_replace_command(rtl_dir, fpga_dir),
                cwd=REPO_ROOT,
                check=True,
            )
            fpga_manifest_path = fpga_dir / "fpga_memory_manifest.json"
            fpga_manifest = json.loads(fpga_manifest_path.read_text(encoding="utf-8"))
            fpga_manifest.pop("inputDir", None)
            fpga_manifest_path.write_text(
                json.dumps(fpga_manifest, indent=2, sort_keys=True) + "\n",
                encoding="utf-8",
            )
            audit_rtl_tree(fpga_dir, top, require_fpga_replaced=True)

        shutil.copy2(REPO_ROOT / "LICENSE", bundle_dir / "LICENSE")
        shutil.copy2(REPO_ROOT / "REUSE.toml", bundle_dir / "REUSE.toml")
        licenses_dst = bundle_dir / "LICENSES"
        licenses_dst.mkdir(parents=True, exist_ok=True)
        shutil.copy2(REPO_ROOT / "LICENSES" / "MIT.txt", licenses_dst / "MIT.txt")
        if "DitDahA3FloatLibrary.sv" in rtl_entries:
            shutil.copy2(
                REPO_ROOT / "LICENSES" / "BSD-3-Clause.txt",
                licenses_dst / "BSD-3-Clause.txt",
            )

        files = collect_bundle_files(bundle_dir)
        file_hashes = {rel: sha256_bytes(data) for rel, data in sorted(files.items())}

        manifest: dict[str, Any] = {
            "product": "DitDah-A3",
            "schemaVersion": 1,
            "version": version,
            "preset": preset,
            "description": preset_meta["description"],
            "top": top,
            "gitCommit": commit,
            "skipFpga": skip_fpga,
            "files": file_hashes,
            "fpgaMemoryManifest": fpga_manifest,
            "storageArrayContract": {
                "fpga": (
                    "rtl_fpga/ replaces CIRCT behavioral StorageArray modules with READ_FIRST "
                    "FPGA-safe wrappers tracked in rtl_fpga/fpga_memory_manifest.json."
                ),
                "asic": (
                    "ASIC synthesis flows must replace every StorageArray in rtl/ with "
                    "matching-port foundry SRAM compiler wrappers."
                ),
            },
        }
        files["manifest.json"] = (
            json.dumps(manifest, indent=2, sort_keys=True) + "\n"
        ).encode("utf-8")

        write_deterministic_tar_gz(out_archive, archive_prefix(version, preset), files, mtime)

    verify_archive(out_archive, version, preset_meta)
    return out_archive


def write_sha256sums(output_dir: Path, version: str) -> Path:
    archives = sorted(output_dir.glob(f"ditdah-a3-{version}-*.tar.gz"))
    if not archives:
        raise FileNotFoundError(f"No archives matching ditdah-a3-{version}-*.tar.gz in {output_dir}")
    lines = [f"{sha256_bytes(path.read_bytes())}  {path.name}\n" for path in archives]
    sums_path = output_dir / "SHA256SUMS"
    sums_path.write_text("".join(lines), encoding="utf-8")
    return sums_path


def main() -> int:
    presets_map = discover_presets()
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--preset",
        default="all",
        choices=["all", *sorted(presets_map)],
        help="Scenario preset name or 'all'",
    )
    parser.add_argument(
        "--version",
        default=None,
        help="Release version tag (e.g. v0.1.0)",
    )
    parser.add_argument(
        "--output",
        type=Path,
        default=REPO_ROOT / "result" / "release",
        help="Output directory for archives and SHA256SUMS",
    )
    parser.add_argument(
        "--skip-fpga",
        action="store_true",
        help="Skip FPGA StorageArray memory replacement (omit rtl_fpga/)",
    )
    parser.add_argument(
        "--mtime",
        type=int,
        default=int(os.environ.get("SOURCE_DATE_EPOCH", "0")),
        help="Unix timestamp for deterministic tar/gzip headers (default: SOURCE_DATE_EPOCH or 0)",
    )
    parser.add_argument(
        "--list",
        action="store_true",
        help="List validated release presets and exit",
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="Validate preset configs and print planned packaging actions without running builds",
    )
    parser.add_argument(
        "--verify-archives",
        action="store_true",
        help="Verify existing archives in --output and regenerate SHA256SUMS",
    )
    args = parser.parse_args()

    loaded = {name: load_preset(path) for name, path in presets_map.items()}

    if args.list:
        for name in sorted(loaded):
            meta = loaded[name]
            harts = meta["parameters"].get("hartCount", 1)
            print(f"{name:22s} top={meta['top']:15s} harts={harts:<2d} {meta['description']}")
        return 0

    version = args.version or ("v0.0.0" if args.dry_run else None)
    if not version or not VERSION_RE.fullmatch(version):
        parser.error("--version must match vMAJOR.MINOR.PATCH (optional -prerelease)")

    selected_names = sorted(loaded) if args.preset == "all" else [args.preset]
    output_dir = args.output.resolve()

    if args.dry_run:
        for name in selected_names:
            meta = loaded[name]
            archive = output_dir / archive_filename(version, name)
            print(f"[dry-run] preset={name} top={meta['top']} archive={archive.name}")
            print(
                f"  rtl:  build-ditdah-a3 --top {meta['top']} "
                f"--config configs/release/{name}.json --no-trace --no-formal-layers"
            )
            if not args.skip_fpga:
                print("  fpga: python3 scripts/replace_memories_fpga.py --input <bundle>/rtl --output <bundle>/rtl_fpga")
        print(f"[dry-run] Validated {len(selected_names)} preset(s) for {version}")
        return 0

    if args.verify_archives:
        for name in selected_names:
            meta = loaded[name]
            archive = output_dir / archive_filename(version, name)
            if not archive.is_file():
                raise FileNotFoundError(f"Missing expected archive: {archive}")
            verify_archive(archive, version, meta)
            print(f"Verified {archive.name} ({sha256_bytes(archive.read_bytes())})", flush=True)
        sums_path = write_sha256sums(output_dir, version)
        print(f"Wrote {sums_path.name} for {len(selected_names)} archive(s)", flush=True)
        return 0

    commit = git_commit_sha()
    output_dir.mkdir(parents=True, exist_ok=True)
    for name in selected_names:
        archive = package_preset(
            loaded[name],
            version,
            output_dir,
            skip_fpga=args.skip_fpga,
            mtime=args.mtime,
            commit=commit,
        )
        print(f"Packaged and verified {archive.name} ({sha256_bytes(archive.read_bytes())})", flush=True)

    sums_path = write_sha256sums(output_dir, version)
    print(f"Wrote {sums_path.name}", flush=True)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
