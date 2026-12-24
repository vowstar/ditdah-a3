#!/usr/bin/env python3
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
"""Unit tests for DitDah-A3 release packaging, audits, manifests, and workflow contracts."""

from __future__ import annotations

import gzip
import io
import json
from pathlib import Path
import re
import sys
import tarfile
import tempfile
import unittest
from unittest.mock import patch

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT / "scripts"))
import package_release  # noqa: E402

EXPECTED_PRESETS = (
    "minimal-1c-rv64gc",
    "rva23-1c-axi4-v128",
    "rva23-4c-chi-v128",
    "rva23-8c-chi-v256",
)


def make_clean_sv(top: str, *, fpga_replaced: bool = False) -> bytes:
    mem_decl = (
        '  (* ram_style = "block", rw_addr_collision = "yes" *) reg [63:0] Memory[0:63];\n'
        if fpga_replaced
        else ""
    )
    return (
        f"module {top}(\n"
        "  input clock,\n"
        "  input reset,\n"
        "  output status_busy\n"
        ");\n"
        f"{mem_decl}"
        "  assign status_busy = 1'b0;\n"
        "endmodule\n"
    ).encode("utf-8")


def make_valid_bundle_files(
    preset_meta: dict,
    *,
    version: str = "v0.1.0",
    skip_fpga: bool = False,
    with_hardfloat: bool = False,
    commit: str = "1" * 40,
) -> dict[str, bytes]:
    top = preset_meta["top"]
    preset = preset_meta["preset"]

    rtl_sv: dict[str, bytes] = {f"{top}.sv": make_clean_sv(top, fpga_replaced=False)}
    fpga_sv: dict[str, bytes] = {f"{top}.sv": make_clean_sv(top, fpga_replaced=True)}
    if with_hardfloat:
        hf = b"module HardFloatStub(input a, output y); assign y = a; endmodule\n"
        rtl_sv["DitDahA3FloatLibrary.sv"] = hf
        fpga_sv["DitDahA3FloatLibrary.sv"] = hf

    files: dict[str, bytes] = {
        "LICENSE": (REPO_ROOT / "LICENSE").read_bytes(),
        "REUSE.toml": (REPO_ROOT / "REUSE.toml").read_bytes(),
        "LICENSES/MIT.txt": (REPO_ROOT / "LICENSES" / "MIT.txt").read_bytes(),
    }
    if with_hardfloat:
        files["LICENSES/BSD-3-Clause.txt"] = (REPO_ROOT / "LICENSES" / "BSD-3-Clause.txt").read_bytes()

    for name, data in sorted(rtl_sv.items()):
        files[f"rtl/{name}"] = data
    files["rtl/filelist.f"] = ("\n".join(sorted(rtl_sv)) + "\n").encode("utf-8")

    fpga_manifest = None
    if not skip_fpga:
        for name, data in sorted(fpga_sv.items()):
            files[f"rtl_fpga/{name}"] = data
        files["rtl_fpga/filelist.f"] = ("\n".join(sorted(fpga_sv)) + "\n").encode("utf-8")
        fpga_manifest = {
            "l2L3Style": "block",
            "replaced": [
                {"depth": 64, "file": f"{top}.sv", "kind": "sdp", "style": "block"}
            ],
            "replacedCount": 1,
            "shallowLimit": 32,
            "totalFiles": len(fpga_sv),
        }
        files["rtl_fpga/fpga_memory_manifest.json"] = (
            json.dumps(fpga_manifest, indent=2, sort_keys=True) + "\n"
        ).encode("utf-8")

    file_hashes = {rel: package_release.sha256_bytes(data) for rel, data in sorted(files.items())}
    manifest = {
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
    files["manifest.json"] = (json.dumps(manifest, indent=2, sort_keys=True) + "\n").encode("utf-8")
    return files


class PresetSpecTests(unittest.TestCase):
    def setUp(self) -> None:
        self.presets = package_release.discover_presets()
        self.loaded = {name: package_release.load_preset(path) for name, path in self.presets.items()}

    def test_exact_four_presets_and_archive_names(self) -> None:
        self.assertEqual(tuple(sorted(self.presets)), EXPECTED_PRESETS)
        for name in EXPECTED_PRESETS:
            self.assertEqual(
                package_release.archive_filename("v0.1.0", name),
                f"ditdah-a3-v0.1.0-{name}.tar.gz",
            )
            self.assertEqual(
                package_release.archive_prefix("v0.1.0", name),
                f"ditdah-a3-v0.1.0-{name}",
            )
        self.assertIsNotNone(package_release.VERSION_RE.fullmatch("v0.1.0"))
        self.assertIsNotNone(package_release.VERSION_RE.fullmatch("v1.2.3-rc.1"))
        self.assertIsNone(package_release.VERSION_RE.fullmatch("0.1.0"))
        self.assertIsNone(package_release.VERSION_RE.fullmatch("v01.0.0"))

    def test_all_presets_disable_trace_formal_and_debug(self) -> None:
        for name, meta in self.loaded.items():
            params = meta["parameters"]
            self.assertIs(params.get("enableTrace"), False, f"{name} must set enableTrace=false")
            self.assertIs(
                params.get("enableFormalLayers"),
                False,
                f"{name} must set enableFormalLayers=false",
            )
            self.assertIs(params.get("enableDebug", False), False, f"{name} must keep enableDebug=false")
            if params.get("hartCount", 1) > 1:
                self.assertEqual(meta["top"], "DitDahA3Cluster")
                self.assertTrue(params.get("chiInterconnect"))
            else:
                self.assertEqual(meta["top"], "DitDahA3")
                self.assertFalse(params.get("chiInterconnect"))

    def test_rva23_presets_declare_all_mandatory_flags_and_sv48(self) -> None:
        for name, meta in self.loaded.items():
            params = meta["parameters"]
            if name == "minimal-1c-rv64gc":
                self.assertFalse(meta["expectRva23"])
                self.assertFalse(params["enableVector"])
                self.assertFalse(params["enableHypervisor"])
            else:
                self.assertTrue(meta["expectRva23"], name)
                self.assertEqual(params["virtualAddressBits"], 48, name)
                for flag in package_release.RVA23_REQUIRED_FLAGS:
                    self.assertIs(params.get(flag), True, f"{name} missing {flag}=true")

    def test_validate_parameters_negative_controls(self) -> None:
        base = json.loads(json.dumps(self.loaded["rva23-4c-chi-v128"]["parameters"]))
        package_release.validate_parameters("rva23-4c-chi-v128", "DitDahA3Cluster", base, True)

        bad_unknown = dict(base, nonexistentKnob=1)
        with self.assertRaisesRegex(ValueError, "unknown parameter keys"):
            package_release.validate_parameters("test", "DitDahA3Cluster", bad_unknown, True)

        bad_trace = dict(base, enableTrace=True)
        with self.assertRaisesRegex(ValueError, "enableTrace=false"):
            package_release.validate_parameters("test", "DitDahA3Cluster", bad_trace, True)

        bad_formal = dict(base, enableFormalLayers=True)
        with self.assertRaisesRegex(ValueError, "enableFormalLayers=false"):
            package_release.validate_parameters("test", "DitDahA3Cluster", bad_formal, True)

        bad_rva23 = dict(base, enableZvbb=False)
        with self.assertRaisesRegex(ValueError, "missing RVA23S64 flags"):
            package_release.validate_parameters("test", "DitDahA3Cluster", bad_rva23, True)

        bad_va = dict(base, virtualAddressBits=39)
        with self.assertRaisesRegex(ValueError, "virtualAddressBits=48"):
            package_release.validate_parameters("test", "DitDahA3Cluster", bad_va, True)

        bad_cluster = dict(base, chiInterconnect=False)
        with self.assertRaisesRegex(ValueError, "without chiInterconnect=true"):
            package_release.validate_parameters("test", "DitDahA3Cluster", bad_cluster, True)

        bad_overlap = json.loads(json.dumps(base))
        bad_overlap["memoryRegions"].append(dict(bad_overlap["memoryRegions"][0]))
        with self.assertRaisesRegex(ValueError, "overlapping memoryRegions"):
            package_release.validate_parameters("test", "DitDahA3Cluster", bad_overlap, True)

        bad_rv = dict(base, resetVector="0")
        with self.assertRaisesRegex(ValueError, "resetVector"):
            package_release.validate_parameters("test", "DitDahA3Cluster", bad_rv, True)


class AuditRtlTreeTests(unittest.TestCase):
    def _write_rtl_tree(self, rtl_dir: Path, top: str, *, fpga_replaced: bool = False) -> None:
        rtl_dir.mkdir(parents=True, exist_ok=True)
        (rtl_dir / f"{top}.sv").write_bytes(make_clean_sv(top, fpga_replaced=fpga_replaced))
        (rtl_dir / "filelist.f").write_text(f"{top}.sv\n", encoding="utf-8")

    def test_clean_rtl_and_fpga_trees_pass(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            rtl_dir = Path(td) / "rtl"
            fpga_dir = Path(td) / "rtl_fpga"
            self._write_rtl_tree(rtl_dir, "DitDahA3", fpga_replaced=False)
            self._write_rtl_tree(fpga_dir, "DitDahA3", fpga_replaced=True)
            self.assertEqual(
                package_release.audit_rtl_tree(rtl_dir, "DitDahA3", require_fpga_replaced=False),
                ["DitDahA3.sv"],
            )
            self.assertEqual(
                package_release.audit_rtl_tree(fpga_dir, "DitDahA3", require_fpga_replaced=True),
                ["DitDahA3.sv"],
            )

    def test_dv_formal_dirs_and_filelist_mismatches_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            for leak_dir in ("dv", "formal"):
                d = Path(td) / f"case_{leak_dir}"
                self._write_rtl_tree(d, "DitDahA3")
                (d / leak_dir).mkdir()
                with self.subTest(leak_dir=leak_dir):
                    with self.assertRaisesRegex(ValueError, "DV or Formal directory"):
                        package_release.audit_rtl_tree(d, "DitDahA3", require_fpga_replaced=False)

            d_extra = Path(td) / "extra_sv"
            self._write_rtl_tree(d_extra, "DitDahA3")
            (d_extra / "Extra.sv").write_text("module Extra; endmodule\n", encoding="utf-8")
            with self.assertRaisesRegex(ValueError, "filelist.f entries do not match"):
                package_release.audit_rtl_tree(d_extra, "DitDahA3", require_fpga_replaced=False)

    def test_private_paths_sva_and_raw_storage_array_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            for idx, token in enumerate(package_release.FORBIDDEN_PATH_TOKENS):
                d = Path(td) / f"path_{idx}"
                self._write_rtl_tree(d, "DitDahA3")
                sv = d / "DitDahA3.sv"
                sv.write_text(sv.read_text(encoding="utf-8") + f"// {token}leak\n", encoding="utf-8")
                with self.subTest(token=token):
                    with self.assertRaisesRegex(ValueError, "Private path token"):
                        package_release.audit_rtl_tree(d, "DitDahA3", require_fpga_replaced=False)

            for idx, directive in enumerate(
                ("assert property (1);", "assume property (1);", "cover property (1);", "bind DitDahA3 Foo u();")
            ):
                d = Path(td) / f"sva_{idx}"
                self._write_rtl_tree(d, "DitDahA3")
                sv = d / "DitDahA3.sv"
                sv.write_text(
                    sv.read_text(encoding="utf-8").replace("endmodule", f"  {directive}\nendmodule"),
                    encoding="utf-8",
                )
                with self.subTest(directive=directive):
                    with self.assertRaisesRegex(ValueError, "SVA or bind directive"):
                        package_release.audit_rtl_tree(d, "DitDahA3", require_fpga_replaced=False)

            for idx, snippet in enumerate(
                (
                    "  reg [63:0] Memory[0:31];\n",
                    "  assign R0_data = _R0_en_d0 ? Memory[_R0_addr_d0] : 64'bx;\n",
                )
            ):
                d = Path(td) / f"mem_{idx}"
                self._write_rtl_tree(d, "DitDahA3")
                sv = d / "DitDahA3.sv"
                sv.write_text(
                    sv.read_text(encoding="utf-8").replace("endmodule", snippet + "endmodule"),
                    encoding="utf-8",
                )
                with self.subTest(snippet=snippet.strip()):
                    with self.assertRaisesRegex(ValueError, "StorageArray"):
                        package_release.audit_rtl_tree(d, "DitDahA3", require_fpga_replaced=True)


class ArchiveAndManifestTests(unittest.TestCase):
    def setUp(self) -> None:
        presets = package_release.discover_presets()
        self.minimal = package_release.load_preset(presets["minimal-1c-rv64gc"])
        self.cluster = package_release.load_preset(presets["rva23-4c-chi-v128"])

    def test_deterministic_tar_gz_and_archive_verification(self) -> None:
        files = make_valid_bundle_files(self.minimal, with_hardfloat=True)
        with tempfile.TemporaryDirectory() as td:
            p1 = Path(td) / "a.tar.gz"
            p2 = Path(td) / "b.tar.gz"
            prefix = package_release.archive_prefix("v0.1.0", self.minimal["preset"])
            package_release.write_deterministic_tar_gz(p1, prefix, files, mtime=0)
            package_release.write_deterministic_tar_gz(
                p2, prefix, dict(reversed(list(files.items()))), mtime=0
            )
            self.assertEqual(p1.read_bytes(), p2.read_bytes())

            manifest = package_release.verify_archive(p1, "v0.1.0", self.minimal)
            self.assertEqual(manifest["product"], "DitDah-A3")
            self.assertEqual(manifest["preset"], "minimal-1c-rv64gc")
            self.assertEqual(manifest["top"], "DitDahA3")
            self.assertFalse(manifest["skipFpga"])
            self.assertIn("rtl_fpga/fpga_memory_manifest.json", manifest["files"])
            self.assertIn("LICENSES/BSD-3-Clause.txt", manifest["files"])

    def test_skip_fpga_archive_verifies(self) -> None:
        files = make_valid_bundle_files(self.cluster, skip_fpga=True)
        with tempfile.TemporaryDirectory() as td:
            arc = Path(td) / "skip.tar.gz"
            prefix = package_release.archive_prefix("v0.1.0", self.cluster["preset"])
            package_release.write_deterministic_tar_gz(arc, prefix, files, mtime=0)
            manifest = package_release.verify_archive(arc, "v0.1.0", self.cluster)
            self.assertTrue(manifest["skipFpga"])

    def test_negative_control_tampered_file_and_missing_members_rejected(self) -> None:
        files = make_valid_bundle_files(self.minimal)
        prefix = package_release.archive_prefix("v0.1.0", self.minimal["preset"])
        with tempfile.TemporaryDirectory() as td:
            # Tamper 1 byte in rtl/DitDahA3.sv without updating manifest.json
            tampered = dict(files)
            tampered["rtl/DitDahA3.sv"] = tampered["rtl/DitDahA3.sv"] + b"// tamper\n"
            t_arc = Path(td) / "tamper.tar.gz"
            package_release.write_deterministic_tar_gz(t_arc, prefix, tampered, mtime=0)
            with self.assertRaisesRegex(ValueError, "SHA-256 mismatch"):
                package_release.verify_archive(t_arc, "v0.1.0", self.minimal)

            # Tamper manifest metadata (wrong version)
            bad_meta = dict(files)
            mf = json.loads(bad_meta["manifest.json"].decode("utf-8"))
            mf["version"] = "v9.9.9"
            bad_meta["manifest.json"] = (json.dumps(mf, indent=2, sort_keys=True) + "\n").encode("utf-8")
            m_arc = Path(td) / "badmeta.tar.gz"
            package_release.write_deterministic_tar_gz(m_arc, prefix, bad_meta, mtime=0)
            with self.assertRaisesRegex(ValueError, "Manifest metadata mismatch"):
                package_release.verify_archive(m_arc, "v0.1.0", self.minimal)

            # Missing required files (including LICENSE, REUSE.toml, fpga_memory_manifest.json)
            for missing_rel, expected_err in (
                ("LICENSE", "missing required file"),
                ("REUSE.toml", "missing required file"),
                ("rtl/filelist.f", "missing required file"),
                ("rtl_fpga/fpga_memory_manifest.json", "missing FPGA file"),
            ):
                dropped = dict(files)
                del dropped[missing_rel]
                mf = json.loads(dropped["manifest.json"].decode("utf-8"))
                mf["files"].pop(missing_rel, None)
                dropped["manifest.json"] = (json.dumps(mf, indent=2, sort_keys=True) + "\n").encode("utf-8")
                d_arc = Path(td) / f"drop_{missing_rel.replace('/', '_')}.tar.gz"
                package_release.write_deterministic_tar_gz(d_arc, prefix, dropped, mtime=0)
                with self.subTest(missing_rel=missing_rel):
                    with self.assertRaisesRegex(ValueError, expected_err):
                        package_release.verify_archive(d_arc, "v0.1.0", self.minimal)

    def test_non_regular_unsorted_bad_mode_and_raw_memory_in_archive_rejected(self) -> None:
        files = make_valid_bundle_files(self.minimal)
        prefix = package_release.archive_prefix("v0.1.0", self.minimal["preset"])
        with tempfile.TemporaryDirectory() as td:
            # Symlink member
            sym_arc = Path(td) / "sym.tar.gz"
            with sym_arc.open("wb") as raw, gzip.GzipFile(fileobj=raw, filename="", mode="wb", mtime=0) as gz:
                with tarfile.open(fileobj=gz, mode="w", format=tarfile.GNU_FORMAT) as tar:
                    sym = tarfile.TarInfo(f"{prefix}/link")
                    sym.type = tarfile.SYMTYPE
                    sym.linkname = "/etc/passwd"
                    tar.addfile(sym)
            with self.assertRaisesRegex(ValueError, "Non-regular member"):
                package_release.verify_archive(sym_arc, "v0.1.0", self.minimal)

            # Non-0644 mode
            mode_arc = Path(td) / "badmode.tar.gz"
            with mode_arc.open("wb") as raw, gzip.GzipFile(fileobj=raw, filename="", mode="wb", mtime=0) as gz:
                with tarfile.open(fileobj=gz, mode="w", format=tarfile.GNU_FORMAT) as tar:
                    for rel in sorted(files):
                        data = files[rel]
                        info = tarfile.TarInfo(f"{prefix}/{rel}")
                        info.size = len(data)
                        info.mode = 0o755 if rel == "LICENSE" else 0o644
                        info.mtime = 0
                        info.uid = 0
                        info.gid = 0
                        tar.addfile(info, io.BytesIO(data))
            with self.assertRaisesRegex(ValueError, "Non-deterministic tar metadata"):
                package_release.verify_archive(mode_arc, "v0.1.0", self.minimal)

            # Raw StorageArray inside rtl_fpga/
            raw_mem = dict(files)
            raw_mem["rtl_fpga/DitDahA3.sv"] = raw_mem["rtl_fpga/DitDahA3.sv"].replace(
                b"endmodule", b"  reg [63:0] Memory[0:31];\nendmodule"
            )
            mf = json.loads(raw_mem["manifest.json"].decode("utf-8"))
            mf["files"]["rtl_fpga/DitDahA3.sv"] = package_release.sha256_bytes(raw_mem["rtl_fpga/DitDahA3.sv"])
            raw_mem["manifest.json"] = (json.dumps(mf, indent=2, sort_keys=True) + "\n").encode("utf-8")
            mem_arc = Path(td) / "rawmem.tar.gz"
            package_release.write_deterministic_tar_gz(mem_arc, prefix, raw_mem, mtime=0)
            with self.assertRaisesRegex(ValueError, "Raw behavioral StorageArray"):
                package_release.verify_archive(mem_arc, "v0.1.0", self.minimal)


class PackagingAndChecksumsTests(unittest.TestCase):
    def setUp(self) -> None:
        self.presets = package_release.discover_presets()
        self.loaded = {name: package_release.load_preset(path) for name, path in self.presets.items()}

    def test_write_sha256sums_and_tamper_detection(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            out_dir = Path(td)
            with self.assertRaises(FileNotFoundError):
                package_release.write_sha256sums(out_dir, "v0.1.0")

            for name in EXPECTED_PRESETS:
                meta = self.loaded[name]
                files = make_valid_bundle_files(meta, version="v0.1.0")
                arc = out_dir / package_release.archive_filename("v0.1.0", name)
                package_release.write_deterministic_tar_gz(
                    arc, package_release.archive_prefix("v0.1.0", name), files, mtime=0
                )

            sums_path = package_release.write_sha256sums(out_dir, "v0.1.0")
            lines = sums_path.read_text(encoding="utf-8").splitlines()
            self.assertEqual(len(lines), len(EXPECTED_PRESETS))
            parsed: dict[str, str] = {}
            for line in lines:
                digest, fname = line.split("  ", 1)
                self.assertRegex(digest, r"^[0-9a-f]{64}$")
                parsed[fname] = digest
                self.assertEqual(digest, package_release.sha256_bytes((out_dir / fname).read_bytes()))
            self.assertEqual(
                list(parsed.keys()),
                sorted(package_release.archive_filename("v0.1.0", n) for n in EXPECTED_PRESETS),
            )

            # Negative control: flipping 1 byte breaks SHA256SUMS match
            first_name = next(iter(parsed))
            first_path = out_dir / first_name
            orig = first_path.read_bytes()
            first_path.write_bytes(orig[:-1] + bytes([orig[-1] ^ 0xFF]))
            self.assertNotEqual(
                package_release.sha256_bytes(first_path.read_bytes()),
                parsed[first_name],
            )

    def test_package_preset_mocked_pipeline_and_license_bundling(self) -> None:
        meta = self.loaded["minimal-1c-rv64gc"]
        for with_hardfloat in (False, True):
            with self.subTest(with_hardfloat=with_hardfloat), tempfile.TemporaryDirectory() as td:
                out_dir = Path(td) / "out"

                def fake_run(cmd: list[str], *, cwd: Path, check: bool) -> None:
                    self.assertTrue(check)
                    out_arg = Path(cmd[cmd.index("--output") + 1])
                    out_arg.mkdir(parents=True, exist_ok=True)
                    if "replace_memories_fpga.py" in " ".join(cmd):
                        svs = {"DitDahA3.sv": make_clean_sv("DitDahA3", fpga_replaced=True)}
                        if with_hardfloat:
                            svs["DitDahA3FloatLibrary.sv"] = b"module HardFloatStub; endmodule\n"
                        for k, v in svs.items():
                            (out_arg / k).write_bytes(v)
                        (out_arg / "filelist.f").write_text("\n".join(sorted(svs)) + "\n", encoding="utf-8")
                        # Include inputDir to confirm package_preset strips it
                        fpga_mf = {
                            "inputDir": "/tmp/should-be-stripped",
                            "totalFiles": len(svs),
                            "replacedCount": 1,
                            "shallowLimit": 32,
                            "l2L3Style": "block",
                            "replaced": [
                                {"file": "DitDahA3.sv", "kind": "sdp", "depth": 64, "style": "block"}
                            ],
                        }
                        (out_arg / "fpga_memory_manifest.json").write_text(
                            json.dumps(fpga_mf, indent=2) + "\n", encoding="utf-8"
                        )
                    else:
                        svs = {"DitDahA3.sv": make_clean_sv("DitDahA3", fpga_replaced=False)}
                        if with_hardfloat:
                            svs["DitDahA3FloatLibrary.sv"] = b"module HardFloatStub; endmodule\n"
                        for k, v in svs.items():
                            (out_arg / k).write_bytes(v)
                        (out_arg / "filelist.f").write_text("\n".join(sorted(svs)) + "\n", encoding="utf-8")

                with patch.object(package_release.subprocess, "run", side_effect=fake_run):
                    arc = package_release.package_preset(
                        meta,
                        "v0.2.0",
                        out_dir,
                        skip_fpga=False,
                        mtime=0,
                        commit="a" * 40,
                    )

                manifest = package_release.verify_archive(arc, "v0.2.0", meta)
                self.assertEqual(manifest["gitCommit"], "a" * 40)
                self.assertNotIn("inputDir", manifest["fpgaMemoryManifest"])
                self.assertIn("LICENSE", manifest["files"])
                self.assertIn("REUSE.toml", manifest["files"])
                self.assertIn("LICENSES/MIT.txt", manifest["files"])
                if with_hardfloat:
                    self.assertIn("LICENSES/BSD-3-Clause.txt", manifest["files"])
                else:
                    self.assertNotIn("LICENSES/BSD-3-Clause.txt", manifest["files"])


class WorkflowAndReuseContractTests(unittest.TestCase):
    def test_release_workflow_pins_actions_and_lists_all_presets(self) -> None:
        workflow = (REPO_ROOT / ".github" / "workflows" / "release.yml").read_text(encoding="utf-8")
        uses = re.findall(r"uses:\s*([^\s#]+)", workflow)
        self.assertTrue(uses)
        for ref in uses:
            self.assertRegex(ref, r"^[^@]+@[0-9a-f]{40}$", f"Unpinned Action reference: {ref}")
        self.assertIn("persist-credentials: false", workflow)
        self.assertIn("reuse lint", workflow)
        self.assertIn("scripts/package_release.py", workflow)
        for name in EXPECTED_PRESETS:
            self.assertIn(f"- {name}", workflow)

    def test_repo_license_and_reuse_files_present(self) -> None:
        for rel in ("LICENSE", "REUSE.toml", "LICENSES/MIT.txt", "LICENSES/BSD-3-Clause.txt"):
            self.assertTrue((REPO_ROOT / rel).is_file(), f"Missing required license file: {rel}")
        reuse_toml = (REPO_ROOT / "REUSE.toml").read_text(encoding="utf-8")
        self.assertIn("configs/release/*.json", reuse_toml)
        pkg_src = (REPO_ROOT / "scripts" / "package_release.py").read_text(encoding="utf-8")
        self.assertIn("SPDX-License-" "Identifier: MIT", pkg_src)


if __name__ == "__main__":
    unittest.main()
