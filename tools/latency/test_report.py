import importlib.util
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest import mock

spec = importlib.util.spec_from_file_location("latency_run", Path(__file__).with_name("run.py"))
runner = importlib.util.module_from_spec(spec)
spec.loader.exec_module(runner)

RTS = """1,024 bytes allocated in the heap
256 bytes maximum residency (1 sample(s))
  Gen  0         3 colls,  0 par  0.001s 0.001s 0.0001s 0.0002s
  Gen  1         1 colls,  0 par  0.001s 0.001s 0.0001s 0.0003s
  Gen  1         1 syncs,        0.001s 0.0001s 0.0004s
  Gen  1      concurrent,       9.000s 9.000s 9.0000s 9.0000s
"""


def driver_for(workload):
    driver = dict(valid=True, native_checks=True, observed_actions=1, steps=1, action_codes=[0], start_ns=10, end_ns=20,
                  workload=workload, exercised={name: 1 for name in runner.WORKLOADS[workload]["exercised"]})
    endpoints = runner.WORKLOADS[workload].get("endpoints", {})
    if endpoints:
        driver |= dict(endpoints={name: [1_000_000, 2_000_000] for name in endpoints}, endpoint_steps={name: 2 for name in endpoints},
                       idle_gap_us=1000, observation_poll_us=100)
    return driver


def pure_for(workload, checksum=123):
    return dict(valid=True, steps=1, checksum=checksum, samples_ns=[3], workload=workload)


def revision(sha):
    return dict(git_sha=sha, compiler="ghc 9.10", binary_sha256="b" + sha, linked_seki_libraries={"/lib/" + sha: "l" + sha})


def manifest(trials, revisions, unsupported=(), sources=None, river="0.5.0 +xwayland"):
    workloads = list(dict.fromkeys(w for _, _, w in trials))
    return dict(schema=runner.SCHEMA, workloads=workloads, machine="m", uname="Linux host", cpu_count=12, cpu_model="cpu", river=river, renderer="pixman",
                revisions=revisions, unsupported=list(unsupported), sources=sources,
                seed=1, live_steps={w: 1 for w in workloads}, pure_steps=1, pure_windows=2,
                trials=[dict(directory=d, revision=r, workload=w, collector="normal", load_before=[0.5], load_after=[0.6]) for d, r, w in trials])


class ReportTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.path = Path(self.temp.name)
        self.wm = dict(clean_exit=True, successful=4, failed=0, dropped=0, major_gcs=1,
                       samples=[dict(kind=k, start_ns=s, end_ns=s+1) for k,s in [("manage",1),("manage",11),("render",13),("render",21)]])
        self.use("m2")
        for name in ["wm", "pure"]:
            (self.path/f"{name}.rts").write_text(RTS)
        for n in [0,1]:
            runner.write(self.path/f"wm-checkpoint-{n}.json",dict(major_gcs=n,gcs=n,allocated_bytes=n))

    def use(self, workload):
        self.driver, self.pure = driver_for(workload), pure_for(workload)

    def summarize(self, workload="m2"):
        for name in ["wm","driver","pure"]:
            runner.write(self.path/f"{name}.json",getattr(self,name))
        return runner.summarize_trial(self.path, workload)

    def test_concurrent_phase_is_not_pause(self):
        result = self.summarize()
        self.assertEqual(result["wm_rts"]["max_stw_pause_ms"], .4)
        self.assertEqual(result["wm_rts"]["colls_max_pause_ms"], .3)
        self.assertEqual(result["manage"]["count"], 1)

    def test_bad_work_rejected(self):
        for field,value in [("failed",1),("dropped",1),("successful",5),("clean_exit",False)]:
            with self.subTest(field=field):
                original = self.wm[field]
                self.wm[field] = value
                with self.assertRaises(ValueError):
                    self.summarize()
                self.wm[field] = original

    def test_missing_observations_rejected(self):
        self.driver["observed_actions"] = 0
        with self.assertRaisesRegex(ValueError,"missing observed"):
            self.summarize()

    def test_missing_sequence_kind_rejected(self):
        self.wm["samples"][2]["kind"] = "manage"
        with self.assertRaisesRegex(ValueError,"missing latency"):
            self.summarize()

    def test_missing_checksum_rejected(self):
        self.pure["checksum"] = 0
        with self.assertRaisesRegex(ValueError,"checksum"):
            self.summarize()

    def test_bad_clock_rejected(self):
        self.wm["samples"][1]["end_ns"] = 9
        with self.assertRaisesRegex(ValueError,"invalid WM"):
            self.summarize()

    def test_workload_mismatch_rejected(self):
        with self.assertRaisesRegex(ValueError,"different workload"):
            self.summarize("m1")

    def test_unexercised_feature_rejected(self):
        self.driver["exercised"]["fullscreen_enters"] = 0
        with self.assertRaisesRegex(ValueError,"fullscreen_enters"):
            self.summarize()

    def test_m1_needs_no_exercise(self):
        self.driver["workload"] = self.pure["workload"] = "m1"
        self.driver["exercised"] = {name: 0 for name in self.driver["exercised"]}
        self.assertEqual(self.summarize("m1")["exercised"]["fullscreen_enters"], 0)

    def test_report_refuses_an_older_manifest_schema(self):
        runner.write(self.path / "manifest.json", dict(schema=2, workload="m2", trials=[]))
        with self.assertRaisesRegex(ValueError, "schema 2"):
            runner.report(self.path)

    def test_report_names_a_missed_budget_and_counts_per_action(self):
        self.wm["samples"] = [dict(kind=k, start_ns=s, end_ns=e) for k,s,e in [("manage",1,2),("manage",11,12_000_009),("render",12_000_009,12_000_010),("render",12_000_013,12_000_014)]]
        self.driver["end_ns"] = 12_000_010
        trial = self.path/"00-normal"
        trial.mkdir()
        for name in ["wm","driver","pure"]:
            runner.write(trial/f"{name}.json",getattr(self,name))
        for name in ["wm.rts","pure.rts","wm-checkpoint-0.json","wm-checkpoint-1.json"]:
            (trial/name).write_text((self.path/name).read_text())
        runner.write(self.path/"manifest.json", manifest([("00-normal", "head", "m2")], revisions={"head": revision("abc1234")}))
        summary = runner.report(self.path)
        self.assertEqual(summary["trials"][0]["budgets"]["manage_p99"], False)
        text = (self.path/"report.md").read_text()
        self.assertIn("## Budgets", text)
        self.assertIn("00-normal manage_p99 = 12.0000 ms", text)
        self.assertIn("| 00-normal | 1 | 1 | 1.00 | 1.00 |", text)
        self.assertEqual(runner.read(self.path/"summary.json")["trials"][0]["budgets"], summary["trials"][0]["budgets"])


    def test_m3_endpoints_summarized(self):
        self.use("m3")
        result = self.summarize("m3")
        self.assertEqual(sorted(result["endpoints"]), sorted(runner.WORKLOADS["m3"]["endpoints"]))
        self.assertEqual(result["endpoints"]["ipc_update"]["count"], 2)
        self.assertEqual(result["endpoints"]["ipc_update"]["p99_ms"], 2.0)

    def test_m3_missing_endpoint_rejected(self):
        self.use("m3")
        del self.driver["endpoints"]["scratchpad_toggle"]
        with self.assertRaisesRegex(ValueError, "endpoints"):
            self.summarize("m3")

    def test_m3_short_endpoint_rejected(self):
        self.use("m3")
        self.driver["endpoints"]["recompile_completion"] = [1_000_000]
        with self.assertRaisesRegex(ValueError, "recompile_completion"):
            self.summarize("m3")

    def test_m2_with_endpoints_rejected(self):
        self.driver["endpoints"] = {"ipc_update": [1]}
        with self.assertRaisesRegex(ValueError, "endpoints"):
            self.summarize()

    def test_m3_endpoint_targets_are_budgets_except_recompile(self):
        self.use("m3")
        self.driver["endpoints"]["scratchpad_toggle"] = [1_000_000, 60_000_000]
        self.driver["endpoints"]["recompile_completion"] = [1_000_000, 900_000_000]
        trial = self.summarize("m3")
        outcomes = runner.budget_outcomes(trial, "m3")
        self.assertEqual(outcomes["scratchpad_toggle_p99"], False)
        self.assertEqual(outcomes["external_wake_p99"], True)
        self.assertNotIn("recompile_completion_p99", outcomes)
        self.use("m2")
        self.assertEqual(sorted(runner.budget_outcomes(self.summarize(), "m2")), sorted(runner.BUDGETS))

    def test_trial_plan_interleaves_revisions_and_alternates_who_goes_first(self):
        plan = runner.trial_plan(2, ["trunk", "head"], ["m2"], {"trunk": {"m2"}, "head": {"m2"}})
        self.assertEqual(plan, [("trunk", "m2", "normal"), ("head", "m2", "normal"), ("trunk", "m2", "nonmoving"), ("head", "m2", "nonmoving"),
                                ("head", "m2", "normal"), ("trunk", "m2", "normal"), ("head", "m2", "nonmoving"), ("trunk", "m2", "nonmoving")])

    def test_trial_plan_runs_a_workload_only_where_supported(self):
        plan = runner.trial_plan(1, ["trunk", "head"], ["m2", "m3"], {"trunk": {"m2"}, "head": {"m2", "m3"}})
        self.assertEqual(plan, [("trunk", "m2", "normal"), ("head", "m2", "normal"), ("head", "m3", "normal"),
                                ("trunk", "m2", "nonmoving"), ("head", "m2", "nonmoving"), ("head", "m3", "nonmoving")])
        with self.assertRaisesRegex(ValueError, "m3"):
            runner.trial_plan(1, ["trunk"], ["m3"], {"trunk": {"m2"}})

    def test_support_probe_reads_an_unknown_workload_as_unsupported(self):
        self.assertEqual(runner.workload_support(0, ""), None)
        self.assertEqual(runner.workload_support(1, "seki-latency: invalid workload: m3\nCallStack (from HasCallStack):\n"), "invalid workload: m3")
        with self.assertRaisesRegex(ValueError, "support probe"):
            runner.workload_support(1, "seki-latency: pure final invariants failed")

    def test_linked_seki_libraries_parsed_from_ldd(self):
        ldd = """\tlinux-vdso.so.1 (0x00007ffd)
\tlibHSseki-0.1.0.0-inplace-seki-wire-ghc9.10.3.so => /wt/dist-newstyle/latency/libHSseki-wire.so (0x00007f)
\tlibc.so.6 => /usr/lib/libc.so.6 (0x00007f)
\tlibHSseki-0.1.0.0-inplace-seki-core-ghc9.10.3.so => /wt/dist-newstyle/latency/libHSseki-core.so (0x00007f)
"""
        self.assertEqual(runner.linked_seki_libraries(ldd), ["/wt/dist-newstyle/latency/libHSseki-wire.so", "/wt/dist-newstyle/latency/libHSseki-core.so"])
        with self.assertRaisesRegex(ValueError, "not found"):
            runner.linked_seki_libraries("\tlibHSseki-x.so => not found\n")

    def test_a_revision_with_cabal_project_local_is_refused(self):
        clean, local = self.path / "clean", self.path / "local"
        for worktree in (clean, local):
            subprocess.run(["git", "init", "-q", str(worktree)], check=True)
        (local / "cabal.project.local").write_text("optimization: False\n")
        self.assertEqual(runner.parse_revisions([f"trunk={clean}"]), {"trunk": clean.resolve()})
        with self.assertRaisesRegex(ValueError, "cabal.project.local"):
            runner.parse_revisions([f"trunk={clean}", f"head={local}"])
        with self.assertRaisesRegex(ValueError, "invalid revision"):
            runner.parse_revisions([f"trunk={clean}", f"trunk={clean}"])

    def write_trial(self, name, workload, checksum=123, driver=None):
        trial = self.path / name
        trial.mkdir()
        for item, value in [("wm", self.wm), ("driver", driver or driver_for(workload)), ("pure", pure_for(workload, checksum))]:
            runner.write(trial / f"{item}.json", value)
        for item in ["wm.rts", "pure.rts", "wm-checkpoint-0.json", "wm-checkpoint-1.json"]:
            (trial / item).write_text((self.path / item).read_text())

    def campaign(self, runtime=True, driver=True, head_m2_checksum=123, reason=None):
        self.write_trial("00-trunk-m2-normal", "m2")
        self.write_trial("01-head-m2-normal", "m2", head_m2_checksum)
        self.write_trial("02-head-m3-normal", "m3", 456)
        runner.write(self.path / "manifest.json", manifest(
            [("00-trunk-m2-normal", "trunk", "m2"), ("01-head-m2-normal", "head", "m2"), ("02-head-m3-normal", "head", "m3")],
            revisions={"trunk": revision("c2b7851"), "head": revision("abc1234")},
            unsupported=[dict(revision="trunk", workload="m3", reason="invalid workload: m3")],
            sources={name: group | dict(identical=same, reason=None if same else reason) for (name, group), same in zip(runner.SOURCES.items(), [runtime, driver])}))
        return runner.report(self.path)

    def test_campaign_report_groups_by_revision_and_names_the_noise_floor(self):
        summary = self.campaign()
        text = (self.path / "report.md").read_text()
        self.assertEqual([t["revision"] for t in summary["trials"]], ["trunk", "head", "head"])
        self.assertIn("| m2 | trunk | normal | pure p99_ms | 1 |", text)
        self.assertIn("| m2 | head | normal | pure p99_ms | 1 |", text)
        self.assertIn("noise floor", text)
        self.assertIn("| 01-head-m2-normal | head | m2 | normal |", text)
        self.assertIn("c2b7851", text)

    def test_campaign_report_names_what_it_cannot_measure(self):
        self.campaign()
        text = (self.path / "report.md").read_text()
        self.assertIn("input_result", text)
        self.assertIn("recompile_handover", text)
        self.assertIn("trunk does not run m3: invalid workload: m3", text)

    def test_campaign_report_tabulates_m3_endpoints_against_targets(self):
        self.campaign()
        text = (self.path / "report.md").read_text()
        self.assertIn("| 02-head-m3-normal | external_wake | 2 | 1.0000 | 2.0000 | 2.0000 | 2.0000 | < 50 ms |", text)
        self.assertIn("| 02-head-m3-normal | recompile_completion | 2 | 1.0000 | 2.0000 | 2.0000 | 2.0000 | none |", text)

    def test_campaign_report_without_identical_runtime_claims_no_noise_floor(self):
        self.campaign(runtime=False)
        self.assertNotIn("noise floor", (self.path / "report.md").read_text())

    def test_campaign_report_names_every_compared_path(self):
        self.campaign()
        text = (self.path / "report.md").read_text()
        self.assertIn("Runtime sources under `src`, `src-core`, `src-public`, `src-generated`, and `cbits`, with the root `cabal.project*` files and "
                      "the parts of `seki.cabal` that can change the build of `library`, `library seki-core`, and `library seki-wire`, "
                      "are identical across the revisions.", text)
        self.assertIn("Latency driver sources under `tools/latency`, `integration`, `tools/layer-surface-fixture/src`, "
                      "and `tools-generated/layer-surface-fixture`, with the root `cabal.project*` files and "
                      "the parts of `seki.cabal` that can change the build of `executable seki-latency` and `library layer-surface-fixture`, "
                      "are identical across the revisions, so manage, render, and pure differences between them are a noise floor.", text)

    def test_a_group_that_counts_as_different_names_the_reason(self):
        self.campaign(runtime=False, driver=False, reason="`cabal.project` imports another project file, which the runner does not compare")
        text = (self.path / "report.md").read_text()
        self.assertIn("`library layer-surface-fixture`, count as different across the revisions, because `cabal.project` imports another project file, "
                      "which the runner does not compare. The WM runs the driver's policy setup", text)
        self.assertNotIn("noise floor", text)

    def test_each_group_declares_every_source_directory_of_its_components(self):
        stanzas = {s[0]: s for s in runner.cabal_stanzas((Path(__file__).resolve().parents[2] / "seki.cabal").read_text())}
        for group in runner.SOURCES.values():
            for component in group["components"]:
                directories = [path for name, value in runner.cabal_fields(stanzas[component]) if name == "hs-source-dirs" for path in value.split()]
                self.assertTrue(directories, component)
                for path in directories:
                    self.assertTrue(any(path == p or path.startswith(p + "/") for p in group["paths"]), f"{component} builds from {path}")

    def test_build_stanzas_each_group_owns_are_in_seki_cabal(self):
        cabal = (Path(__file__).resolve().parents[2] / "seki.cabal").read_text()
        headers = {block[0] for block in runner.cabal_stanzas(cabal)}
        for group in runner.SOURCES.values():
            self.assertLessEqual(set(group["components"]), headers)

    def test_a_driver_difference_claims_no_noise_floor(self):
        self.campaign(driver=False)
        text = (self.path / "report.md").read_text()
        self.assertIn("Latency driver sources under `tools/latency`, `integration`, `tools/layer-surface-fixture/src`, "
                      "and `tools-generated/layer-surface-fixture`, with the root `cabal.project*` files and "
                      "the parts of `seki.cabal` that can change the build of `executable seki-latency` and `library layer-surface-fixture`, "
                      "differ across the revisions.", text)
        self.assertIn("The WM runs the driver's policy setup", text)
        self.assertNotIn("noise floor", text)
        self.assertIn("This report claims no speedup or regression.", text)

    def test_source_comparison_reads_each_group_from_git(self):
        repo = self.path / "repo"
        repo.mkdir()
        git = lambda *args: subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t", *args], cwd=repo, check=True, capture_output=True, text=True).stdout.strip()
        git("init", "-q")
        def commit(path, text=None):
            (repo / path).parent.mkdir(parents=True, exist_ok=True)
            (repo / path).write_text(text or path)
            git("add", "-A")
            git("commit", "-q", "-m", path)
            return git("rev-parse", "HEAD")
        stanzas = {"common warnings": "-Wall", "library seki-core": "-O1", "test-suite seki-test": "-Wall", "executable seki-latency": "-O2"}
        dirs = {"library seki-core": "src-core", "test-suite seki-test": "test", "executable seki-latency": "tools/latency"}
        def change(stanza, options):
            stanzas[stanza] = options
            return commit("seki.cabal", "cabal-version: 3.0\nname: seki\n\n" + "\n".join(
                f"{name}\n  ghc-options: {value}\n" + (f"  hs-source-dirs: {dirs[name]}\n" if name in dirs else "") for name, value in stanzas.items()))
        base = change("common warnings", "-Wall")
        wire = commit("cbits/transport.c")
        latency = commit("tools/latency/Seki/Latency/Live.hs")
        fixture = commit("tools/layer-surface-fixture/src/Fixture.hs")
        test_stanza = change("test-suite seki-test", "-Wall -Wextra")
        core_stanza = change("library seki-core", "-O0")
        latency_stanza = change("executable seki-latency", "-O0")
        common_stanza = change("common warnings", "-O0")
        project = commit("cabal.project", "shared: false\n")
        compare = lambda a, b: {name: group["identical"] for name, group in
                                runner.compare_sources({"trunk": dict(git_sha=a, worktree=str(repo)), "head": dict(git_sha=b, worktree=str(repo))}).items()}
        self.assertEqual(compare(base, wire), {"runtime": False, "driver": True})
        self.assertEqual(compare(wire, latency), {"runtime": True, "driver": False})
        self.assertEqual(compare(latency, fixture), {"runtime": True, "driver": False})
        self.assertEqual(compare(fixture, test_stanza), {"runtime": True, "driver": True})
        self.assertEqual(compare(test_stanza, core_stanza), {"runtime": False, "driver": True})
        self.assertEqual(compare(core_stanza, latency_stanza), {"runtime": True, "driver": False})
        self.assertEqual(compare(latency_stanza, common_stanza), {"runtime": False, "driver": False})
        self.assertEqual(compare(common_stanza, project), {"runtime": False, "driver": False})
        self.assertIsNone(runner.compare_sources({"local": dict(git_sha=None, worktree=None)}))

    def test_unsupported_input_results_name_the_river_that_ran(self):
        self.write_trial("00-head-m3-normal", "m3", 456)
        runner.write(self.path / "manifest.json", manifest([("00-head-m3-normal", "head", "m3")], revisions={"head": revision("abc1234")}, river="0.6.1 +xwayland"))
        runner.report(self.path)
        self.assertIn("`input_result` is unsupported: river 0.6.1 lists no input device", (self.path / "report.md").read_text())

    def test_exercised_heading_names_its_workload(self):
        with mock.patch.dict(runner.WORKLOADS["m3"], {"exercised": ["float_raises"]}):
            self.write_trial("00-head-m3-normal", "m3", 456)
            runner.write(self.path / "manifest.json", manifest([("00-head-m3-normal", "head", "m3")], revisions={"head": revision("abc1234")}))
            runner.report(self.path)
        text = (self.path / "report.md").read_text()
        self.assertIn("## Exercised M3 features", text)
        self.assertNotIn("M2", text)
        self.assertNotIn("Every count except float raises", text)

    def test_endpoint_method_comes_from_the_trials(self):
        driver = driver_for("m3") | dict(idle_gap_us=2500, observation_poll_us=200)
        self.write_trial("00-head-m3-normal", "m3", 456, driver)
        self.write_trial("01-head-m3-nonmoving", "m3", 456, driver)
        trials = [("00-head-m3-normal", "head", "m3"), ("01-head-m3-nonmoving", "head", "m3")]
        runner.write(self.path / "manifest.json", manifest(trials, revisions={"head": revision("abc1234")}))
        runner.report(self.path)
        text = (self.path / "report.md").read_text()
        self.assertIn("on idle river after a 2.5 ms gap", text)
        self.assertIn("Probe outcomes are polled every 0.2 ms", text)

    def test_trials_with_different_endpoint_methods_are_refused(self):
        self.write_trial("00-head-m3-normal", "m3", 456)
        self.write_trial("01-head-m3-nonmoving", "m3", 456, driver_for("m3") | dict(idle_gap_us=2000))
        trials = [("00-head-m3-normal", "head", "m3"), ("01-head-m3-nonmoving", "head", "m3")]
        runner.write(self.path / "manifest.json", manifest(trials, revisions={"head": revision("abc1234")}))
        with self.assertRaisesRegex(ValueError, "idle gap and poll interval"):
            runner.report(self.path)

    def test_checksums_must_agree_within_a_workload_and_revision_only(self):
        summary = self.campaign(head_m2_checksum=789)
        self.assertEqual(summary["pure_checksums"], {"m2": {"trunk": 123, "head": 789}, "m3": {"head": 456}})
        self.assertIn("m2 pure checksums differ across revisions", (self.path / "report.md").read_text())


    def test_campaign_report_notes_library_hashes_cannot_confirm_sources(self):
        self.campaign()
        text = (self.path / "report.md").read_text()
        self.assertIn("Linked library hashes check only that each revision's build stayed unchanged during the trials; "
                      "they cannot confirm the source comparison, because shared libraries that depend on another local library embed their worktree path in `RUNPATH`.", text)

    def test_campaign_report_marks_a_failing_trial(self):
        driver = driver_for("m3")
        driver["endpoints"]["external_wake"] = [1_000_000, 70_000_000]
        self.write_trial("00-head-m3-normal", "m3", 456, driver)
        runner.write(self.path / "manifest.json", manifest([("00-head-m3-normal", "head", "m3")], revisions={"head": revision("abc1234")}))
        runner.report(self.path)
        text = (self.path / "report.md").read_text()
        self.assertIn("One revision ran", text)
        self.assertNotIn("RUNPATH", text)
        self.assertIn("| FAIL |", text)
        self.assertIn("00-head-m3-normal external_wake_p99 = 70.0000 ms (budget < 50 ms)", text)


CABAL = """cabal-version: 3.0
name: seki
version: 0.1.0.0
build-type: Simple
extra-doc-files: README.md

common warnings
  ghc-options: -Wall

library
  import: warnings
  hs-source-dirs: src-public
  exposed-modules: Seki
  build-depends: base, seki:seki-core, seki:seki-wire

library seki-core
  import: warnings
  visibility: private
  hs-source-dirs: src-core
  exposed-modules: Seki.Core
  ghc-options: -O2
  build-depends: base, text >=2.1

library seki-wire
  import: warnings
  visibility: private
  hs-source-dirs: src
  exposed-modules: Seki.Wire
  build-depends: base, seki:seki-core

library layer-surface-fixture
  import: warnings
  visibility: private
  hs-source-dirs: tools/layer-surface-fixture/src
  exposed-modules: Fixture
  build-depends: base, seki:seki-wire

executable seki-latency
  import: warnings
  hs-source-dirs: tools/latency integration
  main-is: Main.hs
  other-modules: Seki.Integration.Harness
  build-depends: base, text >=2.1, seki:seki-core, seki:layer-surface-fixture

test-suite seki-test
  import: warnings
  type: exitcode-stdio-1.0
  hs-source-dirs: test
  main-is: Main.hs
  ghc-options: -threaded
  build-tool-depends: seki:seki-latency
  build-depends: base, seki

source-repository head
  type: git
  location: https://example.invalid/seki.git
"""


def edit(text, old, new):
    assert text.count(old) == 1, old
    return text.replace(old, new)


class SourceComparisonTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.repo = Path(temp.name)
        self.git("init", "-q")

    def git(self, *args):
        return subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t", *args], cwd=self.repo, check=True, capture_output=True, text=True).stdout.strip()

    def commit(self, files):
        for path, text in files.items():
            (self.repo / path).parent.mkdir(parents=True, exist_ok=True)
            (self.repo / path).write_text(text)
        self.git("add", "-A")
        self.git("commit", "-q", "--allow-empty", "-m", "snapshot")
        return self.git("rev-parse", "HEAD")

    def sources(self, before, after, untracked=()):
        base = {"seki.cabal": CABAL, "cabal.project": "packages: .\n", "src-core/Seki/Core.hs": "module Seki.Core where\n"}
        trunk, head = self.commit(base | before), self.commit(after)
        for path in untracked:
            (self.repo / path).parent.mkdir(parents=True, exist_ok=True)
            (self.repo / path).write_text("")
        return runner.compare_sources({"trunk": dict(git_sha=trunk, worktree=str(self.repo)), "head": dict(git_sha=head, worktree=str(self.repo))})

    def identical(self, before, after):
        return {name: group["identical"] for name, group in self.sources(before, after).items()}

    def test_a_column_zero_comment_hides_no_field_below_it(self):
        commented = edit(CABAL, "  ghc-options: -O2\n", "-- the core is pure\n  ghc-options: -O2\n")
        self.assertEqual(self.identical({"seki.cabal": commented}, {"seki.cabal": edit(commented, "-O2", "-O0")}), {"runtime": False, "driver": True})

    def test_a_common_stanza_that_a_component_imports_is_compared(self):
        perf = edit(edit(CABAL, "common warnings\n", "common perf\n  ghc-options: -O2\n\ncommon warnings\n"),
                    "library seki-core\n  import: warnings\n", "library seki-core\n  import: warnings, perf\n")
        self.assertEqual(self.identical({"seki.cabal": perf}, {"seki.cabal": edit(perf, "common perf\n  ghc-options: -O2", "common perf\n  ghc-options: -O0")}),
                         {"runtime": False, "driver": False})

    def proto(self):
        return edit(edit(CABAL, "  build-depends: base, seki:seki-core\n", "  build-depends: base, seki:seki-core, seki:seki-proto\n"),
                    "library layer-surface-fixture\n", "library seki-proto\n  import: warnings\n  visibility: private\n  hs-source-dirs: src-proto\n"
                                                       "  exposed-modules: Seki.Proto\n  ghc-options: -O2\n\nlibrary layer-surface-fixture\n")

    def test_a_library_that_no_group_names_is_compared(self):
        proto = self.proto()
        self.assertEqual(self.identical({"seki.cabal": proto}, {"seki.cabal": edit(proto, "Seki.Proto\n  ghc-options: -O2", "Seki.Proto\n  ghc-options: -O0")}),
                         {"runtime": False, "driver": False})

    def test_the_sources_of_a_library_that_no_group_names_are_compared(self):
        self.assertEqual(self.identical({"seki.cabal": self.proto(), "src-proto/Seki/Proto.hs": "module Seki.Proto where\n"},
                                        {"src-proto/Seki/Proto.hs": "module Seki.Proto where\nslow :: Int\nslow = 1\n"}),
                         {"runtime": False, "driver": False})

    def test_quoted_source_directories_in_a_comma_list_are_compared(self):
        quoted = edit(self.proto(), "  hs-source-dirs: src-proto\n", '  hs-source-dirs: "src-a", "src-proto"\n')
        self.assertEqual(self.identical({"seki.cabal": quoted, "src-proto/Seki/Proto.hs": "module Seki.Proto where\n"},
                                        {"src-proto/Seki/Proto.hs": "module Seki.Proto where\nslow :: Int\nslow = 1\n"}),
                         {"runtime": False, "driver": False})

    def test_a_component_without_source_directories_compares_the_package_root(self):
        rooted = edit(self.proto(), "  hs-source-dirs: src-proto\n", "")
        self.assertEqual(self.identical({"seki.cabal": rooted, "Seki/Proto.hs": "module Seki.Proto where\n"},
                                        {"Seki/Proto.hs": "module Seki.Proto where\nslow :: Int\nslow = 1\n"}),
                         {"runtime": False, "driver": False})

    def test_a_component_with_only_conditional_source_directories_compares_the_package_root(self):
        conditional = edit(self.proto(), "  hs-source-dirs: src-proto\n", "  if os(windows)\n    hs-source-dirs: src-proto\n")
        self.assertEqual(self.identical({"seki.cabal": conditional, "Seki/Proto.hs": "module Seki.Proto where\n"},
                                        {"Seki/Proto.hs": "module Seki.Proto where\nslow :: Int\nslow = 1\n"}),
                         {"runtime": False, "driver": False})

    def test_a_component_with_an_unconditional_source_directory_does_not_compare_the_package_root(self):
        added = edit(self.proto(), "  hs-source-dirs: src-proto\n", "  if os(windows)\n    hs-source-dirs: src-windows\n  hs-source-dirs:\n    src-proto\n")
        self.assertEqual(self.identical({"seki.cabal": added, "Notes.hs": "old\n"}, {"Notes.hs": "new\n"}), {"runtime": True, "driver": True})

    def test_an_integration_module_the_driver_does_not_list_is_a_driver_source(self):
        fixture = "integration/Seki/Integration/Fixture.hs"
        self.assertEqual(self.identical({fixture: "module Seki.Integration.Fixture where\n"}, {fixture: "module Seki.Integration.Fixture where\nn :: Int\nn = 1\n"}),
                         {"runtime": True, "driver": False})

    def test_a_source_directory_that_holds_a_declared_one_is_compared_whole(self):
        shared = edit(edit(CABAL, "seki:layer-surface-fixture\n", "seki:layer-surface-fixture, seki:latency-shared\n"), "executable seki-latency\n",
                      "library latency-shared\n  import: warnings\n  visibility: private\n  hs-source-dirs: tools\n  exposed-modules: Shared.Clock\n\nexecutable seki-latency\n")
        self.assertEqual(self.identical({"seki.cabal": shared, "tools/Shared/Clock.hs": "module Shared.Clock where\n"},
                                        {"tools/Shared/Clock.hs": "module Shared.Clock where\ntick :: Int\ntick = 1\n"}),
                         {"runtime": False, "driver": False})

    def generator(self):
        return edit(edit(CABAL, "  build-depends: base, seki:seki-core\n", "  build-depends: base, seki:seki-core\n  build-tool-depends: seki:seki-gen\n"), "executable seki-latency\n",
                    "executable seki-gen\n  hs-source-dirs: tools/gen\n  main-is: Main.hs\n  ghc-options: -O2\n  build-depends: base\n\nexecutable seki-latency\n")

    def test_the_sources_of_a_build_tool_from_this_package_are_compared(self):
        self.assertEqual(self.identical({"seki.cabal": self.generator(), "tools/gen/Main.hs": 'main = putStrLn "fast"\n'}, {"tools/gen/Main.hs": 'main = putStrLn "slow"\n'}),
                         {"runtime": False, "driver": True})

    def test_the_stanza_of_a_build_tool_from_this_package_is_compared(self):
        generator = self.generator()
        self.assertEqual(self.identical({"seki.cabal": generator}, {"seki.cabal": edit(generator, "  main-is: Main.hs\n  ghc-options: -O2\n", "  main-is: Main.hs\n  ghc-options: -O0\n")}),
                         {"runtime": False, "driver": True})

    def test_a_flag_default_is_compared(self):
        flagged = edit(edit(CABAL, "common warnings\n", "flag fast\n  default: True\n  manual: True\n\ncommon warnings\n"),
                       "  ghc-options: -O2\n", "  if flag(fast)\n    ghc-options: -O2\n  else\n    ghc-options: -O0\n")
        self.assertEqual(self.identical({"seki.cabal": flagged}, {"seki.cabal": edit(flagged, "default: True", "default: False")}),
                         {"runtime": False, "driver": False})

    def test_a_custom_build_type_is_compared(self):
        custom = edit(edit(CABAL, "build-type: Simple", "build-type: Custom"), "common warnings\n", "custom-setup\n  setup-depends: base, Cabal\n\ncommon warnings\n")
        self.assertEqual(self.identical({"Setup.hs": "import Distribution.Simple\nmain = defaultMain\n"},
                                        {"seki.cabal": custom, "Setup.hs": "import Distribution.Simple\nmain = defaultMainWithHooks simpleUserHooks\n"}),
                         {"runtime": False, "driver": False})

    def test_the_cabal_version_is_compared(self):
        self.assertEqual(self.identical({}, {"seki.cabal": edit(CABAL, "cabal-version: 3.0", "cabal-version: 3.4")}), {"runtime": False, "driver": False})

    def test_a_setup_script_counts_as_different_under_a_custom_build_type(self):
        custom = edit(CABAL, "build-type: Simple", "build-type: Custom")
        self.assertEqual(self.identical({"seki.cabal": custom, "Setup.hs": "main = defaultMain\n"}, {"Setup.hs": "main = defaultMainWithHooks simpleUserHooks\n"}),
                         {"runtime": False, "driver": False})

    def test_a_setup_script_reason_names_the_revisions_that_run_it(self):
        custom = edit(CABAL, "build-type: Simple", "build-type: Custom")
        sources = self.sources({}, {"seki.cabal": custom})
        head = self.git("rev-parse", "--short=7", "HEAD")
        self.assertEqual({group["reason"] for group in sources.values()},
                         {f"`seki.cabal` at `{head}` builds through a setup script, which the runner does not compare"})

    def test_a_setup_script_counts_as_different_when_a_custom_setup_stanza_implies_custom(self):
        implied = edit(edit(CABAL, "build-type: Simple\n", ""), "common warnings\n", "custom-setup\n  setup-depends: base, Cabal\n\ncommon warnings\n")
        self.assertEqual(self.identical({"seki.cabal": implied, "Setup.hs": "main = defaultMain\n"}, {"Setup.hs": "main = defaultMainWithHooks simpleUserHooks\n"}),
                         {"runtime": False, "driver": False})

    def test_a_freeze_file_is_compared(self):
        self.assertEqual(self.identical({}, {"cabal.project.freeze": "package seki\n  ghc-options: -O0\n"}), {"runtime": False, "driver": False})

    def test_a_project_file_that_imports_another_counts_as_different(self):
        imports = {"cabal.project": "packages: .\nimport: build.project\n"}
        sources = self.sources(imports | {"build.project": "package seki\n  ghc-options: -O2\n"}, {"build.project": "package seki\n  ghc-options: -O0\n"})
        self.assertEqual({name: group["identical"] for name, group in sources.items()}, {"runtime": False, "driver": False})
        self.assertEqual({group["reason"] for group in sources.values()}, {"`cabal.project` imports another project file, which the runner does not compare"})

    def test_an_optional_local_package_counts_as_different(self):
        vendored = {"cabal.project": "packages: .\noptional-packages: vendor/text\n", "vendor/text/text.cabal": "cabal-version: 3.0\nname: text\nversion: 2.1.3\n"}
        sources = self.sources(vendored | {"vendor/text/src/Data/Text.hs": "module Data.Text where\n"},
                               {"vendor/text/src/Data/Text.hs": "module Data.Text where\nslow :: Int\nslow = 1\n"})
        self.assertEqual({name: group["identical"] for name, group in sources.items()}, {"runtime": False, "driver": False})

    def test_a_project_file_that_names_another_local_package_counts_as_different(self):
        vendored = {"cabal.project": "packages: .\n          vendor/text\n", "vendor/text/text.cabal": "cabal-version: 3.0\nname: text\nversion: 2.1.3\n"}
        sources = self.sources(vendored | {"vendor/text/src/Data/Text.hs": "module Data.Text where\n"},
                               {"vendor/text/src/Data/Text.hs": "module Data.Text where\nslow :: Int\nslow = 1\n"})
        self.assertEqual({name: group["identical"] for name, group in sources.items()}, {"runtime": False, "driver": False})
        self.assertEqual({group["reason"] for group in sources.values()}, {"`cabal.project` names another local package, which the runner does not compare"})

    def layout_reason(self):
        trunk, head = self.git("rev-parse", "--short=7", "HEAD~1"), self.git("rev-parse", "--short=7", "HEAD")
        return f"`seki.cabal` at `{trunk}` and `{head}` uses brace or indented layout, which the runner does not parse"

    def test_brace_layout_counts_as_different(self):
        braces = edit(edit(CABAL, "test-suite seki-test\n", "test-suite seki-test { build-depends: text >=2.1\n"), "  build-depends: base, seki\n", "  build-depends: base, seki\n}\n")
        sources = self.sources({"seki.cabal": braces}, {"seki.cabal": edit(braces, "{ build-depends: text >=2.1\n", "{ build-depends: text <2.1\n")})
        self.assertEqual({name: group["identical"] for name, group in sources.items()}, {"runtime": False, "driver": False})
        self.assertEqual({group["reason"] for group in sources.values()}, {self.layout_reason()})

    def test_indented_top_level_fields_count_as_different(self):
        indented = "".join(" " + line if line.strip() else line for line in edit(CABAL, "build-type: Simple", "build-type: Custom").splitlines(keepends=True))
        sources = self.sources({"seki.cabal": indented, "Setup.hs": "main = defaultMain\n"}, {"Setup.hs": "main = defaultMainWithHooks simpleUserHooks\n"})
        self.assertEqual({name: group["identical"] for name, group in sources.items()}, {"runtime": False, "driver": False})
        self.assertEqual({group["reason"] for group in sources.values()}, {self.layout_reason()})

    def link(self, path, target):
        (self.repo / path).parent.mkdir(parents=True, exist_ok=True)
        (self.repo / path).symlink_to(target)

    def test_a_symlinked_source_file_counts_as_different(self):
        self.link("src/Seki/Wire.hs", "../../vendor/Wire.hs")
        sources = self.sources({"vendor/Wire.hs": "module Seki.Wire where\n"}, {"vendor/Wire.hs": "module Seki.Wire where\nslow :: Int\nslow = 1\n"})
        self.assertEqual({name: group["identical"] for name, group in sources.items()}, {"runtime": False, "driver": True})
        self.assertEqual(sources["runtime"]["reason"], "`src/Seki/Wire.hs` links to another path, which the runner does not compare")

    def test_a_source_directory_under_a_symlink_counts_as_different(self):
        self.link("vendor", "upstream")
        nested = edit(self.proto(), "hs-source-dirs: src-proto", "hs-source-dirs: vendor/proto")
        self.assertEqual(self.identical({"seki.cabal": nested, "upstream/proto/Seki/Proto.hs": "module Seki.Proto where\n"},
                                        {"upstream/proto/Seki/Proto.hs": "module Seki.Proto where\nslow :: Int\nslow = 1\n"}),
                         {"runtime": False, "driver": False})

    def test_a_symlinked_project_file_counts_as_different(self):
        (self.repo / "conf").mkdir()
        self.link("cabal.project", "conf/project")
        self.assertEqual(self.identical({}, {"conf/project": "packages: .\npackage seki\n  ghc-options: -O0\n"}), {"runtime": False, "driver": False})

    def test_a_symlinked_package_description_counts_as_different(self):
        (self.repo / "conf").mkdir()
        self.link("seki.cabal", "conf/seki.cabal")
        self.assertEqual(self.identical({}, {"conf/seki.cabal": edit(CABAL, "-O2", "-O0")}), {"runtime": False, "driver": False})

    def test_a_symlink_outside_the_compared_paths_stays_identical(self):
        self.link("AGENTS.md", "docs/agents.md")
        self.assertEqual(self.identical({"docs/agents.md": "old\n"}, {"docs/agents.md": "new\n"}), {"runtime": True, "driver": True})

    def header_change(self, files):
        return self.sources(files | {"headers/size.h": "#define SIZE 1\n"}, {"headers/size.h": "#define SIZE 2\n"})

    def test_a_header_directory_in_compiler_options_counts_as_different(self):
        for options in ("cc-options: -Wall -Iheaders", "cc-options: -I headers", 'cc-options: "-Iheaders"', "ghc-options: -optc-Iheaders", "cpp-options: -include headers/size.h"):
            with self.subTest(options):
                sources = self.header_change({"seki.cabal": edit(CABAL, "  exposed-modules: Seki.Wire\n", f"  exposed-modules: Seki.Wire\n  {options}\n")})
                self.assertEqual({name: group["identical"] for name, group in sources.items()}, {"runtime": False, "driver": True})

    def test_a_compiler_option_reason_names_the_option(self):
        sources = self.header_change({"seki.cabal": edit(CABAL, "  exposed-modules: Seki.Wire\n", "  exposed-modules: Seki.Wire\n  cc-options: -Wall -Iheaders\n")})
        self.assertEqual(sources["runtime"]["reason"], "the compiler options include `-Iheaders`, which can name a file that the runner does not compare")

    def test_a_header_directory_in_a_project_file_counts_as_different(self):
        for options in ("cc-options: -Iheaders", "extra-include-dirs: headers"):
            with self.subTest(options):
                sources = self.header_change({"cabal.project": f"packages: .\npackage seki\n  {options}\n"})
                self.assertEqual({name: group["identical"] for name, group in sources.items()}, {"runtime": False, "driver": False})

    def test_a_project_file_in_brace_layout_counts_as_different(self):
        sources = self.header_change({"cabal.project": "packages: .\npackage seki { cc-options: -Iheaders }\n"})
        self.assertEqual({name: group["identical"] for name, group in sources.items()}, {"runtime": False, "driver": False})
        self.assertEqual({group["reason"] for group in sources.values()}, {"`cabal.project` uses braces, which the runner does not parse"})

    def test_compiler_options_that_name_no_file_stay_identical(self):
        options = edit(edit(CABAL, "  ghc-options: -O2\n", "  ghc-options: -O2 -threaded -rtsopts -with-rtsopts=-N -XStrict -Werror=unused-imports\n"),
                       "  exposed-modules: Seki.Wire\n", "  exposed-modules: Seki.Wire\n  cc-options: -Wall -Wextra -Wpedantic -DSIZE=1\n")
        self.assertEqual(self.identical({"seki.cabal": options, "cabal.project": "packages: .\npackage seki\n  ghc-options: -fwrite-ide-info\n"}, {}),
                         {"runtime": True, "driver": True})

    def test_an_untracked_file_in_a_source_directory_counts_as_different(self):
        sources = self.sources({"src/Seki/Wire.hsc": "module Seki.Wire where\n"}, {}, untracked=["src/Seki/Wire.hs"])
        self.assertEqual({name: group["identical"] for name, group in sources.items()}, {"runtime": False, "driver": True})
        self.assertEqual(sources["runtime"]["reason"], "the build can read untracked `src/Seki/Wire.hs`, which the runner does not compare")

    def test_an_ignored_file_in_a_source_directory_counts_as_different(self):
        self.assertFalse(self.sources({".gitignore": "*.local.h\n"}, {}, untracked=["cbits/size.local.h"])["runtime"]["identical"])

    def test_an_untracked_file_in_another_worktree_counts_as_different(self):
        sha = self.commit({"seki.cabal": CABAL, "cabal.project": "packages: .\n"})
        with tempfile.TemporaryDirectory() as other:
            self.git("worktree", "add", "-q", "--detach", other)
            (Path(other) / "src").mkdir()
            (Path(other) / "src/Wire.hs").write_text("")
            sources = runner.compare_sources({"trunk": dict(git_sha=sha, worktree=str(self.repo)), "head": dict(git_sha=sha, worktree=other)})
        self.assertEqual({name: group["identical"] for name, group in sources.items()}, {"runtime": False, "driver": True})

    def test_untracked_files_that_no_build_reads_stay_identical(self):
        untracked = ["notes.txt", "tools/latency/__pycache__/run.pyc", "integration/input/__pycache__/guard.pyc"]
        self.assertEqual({name: group["identical"] for name, group in self.sources({"tools/latency/run.py": ""}, {}, untracked).items()},
                         {"runtime": True, "driver": True})

    def test_the_build_directory_does_not_count_as_an_untracked_source(self):
        rooted = edit(self.proto(), "  hs-source-dirs: src-proto\n", "")
        self.assertEqual({name: group["identical"] for name, group in self.sources({"seki.cabal": rooted}, {}, ["dist-newstyle/latency/cache/plan.json"]).items()},
                         {"runtime": True, "driver": True})

    def test_a_source_directory_outside_the_repository_counts_as_different(self):
        for outside in ("../headers", "/usr/include"):
            with self.subTest(outside):
                self.assertEqual(self.identical({"seki.cabal": edit(CABAL, "  exposed-modules: Seki.Wire\n", f"  exposed-modules: Seki.Wire\n  include-dirs: {outside}\n")}, {}),
                                 {"runtime": False, "driver": True})

    def test_a_comment_only_change_stays_identical(self):
        commented = edit(CABAL, "library seki-core\n", "-- the core is pure { no IO }\nlibrary seki-core\n  -- built with -O2\n")
        self.assertEqual(self.identical({}, {"seki.cabal": commented}), {"runtime": True, "driver": True})

    def test_a_component_header_in_another_case_is_still_compared(self):
        capital = edit(CABAL, "library seki-core\n", "Library seki-core\n")
        self.assertEqual(self.identical({"seki.cabal": capital}, {"seki.cabal": edit(capital, "-O2", "-O0")}), {"runtime": False, "driver": True})

    def test_a_test_suite_dependency_bound_is_compared(self):
        self.assertEqual(self.identical({}, {"seki.cabal": edit(CABAL, "  build-depends: base, seki\n", "  build-depends: base, seki, text <2.1\n")}),
                         {"runtime": False, "driver": False})

    def test_a_test_suite_dependency_moved_under_a_conditional_is_compared(self):
        bounded = edit(CABAL, "  build-depends: base, seki\n", "  build-depends: base, seki, text <2.1\n")
        conditional = edit(CABAL, "  build-depends: base, seki\n", "  build-depends: base, seki\n  if flag(old)\n    build-depends: text <2.1\n")
        self.assertEqual(self.identical({"seki.cabal": bounded}, {"seki.cabal": conditional}), {"runtime": False, "driver": False})

    def test_a_buildable_field_moved_between_test_suites_is_compared(self):
        suites = edit(edit(CABAL, "  build-depends: base, seki\n", "  build-depends: base, seki, text <2.1\n"), "source-repository head\n",
                      "test-suite seki-public\n  type: exitcode-stdio-1.0\n  hs-source-dirs: test-public\n  main-is: Main.hs\n  build-depends: base\n\nsource-repository head\n")
        dormant = edit(suites, "  ghc-options: -threaded\n", "  ghc-options: -threaded\n  buildable: False\n")
        live = edit(suites, "  main-is: Main.hs\n  build-depends: base\n", "  main-is: Main.hs\n  buildable: False\n  build-depends: base\n")
        self.assertEqual(self.identical({"seki.cabal": dormant}, {"seki.cabal": live}), {"runtime": False, "driver": False})

    def test_a_bound_moved_from_a_disabled_test_suite_to_an_executable_is_compared(self):
        exe = edit(CABAL, "test-suite seki-test\n", "executable seki-default\n  hs-source-dirs: app\n  main-is: Main.hs\n  build-depends: base\n\ntest-suite seki-test\n")
        in_test = edit(exe, "  build-depends: base, seki\n", "  build-depends: base, seki, text <2.1\n")
        in_exe = edit(exe, "  build-depends: base\n\ntest-suite", "  build-depends: base, text <2.1\n\ntest-suite")
        self.assertEqual(self.identical({"cabal.project": "packages: .\ntests: false\n", "seki.cabal": in_test}, {"seki.cabal": in_exe}),
                         {"runtime": False, "driver": False})

    def test_a_common_stanza_named_like_the_package_counts_where_a_test_suite_imports_it(self):
        named = edit(CABAL, "common warnings\n", "common seki\n  build-depends: text <2.1\n\ncommon warnings\n")
        imported = edit(named, "test-suite seki-test\n  import: warnings\n", "test-suite seki-test\n  import: warnings, seki\n")
        self.assertEqual(self.identical({"cabal.project": "packages: .\ntests: true\n", "seki.cabal": named}, {"seki.cabal": imported}),
                         {"runtime": False, "driver": False})

    def test_a_change_only_inside_a_test_suite_stays_identical(self):
        tests = edit(edit(CABAL, "-threaded", "-threaded -rtsopts"), "  main-is: Main.hs\n  ghc-options", "  main-is: Spec.hs\n  other-modules: Seki.CoreTest\n  ghc-options")
        self.assertEqual(self.identical({}, {"seki.cabal": tests}), {"runtime": True, "driver": True})

    def test_an_executable_that_adds_no_dependency_constraint_stays_identical(self):
        daily = edit(edit(CABAL, "test-suite seki-test\n", "executable seki-daily-config\n  import: warnings\n  hs-source-dirs: test-public\n"
                                                           "  main-is: DailyConfigMain.hs\n  build-depends: base, seki\n\ntest-suite seki-test\n"),
                     "seki:seki-latency", "seki:seki-latency, seki:seki-daily-config")
        self.assertEqual(self.identical({}, {"seki.cabal": daily}), {"runtime": True, "driver": True})

    def test_a_revision_with_an_untracked_project_file_is_refused(self):
        self.commit({"cabal.project": "packages: .\n"})
        (self.repo / "cabal.project.freeze").write_text("constraints: any.text ==2.0.2\n")
        with self.assertRaisesRegex(ValueError, "cabal.project.freeze"):
            runner.parse_revisions([f"trunk={self.repo}"])


if __name__ == "__main__":
    unittest.main()
