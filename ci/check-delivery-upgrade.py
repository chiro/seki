"""Check that a running session recompiles against a delivery installed after it started.

Usage: python3 ci/check-delivery-upgrade.py FIRST_DELIVERY SECOND_DELIVERY

The two config-delivery outputs must ship different prebuilt seki compilers. The
script starts a headless river whose init command runs `seki` through a link to
the first delivery, with a fresh home, configuration and state. It then points
the link at the second delivery and runs `seki --recompile`. It passes when the
new profile loads the prebuilt seki library from the second delivery.

CI does not run this script, because it needs two delivery builds and river.
"""
import json
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import tempfile
import time


def delivery_info(delivery):
    answer = dict(
        line.split("=", 1)
        for line in subprocess.check_output([str(delivery / "bin/seki"), "--resources"], text=True, timeout=30).splitlines()
    )
    compiler = Path(answer["SEKI_CONFIG_GHC"]).resolve(strict=True)
    ghc_pkg = compiler.parent / "ghc-pkg"
    lib_dir = Path(subprocess.check_output([str(ghc_pkg), "field", "seki", "library-dirs", "--simple-output"], text=True, timeout=30).strip().split()[0]).resolve(strict=True)
    return compiler, lib_dir


def check(work, first, second):
    river_executable = shutil.which("river")
    assert river_executable is not None, "river executable not found on PATH"
    first_compiler, first_lib = delivery_info(first)
    second_compiler, second_lib = delivery_info(second)
    compilers = {"first": first_compiler, "second": second_compiler}
    lib_dirs = {"first": first_lib, "second": second_lib}
    assert compilers["first"] != compilers["second"], "the deliveries ship the same compiler"
    assert lib_dirs["first"] != lib_dirs["second"], "the deliveries ship the same seki library"
    for name in ["home", "config", "state"]:
        (work / name).mkdir()
    (work / "runtime").mkdir(mode=0o700)
    link = work / "delivery"
    link.symlink_to(first)
    env = {"HOME": str(work / "home"), "PATH": f"{link}/bin:/usr/bin:/bin",
           "XDG_CONFIG_HOME": str(work / "config"), "XDG_STATE_HOME": str(work / "state"),
           "XDG_RUNTIME_DIR": str(work / "runtime"), "WLR_BACKENDS": "headless", "WLR_RENDERER": "pixman",
           "WLR_LIBINPUT_NO_DEVICES": "1"}
    init = work / "init"
    init.write_text(f"#!/bin/sh\necho $$ > '{work}/seki.pid'\nexec seki >> '{work}/session.log' 2>&1\n")
    init.chmod(0o755)
    project = work / "config/seki/cabal.project"

    def build_status():
        result = subprocess.run([str(link / "bin/sekictl"), "snapshot"], env=env, capture_output=True, text=True, timeout=30)
        return json.loads(result.stdout)["result"]["snapshot"]["build"] if result.returncode == 0 else None

    def wait(what, probe):
        deadline = time.monotonic() + 1800
        while time.monotonic() < deadline:
            value = probe()
            if value:
                return value
            assert river.poll() is None, f"river exited with {river.returncode} while waiting for {what}"
            time.sleep(1)
        raise AssertionError(f"timeout waiting for {what}:\n{(work / 'session.log').read_text()}")

    def label(mapping, value):
        return next((name for name, path in mapping.items() if str(path) == str(value)), f"neither ({value})")

    def report(phase):
        pid = int((work / "seki.pid").read_text())
        image = os.readlink(f"/proc/{pid}/exe")
        exported = next(entry.split("=", 1)[1] for entry in Path(f"/proc/{pid}/environ").read_text().split("\0") if entry.startswith("SEKI_CONFIG_GHC="))
        log = max((work / "state/seki").glob("build*.log"), key=lambda path: path.stat().st_mtime_ns)
        loaded = [Path(line.split()[2]).resolve() for line in subprocess.run(["ldd", image], capture_output=True, text=True, check=True).stdout.splitlines() if "libHSseki-" in line]
        linked = sorted({label(lib_dirs, path.parent) for path in loaded})
        compiler_lines = [line.split(":", 1)[1].strip() for line in project.read_text().splitlines() if line.startswith("with-compiler:")]
        print(f"UPGRADE {phase}")
        print(f"  link           {os.readlink(link)}")
        print(f"  session        pid {pid} runs {image}")
        print(f"  environment    SEKI_CONFIG_GHC={exported} ({label(compilers, exported)})")
        print(f"  build log      {log}: {log.read_text(errors='replace').splitlines()[0]}")
        print(f"  cabal.project  {compiler_lines} ({', '.join(label(compilers, path) for path in compiler_lines)})")
        for path in loaded:
            print(f"  ldd            {path}")
        print(f"  profile links  {', '.join(linked) or 'no seki library'}", flush=True)
        return linked, label(compilers, exported)

    with (work / "river.log").open("w") as log:
        river = subprocess.Popen([river_executable, "-no-xwayland", "-c", str(init)], env=env, stdout=log, stderr=subprocess.STDOUT)
    try:
        def first_handover():
            build = build_status()
            assert not build or build["state"] != "failed", build
            return build if (build and build["state"] == "idle" and Path(build["active_image"]).name.startswith("candidate")) else None

        started = wait("the first session", first_handover)
        assert report("session started from the first delivery") == (["first"], "first")
        os.symlink(second, work / "delivery.next")
        os.replace(work / "delivery.next", link)
        subprocess.run([str(link / "bin/seki"), "--recompile"], env=env, check=True, capture_output=True, timeout=30)

        def handed_over():
            build = build_status()
            assert not build or build["state"] != "failed", build
            return build and build["state"] == "idle" and build["active_image"] != started["active_image"]

        wait("the handover after the recompile", handed_over)
        linked, exported = report("after the link moved to the second delivery and seki --recompile")
        assert linked == ["second"], f"the recompile built against the {' and '.join(linked)} delivery"
        assert exported == "second", f"the new image's environment names the {exported} delivery"
    finally:
        river.send_signal(signal.SIGTERM)
        try:
            river.wait(timeout=10)
        except subprocess.TimeoutExpired:
            river.kill()


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    first, second = (Path(argument).resolve(strict=True) for argument in sys.argv[1:])
    with tempfile.TemporaryDirectory(prefix="seki-upgrade-") as temporary:
        check(Path(temporary), first, second)
