"""Exercise the installed launcher from a config-delivery output with fresh state.

Usage: python3 ci/check-product.py DELIVERY
"""
import hashlib
import json
import os
from pathlib import Path
import re
import socket
import subprocess
import sys
import tempfile


def prove(command, root, env, provisioned=False):
    root = Path(root).resolve()
    root.mkdir()
    env = dict(env)
    for key in ["DISPLAY", "WAYLAND_DISPLAY", "WAYLAND_SOCKET"]:
        env.pop(key, None)
    env.update(XDG_CONFIG_HOME=str(root / "config space"), XDG_STATE_HOME=str(root / "state"),
               XDG_RUNTIME_DIR=str(root / "runtime"))
    Path(env["XDG_RUNTIME_DIR"]).mkdir(mode=0o700)
    project = Path(env["XDG_CONFIG_HOME"]) / "seki"
    state = Path(env["XDG_STATE_HOME"]) / "seki"
    project.mkdir(parents=True)
    (project / "unrelated").write_text("keep me")
    if env.get("SEKI_PRODUCT_CACHED") == "1":
        # Explicit developer-only cached source acquisition; installed mode forbids repositories.
        (project / "cabal.project.local").write_text("active-repositories: hackage.haskell.org\n")

    def run(args, expected=0, overrides=None, through=command):
        result = subprocess.run([str(through), *args], env=dict(env, **(overrides or {})),
                                cwd=root, capture_output=True, text=True, timeout=240)
        print("PRODUCT", args, result.returncode, result.stdout, result.stderr, flush=True)
        assert result.returncode == expected, result
        return result

    runtime = Path(env["XDG_RUNTIME_DIR"])
    with socket.socket(socket.AF_UNIX) as sentinel:
        sentinel.bind(str(runtime / "wayland"))
        sentinel.listen()
        env["WAYLAND_DISPLAY"] = str(runtime / "wayland")
        def untouched():
            assert not (runtime / "seki/ipc.sock").exists()
            assert not (root / "startup-marker").exists()
            # Every command that calls this has exited, so a connection is already queued.
            sentinel.settimeout(0.1)
            try:
                connection, _ = sentinel.accept()
            except TimeoutError:
                return
            connection.close()
            raise AssertionError("check reached Wayland")

        run(["--check"])
        untouched()
        assert not (state / "profile").exists()
        assert (project / "unrelated").read_text() == "keep me"
        sources = {p.name: p.read_bytes() for p in project.iterdir() if p.is_file()}
        plan = json.loads((project / "dist-newstyle/cache/plan.json").read_text())
        packages = [p for p in plan["install-plan"] if p["pkg-name"] == "seki"]
        assert packages and all(p["type"] == "pre-existing" for p in packages), packages
        if provisioned:
            assert all(p["type"] == "pre-existing" for p in plan["install-plan"] if p["pkg-name"] != "seki-user")
        flags = ["exe:seki-user", "--offline", "--enable-optimization=2", "-j1"]
        # list-bin uses the same provisioned environment as the product.
        bin_command = [env["SEKI_CONFIG_ENV"], env["SEKI_CONFIG_CABAL"]] if "SEKI_CONFIG_ENV" in env else [str(command.parent / "seki-config-env"), "cabal"]
        binary = Path(subprocess.check_output([*bin_command, "--config-file=" + env.get("SEKI_CONFIG_CABAL_CONFIG", str(state / "cabal.config")), "list-bin", *flags], cwd=project, env=env, text=True).strip())
        fingerprint = lambda p: [hashlib.sha256(p.read_bytes()).hexdigest(), p.stat().st_mtime_ns]
        before = fingerprint(binary)
        repeat = run(["--check"])
        assert "Up to date" in "".join(p.read_text() for p in state.glob("build*.log"))
        assert fingerprint(binary) == before
        assert all((project / name).read_bytes() == content for name, content in sources.items())
        assert all(p.read_bytes() == binary.read_bytes() for p in state.glob("candidate*"))
        untouched()
        # A custom public candidate proves that the user's value is validated.
        main = project / "Main.hs"
        main.write_text('{-# LANGUAGE OverloadedStrings #-}\nmodule Main (main) where\nimport Seki\nmain :: IO ()\nmain = seki def{workspaces=["custom", "other"], startupHook=error "hook evaluated", manageHook=error "manage evaluated"}\n')
        run(["--check"])
        untouched()
        main.write_text(main.read_text().replace('["custom", "other"]', '["custom", "custom"]'))
        invalid = main.read_bytes()
        profile = state / "profile"
        old = root / "old-runtime"
        old.write_text("#!/bin/sh\nexit 99\n")
        old.chmod(0o500)
        profile.symlink_to(old)
        result = run(["--check"], 1)
        assert "PolicyTagError" in result.stderr
        assert profile.readlink() == old and main.read_bytes() == invalid
        untouched()
        main.write_text("not Haskell\n")
        run(["--check"], 1)
        assert profile.readlink() == old
        untouched()
        project_file = project / "cabal.project"
        project_bytes = project_file.read_bytes()
        project_file.write_text(project_file.read_text().replace("with-compiler:", "with-compiler: /missing/compiler\n--"))
        run(["--check"], 1)
        assert profile.readlink() == old
        project_file.write_bytes(project_bytes)
        # A project an older delivery generated follows the installed compiler and strips legacy archive paths.
        # The default-runtime case below needs the invalid Main.hs back afterwards.
        invalid_main = main.read_bytes()
        main.write_text('module Main (main) where\nimport Seki\nmain :: IO ()\nmain = seki def\n')
        stale = project_bytes.replace(b"packages: .", b'packages: . "/nix/store/0-old-seki-config-source/seki-0.0.1.tar.gz"')
        stale = re.sub(rb"(?m)^with-compiler: .*/ghc$", b"with-compiler: /nix/store/0-old-ghc/bin/ghc", stale)
        assert stale.count(b"/nix/store/0-old-") == 2, stale
        project_file.write_bytes(stale)
        result = run(["--check"])
        assert "at the installed seki compiler" in result.stderr
        assert project_file.read_bytes() == project_bytes
        main.write_bytes(invalid_main)
        # Restore bypasses broken source and tools; exactly two runtime arguments.
        recorded = root / "recorded"
        old.chmod(0o700)
        old.write_text('#!/bin/sh\nprintf "%s\\n" "$0" "$@" > "' + str(recorded) + '"\n')
        restore = root / "restore sentinel"
        restore.write_bytes(b"do not consume")
        run(["--restore", str(restore)], overrides={"SEKI_CONFIG_ENV": "/missing/compiler"})
        assert recorded.read_text().splitlines() == [str(profile), "--restore", str(restore)]
        assert restore.read_bytes() == b"do not consume"
        run(["--restore", "--check"], 1)
        # The wrapper exports the unresolved path it was started through; that path names the installed resources.
        installed = root / "installed delivery"
        installed.symlink_to(command.parent.parent)
        old.write_text('#!/bin/sh\nprintf "%s" "$SEKI_CONFIG_LAUNCHER" > "' + str(recorded) + '"\n')
        run(["--restore", str(restore)], overrides={"SEKI_CONFIG_LAUNCHER": "/inherited"}, through=installed / "bin/seki")
        if provisioned:
            assert recorded.read_text() == str(installed / "bin/seki"), recorded.read_text()
        answer = dict(line.split("=", 1) for line in run(["--resources"], through=installed / "bin/seki").stdout.splitlines())
        assert Path(answer["SEKI_CONFIG_GHC"]).is_file(), answer
        assert b"with-compiler: " + os.fsencode(answer["SEKI_CONFIG_GHC"]) in project_bytes
        # An unwritable/invalid state location fails check and build before runtime.
        blocked = root / "blocked"
        blocked.write_text("file")
        run(["--check"], 1, {"XDG_STATE_HOME": str(blocked)})
        run(["--build"], 1, {"XDG_STATE_HOME": str(blocked)})
        untouched()
        # With no profile, startup immediately execs seki-default with --startup-build.
        profile.unlink()
        with subprocess.Popen([str(command)], env=env, cwd=root, stdout=subprocess.PIPE, stderr=subprocess.PIPE) as process:
            try:
                sentinel.settimeout(10)
                connection, _ = sentinel.accept()
                cmdline = Path(f"/proc/{process.pid}/cmdline").read_bytes().split(b"\0")
                assert cmdline[1] == b"--startup-build", cmdline
                connection.close()
                out, err = process.communicate(timeout=10)
                print("FIRST-START-DEFAULT", process.returncode, out.decode(), err.decode(), flush=True)
                assert b"no profile yet" in err
            finally:
                if process.poll() is None:
                    process.kill()
                    process.communicate(timeout=10)
        # A dangling profile symlink falls back to seki-default with --startup-build.
        dangling = root / "missing-profile-target"
        profile.symlink_to(dangling)
        with subprocess.Popen([str(command)], env=env, cwd=root, stdout=subprocess.PIPE, stderr=subprocess.PIPE) as process:
            try:
                sentinel.settimeout(10)
                connection, _ = sentinel.accept()
                cmdline = Path(f"/proc/{process.pid}/cmdline").read_bytes().split(b"\0")
                assert cmdline[1] == b"--startup-build", cmdline
                connection.close()
                out, err = process.communicate(timeout=10)
                print("DEFAULT-ATTEMPT", process.returncode, out.decode(), err.decode(), flush=True)
                assert b"attempting shipped default WM" in err
            finally:
                if process.poll() is None:
                    process.kill()
                    process.communicate(timeout=10)
        # --build fails without touching profile when the configuration is invalid.
        run(["--build"], 1)
        assert profile.readlink() == dangling
        untouched()
        # --build validates and promotes a private copy with its delivery record; startup execs it directly.
        main.write_text('module Main (main) where\nimport Seki\nmain :: IO ()\nmain = seki def\n')
        run(["--build"])
        untouched()
        selected = profile.resolve()
        assert selected.parent == state and selected.name.startswith("candidate")
        assert selected.read_bytes() == binary.read_bytes()
        assert not selected.stat().st_mode & 0o222
        record = state / f"resources-{selected.name}"
        assert f"SEKI_CONFIG_GHC={answer['SEKI_CONFIG_GHC']}" in record.read_text().splitlines()
        with subprocess.Popen([str(command)], env=env, cwd=root, stdout=subprocess.PIPE, stderr=subprocess.PIPE) as process:
            try:
                sentinel.settimeout(10)
                connection, _ = sentinel.accept()
                cmdline = Path(f"/proc/{process.pid}/cmdline").read_bytes().split(b"\0")
                assert cmdline[0] == os.fsencode(profile) and cmdline[1] == b""
                connection.close()
            finally:
                process.kill()
                process.communicate(timeout=10)
        # An existing profile built from another delivery receives its recorded SEKI_CONFIG_* while keeping SEKI_CONFIG_LAUNCHER.
        older_compiler = "/nix/store/0-older-delivery/bin/ghc"
        record.write_text(record.read_text().replace(answer["SEKI_CONFIG_GHC"], older_compiler))
        with subprocess.Popen([str(installed / "bin/seki")], env=env, cwd=root, stdout=subprocess.PIPE, stderr=subprocess.PIPE) as process:
            try:
                sentinel.settimeout(10)
                connection, _ = sentinel.accept()
                proc_env = dict(entry.split("=", 1) for entry in Path(f"/proc/{process.pid}/environ").read_text().split("\0") if "=" in entry)
                if provisioned:
                    assert proc_env["SEKI_CONFIG_LAUNCHER"] == str(installed / "bin/seki"), proc_env
                    assert proc_env["SEKI_CONFIG_GHC"] == older_compiler, proc_env
                    assert "SEKI_CONFIG_DEFAULT" not in proc_env, proc_env
                connection.close()
            finally:
                process.kill()
                process.communicate(timeout=10)


def prove_client(client):
    with tempfile.TemporaryDirectory(prefix="seki-client-") as runtime:
        endpoint = Path(runtime) / "seki"
        endpoint.mkdir(mode=0o700)
        reply = '{"version":1,"id":"sekictl","result":{"revision":7}}'
        with socket.socket(socket.AF_UNIX) as server:
            server.bind(str(endpoint / "ipc.sock"))
            server.listen(1)
            server.settimeout(10)
            with subprocess.Popen([str(client), "workspace", "3"], env={"XDG_RUNTIME_DIR": runtime},
                                  stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True) as process:
                connection, _ = server.accept()
                with connection, connection.makefile("rwb") as stream:
                    request = json.loads(stream.readline())
                    stream.write(reply.encode() + b"\n")
                out, err = process.communicate(timeout=10)
    print("CLIENT", process.returncode, request, out, err, flush=True)
    assert request == {"version": 1, "id": "sekictl", "op": "workspace", "tag": "3"}
    assert process.returncode == 0 and out.splitlines() == [reply]


if __name__ == "__main__":
    delivery = Path(sys.argv[1]).resolve(strict=True)
    prove_client(delivery / "bin/sekictl")
    with tempfile.TemporaryDirectory(prefix="seki-smoke-") as temporary:
        home = Path(temporary) / "home"
        home.mkdir()
        env = dict(os.environ, HOME=str(home), CABAL_DIR=str(home / ".cabal"), GHC_ENVIRONMENT="-")
        prove(delivery / "bin/seki", Path(temporary) / "product", env, True)
