#!/usr/bin/env python3
import os
from pathlib import Path
import subprocess
import sys
import tempfile

# 验证实际发行包的布局、控制文件和维护脚本。

# 执行命令并把失败输出带回异常。
def run(args, cwd=None):
    result = subprocess.run(args, cwd=cwd, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    if result.returncode:
        raise RuntimeError(result.stdout)
    return result.stdout

# 解包核对发行版本、系统布局和维护脚本。
def main():
    deb = Path(sys.argv[1])
    version = sys.argv[2]
    with tempfile.TemporaryDirectory(prefix="chusql-deb-test-") as temporary:
        root = Path(temporary)
        fields = run(["dpkg-deb", "-f", str(deb), "Package", "Version", "Architecture", "Depends"])
        assert "Package: chusql" in fields and f"Version: {version}" in fields, fields
        assert "Architecture: amd64" in fields and "libgmp10" in fields and "libc6 (>= 2.34)" in fields, fields
        print("PASS package-deb builds control metadata", flush=True)
        (root / "root").mkdir()
        run(["dpkg-deb", "-x", str(deb), str(root / "root")])
        tree = root / "root"
        assert (tree / "usr/lib/chusql/bin/chusql-server").is_file()
        assert not (tree / "usr/lib/chusql/static").exists()
        assert os.access(tree / "usr/lib/chusql/bin/chusql-server", os.X_OK)
        for name in ("csql", "csql-bootstrap", "chusql-server"):
            link = tree / "usr/bin" / name
            assert link.is_symlink(), f"missing /usr/bin/{name} link"
            assert link.resolve(strict=False).is_file(), f"broken /usr/bin/{name} link"
        unit = (tree / "usr/lib/systemd/system/chusql-server.service").read_text()
        assert "User=chusql" in unit and "--config /etc/chusql/settings.toml" in unit, unit
        settings = (tree / "etc/chusql/settings.toml").read_text()
        assert "@DATA_DIR@" not in settings and 'data_dir = "/var/lib/chusql"' in settings, settings
        assert 'log_files = "/var/log/chusql"' in settings, settings
        print("PASS package-deb lays out programs, links, unit and settings", flush=True)
        control = root / "control"
        run(["dpkg-deb", "--control", str(deb), str(control)])
        assert (control / "conffiles").read_text().strip() == "/etc/chusql/settings.toml"
        for name in ("postinst", "prerm", "postrm"):
            run(["sh", "-n", str(control / name)])
        postinst = (control / "postinst").read_text()
        assert "adduser --system" in postinst and "--password-stdin" in postinst, postinst
        assert "systemctl restart chusql-server.service" in postinst, postinst
        postrm = (control / "postrm").read_text()
        assert "rm -rf /var/lib/chusql" in postrm and "deluser --system chusql" in postrm, postrm
        print("PASS package-deb maintainer scripts create and purge the system state", flush=True)


if __name__ == "__main__":
    try:
        main()
    except (AssertionError, RuntimeError) as error:
        print(f"FAIL {error}", file=sys.stderr)
        raise SystemExit(1)
