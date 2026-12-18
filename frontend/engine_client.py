"""Thin client for the CATA R engine.

Runs Rscript as a subprocess and reads the results folder it writes.
This module does NO statistics: all analysis happens in R.
"""
import json
import os
import shutil
import subprocess
import tempfile
from pathlib import Path


class EngineError(Exception):
    """An error from the engine, with a code and a message safe to show to a user."""

    def __init__(self, code, message, check="", detail=""):
        super().__init__(message)
        self.code = code
        self.message = message
        self.check = check
        self.detail = detail


def _registry_install_paths():
    """Read R install locations registered by the Windows R installer (if available)."""
    if os.name != "nt":
        return []
    try:
        import winreg
    except ImportError:
        return []

    paths = []
    views = [winreg.KEY_WOW64_64KEY, winreg.KEY_WOW64_32KEY]
    for hive in (winreg.HKEY_CURRENT_USER, winreg.HKEY_LOCAL_MACHINE):
        for view in views:
            try:
                with winreg.OpenKey(hive, r"SOFTWARE\R-core\R", 0, winreg.KEY_READ | view) as key:
                    try:
                        value, _ = winreg.QueryValueEx(key, "InstallPath")
                        if value:
                            paths.append(value)
                    except OSError:
                        pass
            except OSError:
                pass
    return paths


def _rscript_under(root):
    """Return the newest Rscript.exe directly inside an R install root, if any."""
    root = Path(root)
    if not root.is_dir():
        return None
    candidates = [
        root / "bin" / "Rscript.exe",
        root / "bin" / "x64" / "Rscript.exe",
    ]
    for version_dir in sorted(root.glob("R-*"), reverse=True):
        candidates.extend([
            version_dir / "bin" / "Rscript.exe",
            version_dir / "bin" / "x64" / "Rscript.exe",
        ])
    for candidate in candidates:
        if candidate.is_file():
            return str(candidate)
    return None


def find_rscript():
    """Locate Rscript.exe / Rscript: env var, bundled copy, PATH, registry, then install dirs."""
    env = os.environ.get("CATA_RSCRIPT")
    if env and Path(env).is_file():
        return env

    bundled = Path(__file__).resolve().parent.parent / "r" / "bin" / "Rscript.exe"
    if bundled.is_file():
        return str(bundled)

    on_path = shutil.which("Rscript")
    if on_path:
        return on_path

    roots = list(_registry_install_paths())
    local_app_data = os.environ.get("LOCALAPPDATA")
    if local_app_data:
        roots.append(str(Path(local_app_data) / "Programs" / "R"))
    roots.append(str(Path(os.environ.get("ProgramFiles", r"C:\Program Files")) / "R"))
    program_files_x86 = os.environ.get("ProgramFiles(x86)")
    if program_files_x86:
        roots.append(str(Path(program_files_x86) / "R"))
    roots.append(r"C:\R")

    for root in roots:
        found = _rscript_under(root)
        if found:
            return found

    raise EngineError(
        "R_NOT_FOUND",
        "R could not be found on this computer. Please install R or set CATA_RSCRIPT.",
        "rscript",
    )


def find_run_script():
    """Locate the engine's command-line script (inst/run.R in the repo)."""
    script = Path(__file__).resolve().parent.parent / "inst" / "run.R"
    if not script.is_file():
        raise EngineError(
            "ENGINE_SCRIPT_MISSING",
            "The analysis engine files are missing. Please reinstall the application.",
            "run_script",
        )
    return script


def run_analysis(input_csv, settings=None, out_dir=None, timeout=300):
    """Run the R engine on a long-format CSV.

    Returns {"out_dir": Path, "results": dict, "report_xlsx": Path | None}.
    Raises EngineError with a user-readable message on any failure.
    """
    input_csv = Path(input_csv).resolve()
    if not input_csv.is_file():
        raise EngineError(
            "INPUT_NOT_FOUND", "The data file could not be found: " + str(input_csv), "input_file"
        )

    out = Path(out_dir) if out_dir else Path(tempfile.mkdtemp(prefix="cata_"))
    out.mkdir(parents=True, exist_ok=True)

    settings_path = out / "settings_used.json"
    settings_path.write_text(json.dumps(settings or {}, indent=2), encoding="utf-8")

    cmd = [
        find_rscript(),
        str(find_run_script()),
        "--input", str(input_csv),
        "--settings", str(settings_path),
        "--out", str(out),
    ]

    try:
        proc = subprocess.run(
            cmd,
            capture_output=True,
            text=True,
            encoding="utf-8",
            errors="replace",
            timeout=timeout,
            creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0),
        )
    except subprocess.TimeoutExpired:
        raise EngineError(
            "TIMEOUT", "The analysis took too long and was stopped.", "timeout"
        )

    if proc.returncode != 0:
        err_file = out / "error.json"
        if err_file.is_file():
            e = json.loads(err_file.read_text(encoding="utf-8"))
            raise EngineError(
                e.get("code", "ERROR"), e.get("message", "Analysis failed."), e.get("check", "")
            )
        raise EngineError(
            "ENGINE_CRASH",
            "The analysis engine stopped unexpectedly.",
            "process",
            detail=(proc.stderr or "")[-2000:],
        )

    results_file = out / "results.json"
    if not results_file.is_file():
        raise EngineError(
            "NO_RESULTS", "The analysis finished but produced no results file.", "results_file"
        )

    results = json.loads(results_file.read_text(encoding="utf-8"))
    report_path = out / "report.xlsx"
    return {
        "out_dir": out,
        "results": results,
        "report_xlsx": report_path if report_path.is_file() else None,
    }
