"""CATA Analysis window. Collects a data file and displays results; no statistics here."""
import os
import subprocess
import sys
from pathlib import Path

import webview

from data_import import inspect_file, prepare_input
from engine_client import EngineError, run_analysis

HERE = Path(__file__).resolve().parent
OUT_DIR = HERE.parent / "out"

DEFAULT_SETTINGS = {
    "schema_version": "1.0",
    "alpha": 0.05,
    "correction": "bonferroni",
    "pairwise_method": "sheskin",
    "analyses": ["contingency", "cochran_q", "pairwise", "chisq", "ca", "pca", "ideal"],
    "ideal_product_name": "Ideal",
    "exclude_ideal_from_q": True,
}


class Api:
    def choose_file(self):
        dialog_enum = getattr(webview, "FileDialog", None)
        open_type = dialog_enum.OPEN if dialog_enum else webview.OPEN_DIALOG
        result = webview.windows[0].create_file_dialog(
            open_type,
            allow_multiple=False,
            file_types=("Excel or CSV files (*.xlsx;*.csv)",),
        )
        return result[0] if result else None

    def inspect(self, path):
        try:
            return dict(ok=True, **inspect_file(path))
        except EngineError as e:
            return {"ok": False, "message": e.message}

    def run(self, path, sheet=None, user_settings=None):
        settings = dict(DEFAULT_SETTINGS)
        if isinstance(user_settings, dict):
            settings.update(user_settings)
        try:
            prepared = prepare_input(path, sheet, OUT_DIR)
            res = run_analysis(prepared["path"], settings, out_dir=OUT_DIR)
        except EngineError as e:
            return {"ok": False, "code": e.code, "message": e.message}
        return {
            "ok": True,
            "doc": res["results"],
            "out_dir": str(res["out_dir"]),
            "report_xlsx": str(res["report_xlsx"]) if res["report_xlsx"] else None,
            "converted": str(prepared["path"]),
            "reshaped": prepared["reshaped"],
        }

    def open_path(self, target):
        p = Path(target)
        if not p.exists():
            return {"ok": False, "message": "Path does not exist: " + str(p)}
        try:
            if sys.platform.startswith("win"):
                os.startfile(str(p))
            elif sys.platform == "darwin":
                subprocess.Popen(["open", str(p)])
            else:
                subprocess.Popen(["xdg-open", str(p)])
            return {"ok": True}
        except Exception as e:
            return {"ok": False, "message": str(e)}


if __name__ == "__main__":
    webview.create_window(
        "CATA Analysis",
        url=str(HERE / "ui.html"),
        js_api=Api(),
        width=1200,
        height=860,
    )
    webview.start()
