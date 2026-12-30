"""Run with python3 test_batch.py /path/to/lazpaint (under xvfb-run on Linux).

Use the real image list, scripts and codecs. Only the script dialogs are stubbed.
"""
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path


def check(executable, work):
    app = Path(shutil.copy2(executable, work))
    scripts = work / "scripts"
    shutil.copytree(Path(__file__).resolve().parents[3] / "resources/scripts", scripts)
    (work / "lazpaint.ini").write_text("[General]\nConfigFile=test.ini\n")

    def run(*args):
        subprocess.run([str(app), *args], cwd=work, check=True, timeout=30)

    bmp, png, jpg = (work / ("photo." + ext) for ext in ("bmp", "png", "jpg"))
    run("-new", "12,16", str(bmp))
    run("-new", "20,30", str(png))
    original = bmp.read_bytes()

    def batch(files, script="convert", remember="", replace=False):
        config = "[Startup]\nRememberSaveFormat=1\n"
        if remember:
            config += f"SaveExtensions=*.{remember};*.{remember.upper()};*.{remember.title()}\n"
        (work / "test.ini").write_text(config)
        log = work / "messages.txt"
        log.write_text("")
        probe = scripts / "probe.py"
        setup = f"""
from lazpaint import imagelist, dialog
imagelist.clear()
imagelist.add_files({[str(f) for f in files]!r})
def log_message(message):
  with open({str(log)!r}, "a", encoding="utf-8") as out:
    print(message, file=out)
dialog.input_text = lambda *args: "jpg"
dialog.input_value = lambda *args: 50
dialog.show_message = log_message
dialog.ask_yes_no = lambda message: log_message("?") or {replace}
"""
        source = (scripts / f"batch_{script}.py").read_text(encoding="utf-8")
        probe.write_text(setup + source, encoding="utf-8")
        run("-script", str(probe), "-quit")
        messages = log.read_text(encoding="utf-8")
        assert messages, "No batch summary"
        assert bmp.read_bytes() == original, "Source overwritten"
        return messages

    messages = batch([bmp], remember="bmp")
    assert "?" not in messages and jpg.read_bytes().startswith(b"\xff\xd8")
    jpg.unlink()

    other = work / "other.bmp"
    shutil.copyfile(bmp, other)
    messages = batch([bmp, png, other])
    assert not jpg.exists() and (work / "other.jpg").exists()
    assert ": 2" in messages and ": 1" in messages and "?" not in messages

    resized = work / "photo_50pct.png"
    shutil.copyfile(png, resized)
    messages = batch([bmp], "resize", "png")
    assert messages.count("?") == 1  # Pixel art only
    assert resized.read_bytes() == png.read_bytes()
    assert (work / "photo_50pct.bmp").read_bytes()[:2] == b"BM"

    jpg.write_bytes(b"keep")
    assert batch([bmp]).count("?") == 1 and jpg.read_bytes() == b"keep"
    assert batch([bmp], replace=True).count("?") == 1
    assert jpg.read_bytes().startswith(b"\xff\xd8")
    before = jpg.read_bytes()
    assert "?" not in batch([png, jpg], replace=True)
    assert jpg.read_bytes() == before, "Checked input overwritten"


if __name__ == "__main__":
    with tempfile.TemporaryDirectory() as directory:
        check(Path(sys.argv[1]).resolve(), Path(directory))
    print("Batch save checks passed")
