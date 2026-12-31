from lazpaint import command, dialog, image
from collections import Counter
import glob
import platform

if __name__ == "__main__":
  dialog.show_message("Library to act on the image list.")

UNCHECK_OFF = 'UncheckOff'
UNCHECK_ON_OPEN = 'UncheckOnOpen'
UNCHECK_ON_SAVE = 'UncheckOnSave'

def get_file_count() -> int:
  return command.send("ImageListGetFileCount?")

def get_selected_index() -> int:
  return command.send("ImageListGetSelectedIndex?")

def set_selected_index(index: int):
  command.send("ImageListSetSelectedIndex", Index=index)

def add_files(file_names: list) -> int:
  if isinstance(file_names, str):
    file_names = glob.glob(file_names)
  return command.send("ImageListAddFiles?", FileNames=file_names)

def index_of_file(file_name: str) -> int:
  return command.send("ImageListIndexOfFileName?", FileName=file_name)

def get_file_name(index = None) -> str:
  return command.send("ImageListGetFileName?", Index=index)

def remove_index(index: int):
  command.send("ImageListRemoveIndex", Index=index)

def remove_unchecked():
  command.send("ImageListRemoveUnchecked")

def remove_all():
  command.send("ImageListRemoveAll")

def clear():
  remove_all()

def uncheck_nonexistent():
  command.send("ImageListUncheckNonExistent")

def open_first(skip_save) -> bool:
  return command.send("ImageListOpenFirst?", SkipSave=skip_save)

def open_selected(skip_save):
  return command.send("ImageListOpenSelected", SkipSave=skip_save)

def open_next(skip_save, silent = True, can_cycle = False) -> bool:
  return command.send("ImageListOpenNext?", SkipSave=skip_save, Silent=silent, CanCycle=can_cycle)

def open_previous(skip_save, silent = True, can_cycle = False) -> bool:
  return command.send("ImageListOpenPrevious?", SkipSave=skip_save, Silent=silent, CanCycle=can_cycle)

def iterate(skip_save):
  if open_first(skip_save):
    yield get_file_name()
    while open_next(skip_save):
      yield get_file_name()

def checked_files():
  files = [get_file_name(i) for i in range(1, get_file_count() + 1) if get_file_checked(i)]
  if not files:
    dialog.show_message(dialog.translate_text("No checked image in the image list"))
  return files

def process_batch(files, target_name, transform=None):
  """Reserve destinations before opening any image. None means no conversion."""
  translation = dialog.translate_dict(["Images processed", "Files skipped",
      "Files skipped because of conflicting names", "%1 file(s) already exist. Replace them?"])

  # Be conservative on systems where file names usually ignore case.
  insensitive = platform.system() in ("Windows", "Darwin")
  def key(path):
    return path.casefold() if insensitive else path

  sources = {key(f) for f in files}
  planned = {f: target_name(f) for f in files}
  counts = Counter(key(t) for t in planned.values() if t is not None)
  # Never overwrite another input or let two inputs share one output.
  targets = {f: t for f, t in planned.items() if t is not None and
             key(t) not in sources and counts[key(t)] == 1}
  conflicts = sum(counts.values()) - len(targets)
  total = len(targets)

  existing = {t for t in targets.values() if glob.glob(glob.escape(t))}
  if existing:
    question = translation["%1 file(s) already exist. Replace them?"]
    if not dialog.ask_yes_no(question.replace("%1", str(len(existing)))):
      targets = {f: t for f, t in targets.items() if t not in existing}

  count = 0
  if targets:
    for f in iterate(False):
      target = targets.pop(f, None)
      if target is None:
        continue
      if transform is not None:
        transform()
      # Only previously confirmed paths may be overwritten without a prompt.
      if image.save_as(target, validate=True, overwrite=target in existing, skip_options=True):
        count += 1

  message = translation["Images processed"] + ": " + str(count)
  skipped = total - count
  if skipped:
    message += "\n" + translation["Files skipped"] + ": " + str(skipped)
  if conflicts:
    message += "\n" + translation["Files skipped because of conflicting names"] + ": " + str(conflicts)
  dialog.show_message(message)

def get_file_checked(index = None) -> bool:
  return command.send("ImageListGetFileChecked?", Index=index)

def set_file_checked(index = None, checked = True) -> bool:
  return command.send("ImageListSetFileChecked", Index=index, Checked=checked)

def get_auto_uncheck_mode() -> str:
  return command.send("ImageListGetAutoUncheckMode?")

def set_auto_uncheck_mode(mode: str):
  command.send("ImageListSetAutoUncheckMode", Mode=mode)

def get_auto_zoom_fit() -> bool:
  return command.send("ImageListGetAutoZoomFit?")

def set_auto_zoom_fit(enabled: bool):
  command.send("ImageListSetAutoZoomFit", Enabled=enabled)

