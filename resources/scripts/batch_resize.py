# Image list > Resize images
# (fr) Liste d'images > Redimensionner les images
# (es) Lista de imágenes > Redimensionar imágenes
# (de) Bildliste > Bilder skalieren
from lazpaint import image, imagelist, dialog
import glob

translation = dialog.translate_dict(["No checked image in the image list", "Size", "Keep pixels sharp (pixel art)?",
                                     "Images processed", "%1 file(s) already exist. Replace them?", "Files skipped"])

if imagelist.get_file_count() == 0 or not any(imagelist.get_file_checked(i) for i in range(1, imagelist.get_file_count()+1)):
  dialog.show_message(translation["No checked image in the image list"])
  exit()

percent = float(dialog.input_value(translation["Size"] + " (%)", 50))
if percent <= 0:
  exit()
sharp = dialog.ask_yes_no(translation["Keep pixels sharp (pixel art)?"])
quality = image.RESAMPLE_QUALITY_NEAREST if sharp else image.RESAMPLE_QUALITY_BEST
suffix = "_" + ("%g" % percent) + "pct"

def target_name(file_name):
  base, dot, ext = file_name.rpartition(".")
  if dot == "":
    base, ext = file_name, "png"
  return base + suffix + "." + ext

# Ask once whether to replace the files that already exist; if not, skip them.
checked_files = [imagelist.get_file_name(i) for i in range(1, imagelist.get_file_count() + 1)
                 if imagelist.get_file_checked(i)]
existing = set(target for target in (target_name(f) for f in checked_files)
               if target is not None and glob.glob(glob.escape(target)))
replace = True
if existing:
  replace = dialog.ask_yes_no(translation["%1 file(s) already exist. Replace them?"].replace("%1", str(len(existing))))

count = 0
skipped = 0
for file_name in imagelist.iterate(False):
  target = target_name(file_name)
  if not replace and target in existing:
    skipped += 1
    continue
  width = max(1, round(image.get_width() * percent / 100))
  height = max(1, round(image.get_height() * percent / 100))
  image.resample(width, height, quality)
  image.save_as(target, validate=True, overwrite=True, skip_options=True)
  count += 1

message = translation["Images processed"] + ": " + str(count)
if skipped > 0:
  message += "\n" + translation["Files skipped"] + ": " + str(skipped)
dialog.show_message(message)
