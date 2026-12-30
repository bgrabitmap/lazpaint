# Image list > Resize images
# (fr) Liste d'images > Redimensionner les images
# (es) Lista de imágenes > Redimensionar imágenes
# (de) Bildliste > Bilder skalieren
from lazpaint import image, imagelist, dialog

files = imagelist.checked_files()
if not files:
  exit()

translation = dialog.translate_dict(["Size", "Keep pixels sharp (pixel art)?"])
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

def resize():
  width = max(1, round(image.get_width() * percent / 100))
  height = max(1, round(image.get_height() * percent / 100))
  image.resample(width, height, quality)

imagelist.process_batch(files, target_name, resize)
