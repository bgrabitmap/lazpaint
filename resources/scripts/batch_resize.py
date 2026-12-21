# Image list > Resize images
# (fr) Liste d'images > Redimensionner les images
# (es) Lista de imágenes > Redimensionar imágenes
# (de) Bildliste > Bilder skalieren
from lazpaint import image, imagelist, dialog

translation = dialog.translate_dict(["No checked image in the image list", "Size", "Keep pixels sharp (pixel art)?", "Images processed"])

if imagelist.get_file_count() == 0 or not any(imagelist.get_file_checked(i) for i in range(1, imagelist.get_file_count()+1)):
  dialog.show_message(translation["No checked image in the image list"])
  exit()

percent = float(dialog.input_value(translation["Size"] + " (%)", 50))
if percent <= 0:
  exit()
sharp = dialog.ask_yes_no(translation["Keep pixels sharp (pixel art)?"])
quality = image.RESAMPLE_QUALITY_NEAREST if sharp else image.RESAMPLE_QUALITY_BEST
suffix = "_" + ("%g" % percent) + "pct"

count = 0
for file_name in imagelist.iterate(False):
  width = max(1, round(image.get_width() * percent / 100))
  height = max(1, round(image.get_height() * percent / 100))
  image.resample(width, height, quality)
  base, dot, ext = file_name.rpartition(".")
  if dot == "":
    base, ext = file_name, "png"
  image.save_as(base + suffix + "." + ext, validate=True, overwrite=True, skip_options=True)
  count += 1

dialog.show_message(translation["Images processed"] + ": " + str(count))
