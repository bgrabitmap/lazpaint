# Image list > Convert images
# (fr) Liste d'images > Convertir les images
# (es) Lista de imágenes > Convertir imágenes
# (de) Bildliste > Bilder umwandeln
from lazpaint import image, imagelist, dialog
import glob

translation = dialog.translate_dict(["No checked image in the image list", "File extension",
                                     "Images processed", "%1 file(s) already exist. Replace them?", "Files skipped"])

if imagelist.get_file_count() == 0 or not any(imagelist.get_file_checked(i) for i in range(1, imagelist.get_file_count()+1)):
  dialog.show_message(translation["No checked image in the image list"])
  exit()

extension = dialog.input_text(translation["File extension"] + " (png, jpg, webp...)", "png").strip().lstrip(".").lower()
if extension == "":
  exit()

def target_name(file_name):
  # files already in the chosen format are left as they are
  if file_name.rpartition(".")[2].lower() == extension:
    return None
  return image.change_file_extension(file_name, extension)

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
  if target is None:
    continue
  if not replace and target in existing:
    skipped += 1
    continue
  image.save_as(target, validate=True, overwrite=True, skip_options=True)
  count += 1

message = translation["Images processed"] + ": " + str(count)
if skipped > 0:
  message += "\n" + translation["Files skipped"] + ": " + str(skipped)
dialog.show_message(message)
