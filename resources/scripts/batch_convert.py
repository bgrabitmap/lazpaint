# Image list > Convert images
# (fr) Liste d'images > Convertir les images
# (es) Lista de imágenes > Convertir imágenes
# (de) Bildliste > Bilder umwandeln
from lazpaint import image, imagelist, dialog

files = imagelist.checked_files()
if not files:
  exit()

prompt = dialog.translate_text("File extension") + " (png, jpg, webp...)"
extension = dialog.input_text(prompt, "png").strip().lstrip(".").lower()
if not extension:
  exit()
if not extension.isalnum():
  dialog.show_message(dialog.translate_text("This file extension is not supported."))
  exit()

def target_name(file_name):
  # files already in the chosen format are left as they are
  if file_name.rpartition(".")[2].lower() == extension:
    return None
  return image.change_file_extension(file_name, extension)

imagelist.process_batch(files, target_name)
