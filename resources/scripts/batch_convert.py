# Image list > Convert images
# (fr) Liste d'images > Convertir les images
# (es) Lista de imágenes > Convertir imágenes
# (de) Bildliste > Bilder umwandeln
from lazpaint import image, imagelist, dialog

translation = dialog.translate_dict(["No checked image in the image list", "File extension", "Images processed"])

if imagelist.get_file_count() == 0 or not any(imagelist.get_file_checked(i) for i in range(1, imagelist.get_file_count()+1)):
  dialog.show_message(translation["No checked image in the image list"])
  exit()

extension = dialog.input_text(translation["File extension"] + " (png, jpg, webp...)", "png").strip().lstrip(".").lower()
if extension == "":
  exit()

count = 0
for file_name in imagelist.iterate(False):
  if file_name.rpartition(".")[2].lower() == extension:
    continue
  image.save_as(image.change_file_extension(file_name, extension), validate=True, overwrite=False, skip_options=True)
  count += 1

dialog.show_message(translation["Images processed"] + ": " + str(count))
