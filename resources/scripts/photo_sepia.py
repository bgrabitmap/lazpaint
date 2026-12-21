# Photo > Sepia
# (fr) Photo > Sépia
# (es) Foto > Sepia
# (de) Foto > Sepia
from lazpaint import image, colors, dialog, layer

if layer.is_empty():
  dialog.show_message(dialog.translate_text("Layer is empty"))
  exit()

image.do_begin()
colors.grayscale()
colors.colorize(hue_angle=35, saturation=0.35, correction=True)
image.do_end()
