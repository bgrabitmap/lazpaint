# Photo > Duotone
# (fr) Photo > Bichromie
# (es) Foto > Duotono
# (de) Foto > Duplex
from lazpaint import image, layer, filters, tools, colors, dialog

if layer.is_empty():
  dialog.show_message(dialog.translate_text("Layer is empty"))
  exit()

# dark areas take the pen color, light areas the back color
dark = tools.get_fore_color()
light = tools.get_back_color()

# L is the perceptual lightness (0..1)
def channel(dark_value, light_value):
  return "%g+(%g)*L" % (dark_value / 255, (light_value - dark_value) / 255)

image.do_begin()
filters.filter_function(red=channel(dark.red, light.red), green=channel(dark.green, light.green),
  blue=channel(dark.blue, light.blue), gamma_correction=False)
image.do_end()
