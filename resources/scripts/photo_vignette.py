# Photo > Vignette
# (fr) Photo > Vignettage
# (es) Foto > Viñeta
# (de) Foto > Vignette
from lazpaint import image, layer, filters, colors, dialog

translation = dialog.translate_dict(["Strength"])

strength = float(dialog.input_value(translation["Strength"] + " (%)", 60))
if strength <= 0:
  exit()
strength = min(strength, 100) / 100

# black layer whose opacity increases from the middle of the image to the corners
image.do_begin()
layer.new()
layer.set_name(dialog.get_script_name())
layer.fill(colors.BLACK)
distance = "sqrt(((x-0.5)*2)^2+((y-0.5)*2)^2)/sqrt(2)"
filters.filter_function(alpha="%g*max(0,(%s-0.35)/0.65)^2" % (strength, distance), gamma_correction=False)
image.do_end()
