# Guides > Rule of thirds
# (fr) Repères > Règle des tiers
# (es) Guías > Regla de los tercios
# (de) Hilfslinien > Drittel-Regel
from lazpaint import tools, image, layer, dialog

width, height = image.get_size()

image.do_begin()
layer.new()
layer.set_name(dialog.get_script_name())
tools.choose(tools.PEN)
for fraction in (1/3, 2/3):
  x = round((width - 1) * fraction)
  y = round((height - 1) * fraction)
  tools.mouse([(x, 0), (x, height - 1)])
  tools.mouse([(0, y), (width - 1, y)])
image.do_end()
