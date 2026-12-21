# Guides > Rule of thirds
# (fr) Repères > Règle des tiers
# (es) Guías > Regla de los tercios
# (de) Hilfslinien > Drittel-Regel
from lazpaint import tools, image, layer, dialog

# The lines are shapes of a vector layer, so they can be edited afterwards.
def draw_lines(lines):
  previous_options = tools.get_shape_options()
  tools.choose(tools.POLYGON)
  tools.set_shape_options([tools.SHAPE_OPTION_DRAW_SHAPE])
  for points in lines:
    for point in points:
      tools.mouse(point)
    tools.keys("Return")
  tools.choose(tools.HAND)
  tools.set_shape_options(previous_options)

# odd pen widths are sharp on pixel centers, even ones between pixels
offset = 0.5 if round(tools.get_pen_width()) % 2 == 0 else 0
def at_pixel(value):
  return round(value) + offset

width, height = image.get_size()
lines = []
for fraction in (1/3, 2/3):
  x = at_pixel((width - 1) * fraction)
  y = at_pixel((height - 1) * fraction)
  lines.append([(x, 0), (x, height - 1)])
  lines.append([(0, y), (width - 1, y)])

image.do_begin()
layer.new(dialog.get_script_name(), vectorial=True)
draw_lines(lines)
image.do_end()
