# Render > Stripes
# (fr) Rendu > Rayures
# (es) Renderizar > Rayas
# (de) Rendering > Streifen
from lazpaint import tools, image, layer, dialog
import math

translation = dialog.translate_dict(["Stripe width", "Angle"])

stripe = float(dialog.input_value(translation["Stripe width"] + " (px)", 16))
angle = float(dialog.input_value(translation["Angle"] + " (°)", 45))
if stripe < 1:
  exit()

width, height = image.get_size()
# stripes of the pen color separated by transparent stripes of the same width,
# drawn as thick lines long enough to cross the whole canvas
direction = (math.cos(math.radians(angle)), -math.sin(math.radians(angle)))
normal = (-direction[1], direction[0])
center = (width / 2, height / 2)
half_length = math.hypot(width, height)

previous_pen_width = tools.get_pen_width()
image.do_begin()
layer.new()
layer.set_name(dialog.get_script_name())
tools.choose(tools.PEN)
tools.set_pen_width(stripe)
k = -math.ceil(half_length / (2 * stripe))
while k * 2 * stripe < half_length:
  d = k * 2 * stripe
  cx = center[0] + normal[0] * d
  cy = center[1] + normal[1] * d
  tools.mouse([(cx - direction[0] * half_length, cy - direction[1] * half_length),
               (cx + direction[0] * half_length, cy + direction[1] * half_length)])
  k += 1
tools.set_pen_width(previous_pen_width)
image.do_end()
