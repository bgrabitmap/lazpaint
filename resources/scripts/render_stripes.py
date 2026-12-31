# Render > Stripes
# (fr) Rendu > Rayures
# (es) Renderizar > Rayas
# (de) Rendering > Streifen
from lazpaint import tools, image, layer, dialog, filters
import math

# The pattern is computed for each pixel with the Function filter, in one
# step whatever the number of lines.
PX = "round(x*width)"
PY = "round(y*height)"

def num(value):
  return repr(float(value))

def coverage(distance, line_width):
  # antialiased coverage of a line of the given width at this distance
  return "max(0.0,min(1.0,%s-(%s)))" % (num(line_width / 2 + 0.5), distance)

def nearest(value, step):
  # signed distance from value to the nearest multiple of step
  return "((%s)-%s*round((%s)/%s))" % (value, num(step), value, num(step))

def draw_with_pen_color(alpha):
  pen = tools.get_fore_color()
  filters.filter_function(red=num(pen.red / 255), green=num(pen.green / 255), blue=num(pen.blue / 255),
                          alpha="(%s)*%s" % (alpha, num(pen.alpha / 255)), gamma_correction=False)

translation = dialog.translate_dict(["Stripe width", "Angle"])

stripe = float(dialog.input_value(translation["Stripe width"] + " (px)", 16))
angle = float(dialog.input_value(translation["Angle"] + " (°)", 45))
if stripe < 1:
  exit()

width, height = image.get_size()
# stripes of the pen color separated by transparent stripes of the same width
normal_x = math.sin(math.radians(angle))
normal_y = math.cos(math.radians(angle))
across = "(%s-%s)*%s+(%s-%s)*%s" % (PX, num((width - 1) / 2), num(normal_x), PY, num((height - 1) / 2), num(normal_y))

image.do_begin()
layer.new(dialog.get_script_name())
draw_with_pen_color(coverage("abs" + nearest(across, 2 * stripe), stripe))
image.do_end()
