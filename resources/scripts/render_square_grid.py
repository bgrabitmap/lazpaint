# Render > Square grid
# (fr) Rendu > Grille carrée
# (es) Renderizar > Cuadrícula
# (de) Rendering > Quadratisches Raster
from lazpaint import tools, image, layer, dialog, filters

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

translation = dialog.translate_dict(["Horizontal lines", "Vertical lines", "Canvas percentage", "At least 2 lines are needed in each direction"])

h_lines = int(dialog.input_value(translation["Horizontal lines"], 5))
v_lines = int(dialog.input_value(translation["Vertical lines"], 5))
canvas_pct = float(dialog.input_value(translation["Canvas percentage"] + " (%)", 80))

if h_lines < 2 or v_lines < 2:
  dialog.show_message(translation["At least 2 lines are needed in each direction"])
  exit()
if canvas_pct <= 0:
  exit()

# Lines are on pixel coordinates 0 to width-1, so that at 100 %
# the first and last lines are on the borders of the canvas.
width = image.get_width() - 1
height = image.get_height() - 1

# The squares must fit in the given percentage of the canvas in both directions.
# A whole number of pixels keeps all squares the same size.
spacing = int(min(width * canvas_pct / 100 / (v_lines - 1),
                  height * canvas_pct / 100 / (h_lines - 1)))
if spacing < 1:
  spacing = 1
grid_w = spacing * (v_lines - 1)
grid_h = spacing * (h_lines - 1)

# Pixel centers have integer coordinates: an odd pen width is sharp on them,
# an even pen width between them.
pen_width = tools.get_pen_width()
offset = 0.5 if round(pen_width) % 2 == 0 else 0
start_x = (width - grid_w) // 2 + offset
start_y = (height - grid_h) // 2 + offset

def segments(pos, other, start, count, other_start, other_length):
  # distance to the nearest of count lines, and to the span of the lines
  index = "min(%s,max(0.0,round((%s-%s)/%s)))" % (num(count - 1), pos, num(start), num(spacing))
  across = "abs(%s-%s-%s*%s)" % (pos, num(start), num(spacing), index)
  along = "max(0.0,max(%s-%s,%s-%s))" % (num(other_start), other, other, num(other_start + other_length))
  return "%s*%s" % (coverage(across, pen_width), coverage(along, pen_width))

image.do_begin()
layer.new(dialog.get_script_name())
draw_with_pen_color("max(%s,%s)" % (segments(PX, PY, start_x, v_lines, start_y, grid_h),
                                    segments(PY, PX, start_y, h_lines, start_x, grid_w)))
image.do_end()
