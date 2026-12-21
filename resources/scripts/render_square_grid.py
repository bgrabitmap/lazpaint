# Render > Square grid
# (fr) Rendu > Grille carrée
# (es) Renderizar > Cuadrícula
# (de) Rendering > Quadratisches Raster
from lazpaint import tools, image, layer, dialog

translation = dialog.translate_dict(["Horizontal lines", "Vertical lines", "Canvas percentage", "At least 2 lines are needed in each direction"])

h_lines = int(dialog.input_value(translation["Horizontal lines"], 5))
v_lines = int(dialog.input_value(translation["Vertical lines"], 5))
canvas_pct = float(dialog.input_value(translation["Canvas percentage"] + " (%)", 80))

if h_lines < 2 or v_lines < 2:
  dialog.show_message(translation["At least 2 lines are needed in each direction"])
  exit()
if canvas_pct <= 0:
  exit()

# Lines are drawn on pixel coordinates 0 to width-1, so that at 100 %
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
offset = 0.5 if round(tools.get_pen_width()) % 2 == 0 else 0
start_x = (width - grid_w) // 2 + offset
start_y = (height - grid_h) // 2 + offset

image.do_begin()
layer.new()
layer.set_name(dialog.get_script_name())
tools.choose(tools.PEN)

for i in range(v_lines):
  x = start_x + i * spacing
  tools.mouse([(x, start_y), (x, start_y + grid_h)])

for j in range(h_lines):
  y = start_y + j * spacing
  tools.mouse([(start_x, y), (start_x + grid_w, y)])

image.do_end()
