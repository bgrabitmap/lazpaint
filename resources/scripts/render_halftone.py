# Render > Halftone
# (fr) Rendu > Trame de points
# (es) Renderizar > Semitono
# (de) Rendering > Rasterpunkte
from lazpaint import tools, image, layer, dialog

translation = dialog.translate_dict(["Dot spacing"])

spacing = int(dialog.input_value(translation["Dot spacing"] + " (px)", 8))
if spacing < 2:
  exit()

width, height = image.get_size()
columns = max(1, (width + spacing - 1) // spacing)
rows = max(1, (height + spacing - 1) // spacing)

# average color of each cell: merge the layers and reduce the image, then undo
image.do_begin()
image.flatten()
image.resample(columns, rows, image.RESAMPLE_QUALITY_BOX)
cells = layer.get_image(0, 0, columns, rows)
image.do_end()
image.undo()

previous_pen_width = tools.get_pen_width()
image.do_begin()
layer.new()
layer.set_name(dialog.get_script_name())
layer.fill(tools.get_back_color())
tools.choose(tools.PEN)
for row in range(rows):
  for column in range(columns):
    c = cells[row][column]
    # darkness of the cell, transparent areas being considered as light
    gray = c.grayscale().red
    darkness = (255 - gray) * c.alpha / (255 * 255)
    if darkness <= 0.02:
      continue
    # disc area proportional to darkness: at full darkness, discs touch diagonally
    diameter = spacing * 1.414 * darkness ** 0.5
    tools.set_pen_width(diameter)
    x = column * spacing + spacing / 2
    y = row * spacing + spacing / 2
    tools.mouse([(x, y), (x, y)])
tools.set_pen_width(previous_pen_width)
image.do_end()
