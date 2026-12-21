# Animation > Sprite sheet to animated GIF
# (fr) Animation > Planche de sprites vers GIF animé
# (es) Animación > Hoja de sprites a GIF animado
# (de) Animation > Sprite-Sheet zu animiertem GIF
from lazpaint import image, layer, dialog

translation = dialog.translate_dict(["Columns", "Rows", "Invalid size"])

columns = int(dialog.input_value(translation["Columns"], 4))
rows = int(dialog.input_value(translation["Rows"], 1))
width, height = image.get_size()
if columns < 1 or rows < 1 or columns > width or rows > height:
  dialog.show_message(translation["Invalid size"])
  exit()
cell_width = width // columns
cell_height = height // rows

# read the whole image, all layers merged
if image.get_layer_count() > 1:
  image.do_begin()
  image.flatten()
  sheet = layer.get_image(0, 0, cell_width * columns, cell_height * rows)
  image.do_end()
  image.undo()
else:
  sheet = layer.get_image(0, 0, cell_width * columns, cell_height * rows)

frames = []
for row in range(rows):
  for column in range(columns):
    frames.append([scanline[column * cell_width:(column + 1) * cell_width]
                   for scanline in sheet[row * cell_height:(row + 1) * cell_height]])

source_name = image.get_name()
if source_name:
  gif_name = source_name.rpartition(".")[0] + "_frames.gif"
else:
  gif_name = "frames.gif"

image.new(cell_width, cell_height, ignore_modified=False)
layer.put_image(0, 0, frames[0])
# the user chooses where to save the animation
if not image.save_as(gif_name, skip_options=True):
  exit()
for pixels in frames[1:]:
  image.new_frame(ignore_modified=True)
  layer.put_image(0, 0, pixels)
  image.save(skip_options=True)
image.load_frame(1, ignore_modified=True)
