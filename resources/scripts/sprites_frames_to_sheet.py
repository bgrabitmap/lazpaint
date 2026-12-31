# Animation > Frames to sprite sheet
# (fr) Animation > Images vers planche de sprites
# (es) Animación > Fotogramas a hoja de sprites
# (de) Animation > Einzelbilder zu Sprite-Sheet
from lazpaint import image, layer, dialog

translation = dialog.translate_dict(["Open an animated GIF or a multi-image file first", "Columns"])

frame_count = image.get_frame_count() if image.get_name() else 0
if frame_count is None or frame_count < 2:
  dialog.show_message(translation["Open an animated GIF or a multi-image file first"])
  exit()

columns = int(dialog.input_value(translation["Columns"], frame_count))
columns = max(1, min(columns, frame_count))
rows = (frame_count + columns - 1) // columns

frames = []
for index in range(1, frame_count + 1):
  image.load_frame(index, ignore_modified=(index > 1))
  width, height = image.get_size()
  if image.get_layer_count() > 1:
    image.do_begin()
    image.flatten()
    pixels = layer.get_image(0, 0, width, height)
    image.do_end()
    image.undo()
  else:
    pixels = layer.get_image(0, 0, width, height)
  frames.append(pixels)

cell_width = max(layer.get_image_width(f) for f in frames)
cell_height = max(layer.get_image_height(f) for f in frames)

image.new(cell_width * columns, cell_height * rows, ignore_modified=True)
for index, pixels in enumerate(frames):
  layer.put_image((index % columns) * cell_width, (index // columns) * cell_height, pixels)
