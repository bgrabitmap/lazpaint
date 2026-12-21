# Photo > Frame
# (fr) Photo > Cadre
# (es) Foto > Marco
# (de) Foto > Rahmen
from lazpaint import tools, image, layer, dialog, filters, colors
try:
  from tkinter import Tk, Frame, Label, Spinbox, OptionMenu, Button, StringVar, RIGHT, W, E
except ImportError:
  dialog.show_message("Please install tkinter. On Debian distributions, use the command: apt install python3-tk")
  exit()

# Enlarge the canvas and put a frame under the layers, in the back color.
# With a texture, the color multiplies it: white keeps the texture as it is.
# Wood follows each side of the frame. The sides are lit from the top left.
def apply(border, texture):
  width, height = image.get_size()
  # layer ids may change when the canvas is resized, so use the index
  current_layer_index = image.get_layer_index()
  W, H = width + 2 * border, height + 2 * border
  px, py = "round(x*width)", "round(y*height)"
  dx = "min(%s,%s-%s)" % (px, num(W - 1), px)
  dy = "min(%s,%s-%s)" % (py, num(H - 1), py)
  back = tools.get_back_color()
  shade = "if(%s<=%s,if(%s<%s,1.15,0.7),if(%s<%s,1.0,0.85))" % (dy, dx, py, num(H / 2), px, num(W / 2))
  def channel(name):
    return "min(1.0,%s*%s*%s)" % (name, num(back[CHANNELS.index(name)] / 255), shade)

  image.do_begin()
  image.canvas_size(W, H)
  layer.new(dialog.get_script_name())
  if texture is None:
    layer.fill(colors.WHITE)
  else:
    filters.run(texture)
    if texture == filters.RENDER_WOOD:
      # vertical wood for the left and right sides, cut at 45° in the corners
      layer.new()
      filters.run(filters.RENDER_WOOD_VERTICAL)
      filters.filter_function(alpha="max(0.0,min(1.0,%s-%s+0.5))" % (dy, dx), gamma_correction=False)
      layer.merge_over()
  filters.filter_function(red=channel("red"), green=channel("green"), blue=channel("blue"),
                          alpha="if(min(%s,%s)<%s,%s,0.0)" % (dx, dy, num(border), num(back.alpha / 255)),
                          gamma_correction=False)
  image.move_layer_index(image.get_layer_index(), 1)
  image.select_layer_index(current_layer_index + 1)
  image.do_end()

TEXTURES = [("Plain color", None), ("Wood", filters.RENDER_WOOD), ("Marble", filters.RENDER_MARBLE),
            ("Stone", filters.RENDER_STONE), ("Round stone", filters.RENDER_ROUND_STONE),
            ("Metal floor", filters.RENDER_METAL_FLOOR), ("Plastik", filters.RENDER_PLASTIK),
            ("Camouflage", filters.RENDER_CAMOUFLAGE)]
translation = dialog.translate_dict(["Border width", "Texture", "OK", "Cancel"] + [name for name, _ in TEXTURES])
texture_names = [translation[name] for name, _ in TEXTURES]

CHANNELS = ["red", "green", "blue", "alpha"]

def num(value):
  return repr(float(value))

def button_cancel_click():
  window.destroy()

def button_ok_click():
  try:
    size = int(size_var.get())
  except ValueError:
    return
  if size < 1:
    return
  texture = TEXTURES[texture_names.index(texture_var.get())][1]
  window.destroy()
  apply(size, texture)

window = Tk()
window.title(dialog.get_script_name())
window.resizable(False, False)
frame = Frame(window)
frame.pack(padx=10, pady=10)
Label(frame, text=translation["Border width"] + " (px)").grid(column=0, row=0, sticky=W, pady=5)
size_var = StringVar(value="20")
Spinbox(frame, from_=1, to=10000, textvariable=size_var, width=8).grid(column=1, row=0, sticky=W, padx=10)
Label(frame, text=translation["Texture"]).grid(column=0, row=1, sticky=W, pady=5)
texture_var = StringVar(value=translation["Wood"])
OptionMenu(frame, texture_var, *texture_names).grid(column=1, row=1, sticky=W+E, padx=10)
Button(window, text=translation["OK"], command=button_ok_click).pack(side=RIGHT, padx=10, pady=10)
Button(window, text=translation["Cancel"], command=button_cancel_click).pack(side=RIGHT, pady=10)
window.bind("<Return>", lambda event: button_ok_click())
window.bind("<Escape>", lambda event: button_cancel_click())
window.mainloop()
