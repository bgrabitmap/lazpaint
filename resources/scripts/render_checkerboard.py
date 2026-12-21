# Render > Checkerboard
# (fr) Rendu > Damier
# (es) Renderizar > Tablero de ajedrez
# (de) Rendering > Schachbrett
from lazpaint import tools, image, layer, dialog, filters, colors
try:
  from tkinter import Tk, Frame, Label, Spinbox, OptionMenu, Button, StringVar, RIGHT, W, E
except ImportError:
  dialog.show_message("Please install tkinter. On Debian distributions, use the command: apt install python3-tk")
  exit()

# Squares of the pen color and of the back color. With a texture, the colors
# multiply it: white keeps the texture as it is.
def apply(size, texture):
  pen = tools.get_fore_color()
  back = tools.get_back_color()
  first = "frac((int(round(x*width)/%s)+int(round(y*height)/%s))*0.5)<0.25" % (num(size), num(size))
  def channel(name):
    return "%s*if(%s,%s,%s)" % (name, first, num(pen[CHANNELS.index(name)] / 255), num(back[CHANNELS.index(name)] / 255))
  image.do_begin()
  layer.new(dialog.get_script_name())
  if texture is None:
    layer.fill(colors.WHITE)
  else:
    filters.run(texture)
  filters.filter_function(red=channel("red"), green=channel("green"), blue=channel("blue"),
                          alpha=channel("alpha"), gamma_correction=False)
  image.do_end()

TEXTURES = [("Plain color", None), ("Wood", filters.RENDER_WOOD), ("Marble", filters.RENDER_MARBLE),
            ("Stone", filters.RENDER_STONE), ("Round stone", filters.RENDER_ROUND_STONE),
            ("Metal floor", filters.RENDER_METAL_FLOOR), ("Plastik", filters.RENDER_PLASTIK),
            ("Camouflage", filters.RENDER_CAMOUFLAGE)]
translation = dialog.translate_dict(["Square size", "Texture", "OK", "Cancel"] + [name for name, _ in TEXTURES])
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
Label(frame, text=translation["Square size"] + " (px)").grid(column=0, row=0, sticky=W, pady=5)
size_var = StringVar(value="32")
Spinbox(frame, from_=1, to=10000, textvariable=size_var, width=8).grid(column=1, row=0, sticky=W, padx=10)
Label(frame, text=translation["Texture"]).grid(column=0, row=1, sticky=W, pady=5)
texture_var = StringVar(value=translation["Plain color"])
OptionMenu(frame, texture_var, *texture_names).grid(column=1, row=1, sticky=W+E, padx=10)
Button(window, text=translation["OK"], command=button_ok_click).pack(side=RIGHT, padx=10, pady=10)
Button(window, text=translation["Cancel"], command=button_cancel_click).pack(side=RIGHT, pady=10)
window.bind("<Return>", lambda event: button_ok_click())
window.bind("<Escape>", lambda event: button_cancel_click())
window.mainloop()
