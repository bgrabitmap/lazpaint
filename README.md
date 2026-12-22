# LazPaint
Free cross-platform image editor with raster and vector layers, like PaintBrush or Paint.Net, written in Lazarus (Free Pascal). Uses BGRABitmap library.

> You can support the development by [donating](https://lazpaint.github.io/donate/). That will allow the developper to buy carrots and beans for sustenance.

# Download
[Download LazPaint](https://lazpaint.github.io) for Windows, Mac and Linux. The application is also available in some [Linux repositories](https://repology.org/project/lazpaint/versions).

This application can be made [portable](https://wiki.freepascal.org/LazPaint_Make_it_portable). 

Here are [compilation instructions](https://wiki.freepascal.org/LazPaint#Compilation_of_latest_version) if you would like to debug or make a modified version.

# Official Sites
[LazPaint website](https://lazpaint.github.io) and its [documentation](https://lazpaint.github.io/documentation/)

[LazPaint Wiki](https://wiki.freepascal.org/LazPaint)

[LazPaint Forums](https://forum.lazarus.freepascal.org/index.php/board,46.0.html)

[LazPaint on Facebook](https://www.facebook.com/LazPaint)

[LazPaint on YouTUBE](https://www.youtube.com/playlist?list=PLC5C5CAB111B5D9DA)

# Screenshots
![LazPaint interface](https://lazpaint.github.io/img/lazpaint-interface.png)
![LazPaint Linux dark theme](https://upload.wikimedia.org/wikipedia/commons/c/c0/Lazpaint_version_7.png)

# History
LazPaint was started to demonstrate the capabilities of the graphic library BGRABitmap. It provides advanced drawing functions in Lazarus development environment. Both provided a source of inspiration for the other and finally LazPaint became real image editor. Thanks to the help of Lazarus community, the program has been compiled on Windows, Linux, macOS, FreeBSD, OpenBSD and Raspberry Pi.

# Features
* [Files](https://wiki.freepascal.org/LazPaint_File): read and write a variety of file formats:
  * layered images: LazPaint (LZP), OpenRaster (ORA) and PhoXo (OXO); Paint.NET (PDN) and Photoshop (PSD) can be opened
  * PNG, JPEG, AVIF, WebP, TIFF, animated GIF, BMP, ICO/CUR, PCX, TGA, XPM and SVG
  * read only: camera RAW files, PBM/PGM/PPM and XWD
  * import of 3D objects (Wavefront OBJ), rendered on a layer
  * printing with a print preview
* [Tools](https://wiki.freepascal.org/LazPaint_Tools): many tools are available to draw on the layers:
  * pen, brush (with custom brushes), eraser, flood fill, clone stamp, color picker, gradient
  * vector shapes that remain editable: rectangle, ellipse, polygon, polyline, curves, Phong shapes and text, with the Edit shape tool to move, align or convert them to curves
  * deformation grid, texture mapping and layer perspective
* [Edit/Select](https://wiki.freepascal.org/LazPaint_Edit): select parts of an image with antialiasing (rectangle, ellipse, polygon, curve, pen, magic wand) and modify the selection as a mask.
* Layers: raster and vector layers, opacity, blend modes, duplicate, merge, flip, rotate, zoom, rasterize and export. An option can add an empty layer when a single-layer image is opened, to annotate it without changing the original.
* [View](https://wiki.freepascal.org/LazPaint_Windows): toolbox, color window, layer stack, palette, image list and status bar. Windows can be docked or floating.
* Scripts: Python scripts, available in the Script menu, can automate tasks and add effects.
* [Command line](https://wiki.freepascal.org/LazPaint_Command_line): call LazPaint from a console, for example to convert images or apply filters.

# Useful keys
* Maintaining Space key down switches temporarily in move mode
* F6 key hides/shows all tool windows
* Ctrl key aligns to image pixels and limits possible angles with rotation tool (15° steps). With the brush, it draws hard pixel edges without antialiasing.
* Shift key keeps proportions when drawing shapes (square, circle)
* Backspace key erases last point in a polygon or last letter in a text
* Enter key releases the selection
* Escape key cancels the current shape or deselects
* Mouse wheel zooms in and out
* Single letters select tools, as shown in the tool hints (for example B for brush, E for eraser, T for text)
Right mouse button can be used to:
* Swap drawing colors temporarily
* Subtract from selection (selection tool)
* Define light position (shaded text, shaded shapes)
* Finish a shape (polygon, curve)

# Interface
Many common actions can be done with the toolbar. Zoom can be changed with the magnifying glass (+ or -), or by clicking on the 1:1 button to show the image at its original size in pixels, or with the zoom fit button to set the zoom so that the whole image be within the window.
It is possible to undo/redo the 200 last operations. If you have a doubt on what you are drawing, undo back to the beginning, save a copy, and redo the modifications before going further.

Dark theme is supported.

# Image manipulation
An image can be resampled (with nearest neighbor to keep pixel art sharp, or with smooth filters), flipped horizontally and vertically, rotated by 90° or 180°, cropped and repeated. Canvas size can be changed.
* Remove transparency : fill the transparent pixels of the image
* Flatten : reduce a layered image to one single layer
* Smart zoom x3 : resize the image x3 and detects borders; this provides a useful zoom with ancient games sprites.
* Swap red and blue channels

# Color manipulation
* Curves : adjustment of curves for RGB and HSL channels
* Posterize : reduce the number of colors by lightness or independently on each color channel
* Colorize : set the color of an image while preserving intensities
* Shift colors : cycle colors and change colorness (saturation)
* Intensity : make colors lighter or darker without making them white
* Lightness : make colors lighter or darker by making them whiter
* Normalize : use the whole range of each color channel and alpha channel
* Negative : invert colors (with gamma correction)
* Linear negative : invert colors (without gamma correction)
* Grayscale : converts colors to grayscale with gamma correction
* Complementary colors : replace colors by their complementary hue

# Filters
Filters can be applied to the whole image or to the active selection.
* Radial blur : non directional blur (box, gaussian, corona...)
* Motion blur : directional blur
* Custom blur : blur according to a mask
* Sharpen : makes contours more accute, complementary to Smooth
* Smooth : softens whole image, complementary to Sharpen
* Noise : add random pixel noise
* Pixelate : reduce the image to blocks of pixels
* Median : computes the median of colors around each pixel, which softens corners
* ClearType : mimics the effect of TrueType font rendering, or reverses it
* Apply function : applies any given function to any channel (RGB, HSL, Lab)
* Contour : draws contours on a white background (like a pencil drawing)
* Emboss : draws contours with shadow
* Shaded map : draw Phong highlights and shadows using a channel of the image as altitude
* Sphere : spherical projection
* Twirl : Distorts the image as a vortex
* Wave displacement : Distorts as if reflected on waves
* Cylinder : cylinder projection
* Plane : perspective projection on a plane

# Render
* Perlin noise : random image that can be used to make Nature-like randomness
* Cyclic Perlin noise : same but with cyclic behavior
* Water, snow print, wood, plastik, metal floor, camouflage, stone, marble... : generate random texture
* Clouds : add clouds of the current pen color
* Rain : add rain falling with custom wind
* Hypocycloid and superformula : draw parametric figures

# Scripts
Python scripts are provided in the Script menu.

Layer effects:
* Color overlay : replace the color
* Drop shadow : add a shadow layer
* Inner light, inner shadow : add lighting layer depending on the border (according to transparency)
* Outer glow : add a glow layer around the shape (according to transparency)
* Bevel : light the borders of the shape as if they were raised
* Stroke : add a layer to draw a stroke around the shape (according to transparency)

Other scripts:
* Animation : turn the frames of an animated GIF into a sprite sheet, or a sprite sheet into an animated GIF
* Channels : split an image into RGB, HSL or CMYK channels, merge them, or make it monochromatic
* Guides : rule of thirds, golden ratio (as editable vector lines)
* Image list : resize or convert the checked images of the image list
* Masks : create a mask, or a mask from transparency
* Photo : vignette, sepia, duotone, frame (plain or textured, for example wood)
* Render : fractal tree, lava, square, rectangular, isometric and hexagonal grids, checkerboard (plain or textured), stripes, halftone, spiral
