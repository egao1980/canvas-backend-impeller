# canvas-backend-impeller

Draws [canvas-protocol](https://github.com/egao1980/canvas-protocol) draw lists with Impeller ([cl-stack-impeller](https://github.com/egao1980/cl-stack-impeller)):

- a draw list to pixels, to an image, to a GL framebuffer, to a Metal layer, or to an Impeller display list;
- text measured on the same Impeller paragraphs that are drawn, so glyphs are where the measurer's boxes are;
- [image-protocol](https://github.com/egao1980/image-protocol) images as textures.

It has no window and no event loop, and does not know ui-protocol. On Windows and Linux the caller makes an OpenGL ES 3 context current and gives a function that finds GL functions by name; on macOS it says `:metal`. This is slice UI2 of the self-drawn backend ([cl-stack#1237](https://github.com/egao1980/cl-stack/issues/1237)); the contract is in [ui.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md#self-drawn-backend-on-impeller-ui).

Runs with SBCL on Windows x86-64, Linux x86-64 and arm64, and macOS arm64: [what was run where](#what-was-run-where).

## Example

`graphics` is `:metal` on macOS. Elsewhere it is a function from a GL function's name to its address, such as one that calls `SDL_GL_GetProcAddress`, and an OpenGL ES 3 context is current on this thread.

```lisp
(impeller:with-impeller-float-traps
  (impeller:with-impeller-context (context graphics)
    (canvas-backend-impeller:with-impeller-renderer (renderer context graphics)
      (let* ((measurer (canvas:renderer-measurer renderer))
             (style (canvas:make-text-style :size 16))
             (width (canvas:with-text-layout (layout measurer "Hello" style)
                      (canvas:text-layout-width layout)))
             (list (canvas:make-draw-list
                    (canvas:draw-rounded-rect 0 0 (+ 24 width) 40 6
                                              (canvas:make-draw-color 20 120 200))
                    (canvas:draw-text "Hello" 12 10 style))))
        ;; (rows columns 4) octets, row 0 the top, premultiplied, two pixels a unit
        (canvas-backend-impeller:render-draw-list-pixels renderer list 120 40 :scale 2)
        ;; the same picture as an image-protocol image, straight alpha
        (canvas-backend-impeller:render-draw-list-image renderer list 120 40 :scale 2)))))
```

(`impeller` is `cl-stack-impeller`, `canvas` is `canvas-protocol`.)

To draw into a window, give `canvas:render-draw-list` the framebuffer's name, 0, with `:width` and `:height` in pixels; the framebuffer is cleared first and stays bound. Give its true size and a name that exists: neither is checked, and with another height the picture is moved or missing (a window being resized). `render-draw-list-pixels` and `render-draw-list-image` leave framebuffer 0 bound, whatever was bound before. Given a display-list builder it appends to that. `draw-list-display-list` answers a display list to keep.

On macOS give it the window's `CAMetalLayer`, `(canvas-backend-impeller:metal-layer pointer)`, with `:width` and `:height` in pixels; the picture is presented. The wrapper is needed because a plain pointer is a display-list builder.

`render-draw-list` answers two values: the list as it was drawn, and T, or NIL when the layer had no drawable (its window may be covered). Then nothing was drawn and the frame is still owed. The call can wait up to a second for a drawable. A target of the other graphics interface is a `type-error`.

Only measuring text needs no GL context: `(with-impeller-measurer (measurer) …)`.

## What it does not draw

Everything in canvas-protocol 0.14.0's draw lists is drawn except:

| Feature | Where | Why |
|---------|-------|-----|
| `:dashes` | a dashed stroke on `:rect`, `:rounded-rect`, `:oval`, `:path` | Impeller's C interface has no path effect. A dashed `:line` is drawn. Declared in `canvas:renderer-unsupported-features`. |
| `:image-source` | an `:image` whose source is neither an image-protocol image nor an `impeller-texture` | |

Both signal `canvas:unsupported-draw-operation`, with canvas-protocol's restarts `skip-operation` and `use-placeholder`, before anything reaches the target. Images of 16 bits or floats a sample signal `image:image-unsupported-feature`.

A dashed line of more than 100,000 dashes signals `impeller-canvas-error`, also before anything is drawn. Each dash is a line of its own to Impeller, whatever the scale and whether it is in the picture or not.

## Text

- The first installed family of a style is used. Impeller cannot be asked for its fonts, so a family counts as installed when a fixed text is not as wide in it as in the default font.
- `*generic-font-families*` says what `serif`, `monospace` and the like stand for: fonts of Windows, macOS and Linux, in that order. When none of a generic name's families is installed, the walk goes on with the style's next family. An entry without families, as `sans-serif` has at first, is Impeller's default font and ends the walk.
- Every index is a Lisp string index. `:line-height` is a multiple of the size, as canvas-protocol defines it.

- The ink of a glyph can reach a few pixels outside its box and the layout's: a `j` at the start of a line, an italic `f` (2 and 5 pixels at size 20). Do not clip a text to its own layout without some room.
- Unwrapped text that does not start at the left is aligned inside its widest line rounded up to a whole unit, and `text-layout-width` is that rounded width.
- An `:ellipsis` has a meaning only with `:max-lines`.
- On a wrapped right-to-left line that ends in left-to-right text and a space, Impeller answers some boxes one space too far right; the ink is right.

## Images

An image is uploaded the first time it is drawn, once per `eq` image; do not change it afterwards. The texture and the image stay with the renderer until you release the texture, `(release-impeller-texture (image-texture renderer image))`, or the renderer. So a new image object in every frame grows `:textures` of `impeller-renderer-resources` without end: keep the image, or release its texture after the frame.

A `:source-rect` is cut out into a texture of its own, so that no colour comes in from outside it. An image keeps the 32 used last. A rectangle that moves uploads a new part at every step, and more than 32 rectangles of one image in every frame are uploaded again each time: there, draw the whole image under a clip.

## Threads

A renderer, a measurer and all that comes from them belong to the thread that made them. A call on another thread signals `impeller-wrong-thread`; its restart `continue` makes the call anyway. Readers that only answer a stored value do not check.

## Order of release

1. layouts and textures, or just the renderer, which releases its own;
2. the renderer;
3. display lists you kept;
4. the Impeller context;
5. the framebuffers Impeller leaves behind;
6. the GL context.

`impeller:with-impeller-context` does 4 and 5 on every way out; with Metal there is no 5 and no 6. For a context you release by hand, call `impeller:delete-leftover-framebuffers` after it, while the GL context is still current. Without step 5 the process can die, with no Lisp condition, when the GL context is destroyed soon after a `:layer` was drawn (seen with the NVIDIA driver, [cl-stack-impeller#4](https://github.com/egao1980/cl-stack-impeller/issues/4)).

Releasing twice is not an error: the second time answers NIL. Using a released object signals `impeller-object-released`; so does drawing with a renderer whose measurer you released. A release that was interrupted is finished by the next one.

## Known limits

### Edges are not antialiased

Slanted and curved edges of rectangles, rounded rectangles, ovals, paths and lines have steps. Measured on the read-back pixels: a black triangle on white at 64 by 64 has two red values, 0 and 255, and so have a rounded rectangle, an oval, slanted lines and a turned rectangle; two letters have 17. Glyphs are antialiased. Rendering at `:scale 2` and making the picture smaller is up to you.

### Gradients are dithered on macOS

With Metal, Impeller moves each pixel of a gradient by up to 2 of 255, all channels alike, in a fixed pattern whose average is 0. This is so also where the gradient has one colour. With OpenGL ES that colour is exact. Measured on an Apple M2; the C interface has no switch for it.

So on macOS the tests judge three pictures of canvas-protocol's conformance cases, `linear-gradient`, `linear-gradient-ends` and `radial-gradient`, by the mean of 4 rows in a column instead of by single pixels: the pattern repeats every 4 rows, and its mean in a column is within 1/2 of 0. The expected values and the limit of 1 of 255 are canvas-protocol's, unchanged. Every other picture, and every picture on Windows and Linux, is judged pixel by pixel. `tests/gradient-test.lisp` checks that a gradient off by 2 everywhere, and one with its stops swapped, still fail when seen through the mean.

## Tests

`(asdf:test-system "canvas-backend-impeller")` opens hidden SDL windows and needs an OpenGL ES driver. On macOS it opens none and draws with Metal; cases about OpenGL ES itself skip there, those about a Metal layer elsewhere. By hand on Linux and macOS: `gh workflow run platforms.yml`.

### What was run where

On 2026-12-27, SBCL:

| Platform | Driver or GPU | Result |
|----------|---------------|--------|
| Windows 11 x86-64 | NVIDIA GeForce RTX 3060, its own OpenGL ES | passes |
| Linux x86-64 and arm64, hosted, each on X11 (EGL) and on Wayland | Mesa 25.2.8 llvmpipe, a software driver | passes |
| macOS arm64 | Metal on an Apple M2, and on a hosted "Apple Paravirtual device" (a virtual GPU) | passes; three gradient pictures are judged by a [mean of 4 rows](#gradients-are-dithered-on-macos) |

Not run: Linux on a hardware driver, a window that is shown, the layer of a real window.

## Versions

| Version | Change |
|---------|--------|
| 0.2.0 | Metal: `:metal` where a resolver was given, `metal-layer` as a target, a second value of `render-draw-list`; macOS and Linux fonts for the generic families; needs cl-stack-impeller 1.4.0.3 |
| 0.1.1 | needs cl-stack-impeller 1.4.0.1, whose `with-opengl-es-context` lets the GL context go right after a `:layer` was drawn; tested with canvas-protocol 0.14.0 |
| 0.1.0 | the first version |

## Licence

MIT.
