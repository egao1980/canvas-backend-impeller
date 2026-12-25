# canvas-backend-impeller

Draws [canvas-protocol](https://github.com/egao1980/canvas-protocol) draw lists with Impeller ([cl-stack-impeller](https://github.com/egao1980/cl-stack-impeller)):

- a draw list to pixels, to an image, to a GL framebuffer, or to an Impeller display list;
- text measured on the same Impeller paragraphs that are drawn, so glyphs are where the measurer's boxes are;
- [image-protocol](https://github.com/egao1980/image-protocol) images as textures.

It has no window and no event loop, and does not know ui-protocol. The caller makes an OpenGL ES 3 context current and gives a function that finds GL functions by name. This is slice UI2 of the self-drawn backend ([cl-stack#1237](https://github.com/egao1980/cl-stack/issues/1237)); the contract is in [ui.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md#self-drawn-backend-on-impeller-ui).

**Tested on Windows x86-64 and SBCL, one machine** (NVIDIA, the driver's OpenGL ES). Nothing is known about others.

## Example

`resolver` is a function from a GL function's name to its address, such as one that calls `SDL_GL_GetProcAddress`. An OpenGL ES 3 context is current on this thread.

```lisp
(impeller:with-impeller-float-traps
  (impeller:with-impeller-handles
      ((context :context (impeller:make-opengl-es-context resolver)))
    (canvas-backend-impeller:with-impeller-renderer (renderer context resolver)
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

To draw into a window, give `canvas:render-draw-list` the framebuffer's name, 0, with `:width` and `:height` in pixels; the framebuffer is cleared first. Given a display-list builder it appends to that. `draw-list-display-list` answers a display list to keep.

Only measuring text needs no GL context: `(with-impeller-measurer (measurer) …)`.

## What it does not draw

Everything in canvas-protocol 0.12.0 is drawn except:

| Feature | Where | Why |
|---------|-------|-----|
| `:dashes` | a dashed stroke on `:rect`, `:rounded-rect`, `:oval`, `:path` | Impeller's C interface has no path effect. A dashed `:line` is drawn. Declared in `canvas:renderer-unsupported-features`. |
| `:image-source` | an `:image` whose source is neither an image-protocol image nor an `impeller-texture` | |

Both signal `canvas:unsupported-draw-operation`, with canvas-protocol's restarts `skip-operation` and `use-placeholder`, before anything reaches the target. Images of 16 bits or floats a sample signal `image:image-unsupported-feature`.

## Text

- The first installed family of a style is used. Impeller cannot be asked for its fonts, so a family counts as installed when a fixed text is not as wide in it as in the default font.
- `*generic-font-families*` says what `serif`, `monospace` and the like stand for. When none of a generic name's families is installed, the walk goes on with the style's next family. An entry without families, as `sans-serif` has at first, is Impeller's default font and ends the walk.
- Every index is a Lisp string index. `:line-height` is a multiple of the size, as canvas-protocol defines it.

## Threads

A renderer, a measurer and all that comes from them belong to the thread that made them. A call on another thread signals `impeller-wrong-thread`; its restart `continue` makes the call anyway. Readers that only answer a stored value do not check.

## Order of release

1. layouts and textures, or just the renderer, which releases its own;
2. the renderer;
3. display lists you kept;
4. the Impeller context;
5. the GL context.

Releasing twice is not an error: the second time answers NIL. Using a released object signals `impeller-object-released`; so does drawing with a renderer whose measurer you released. A release that was interrupted is finished by the next one.

### Known defect: a layer in the last frames

On the tested machine the process can die, with no Lisp condition, when the **GL context** is destroyed soon after a `:layer` was drawn. Impeller draws a layer into a framebuffer that it keeps for a few frames; releasing the Impeller context does not delete it, and the NVIDIA driver crashes on it. Until that is fixed in the layers below, draw at least five more pictures without a layer before releasing the Impeller context. This system does not do it for you.

## Tests

`(asdf:test-system "canvas-backend-impeller")` opens hidden SDL windows and needs a GPU.

## Licence

MIT.
