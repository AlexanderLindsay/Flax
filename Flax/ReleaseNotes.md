# Flax Release Notes

## 2026-12-10 Text Measurement

### Breaking Changes

Changed how spaces are handled by the Text Measurement, instead of spliting the string on spaces it groups the string into a list of words and spaces and so the spaces get counted towards the width correctly. Previously, spaces got discarded and not handled correctly.

## 2026-12-09 Add support for yield! into flax elements

Can now use `yield!` to place elements into a parent element.

## 2026-12-05 Adjust OnHover and OnExit

### Breaking Changes

OnHover and OnExit attributes now pass the BoundingBox of the element's renderCommand as the first argument to the handler

so OnHover (fun pointerState -> ...) becomes OnHover (fun boundingBox pointerState -> ...)

I decided to do this so that a text box type control would be able to figure out where in the string the mouse is.

### Fixes

* Fix description comment on the border attribute so that it correctly states how to set it. It hadn't been updated once the border color was moved to be for all the sides.

## 2026-11-29 Initial Release

Initial release of flax