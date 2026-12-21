# Flax Release Notes

## 2026-12-21 Height propagation excludes floating elements

Exclude floating elements when calculating the height of an element based on its children.

## 2026-12-20 Pin FSharp Core Version

## 2026-12-19 List of Hovered Elements

Add function to the ElementContext to get the list of hovered elements (based on the previous layout).

## 2026-12-15 Fix issue with Floating containers

Remove the size of the floating containers from the render commands size distribution.

## 2026-12-14 Font Measurement and Debug Sidebar positioning

Correctly placed the Debug Sidebar over the actual content instead of underneath it.

### Breaking Changes

Remove some unused Text Element configuration options and made WrapMode a supported option. Now it is possible to label a text element as NoWrap in which case it does not get broken up into parts. Added some samples to the shared example base.

## 2026-12-11 Support Multiple OnClick

### Breaking Changes

The onClick attribute can now be added multiple times to support different buttons and button states, as opposed to only the last one being set.

## 2026-12-10 Text Measurement and OnClick

### Breaking Changes

Changed how spaces are handled by the Text Measurement, instead of spliting the string on spaces it groups the string into a list of words and spaces and so the spaces get counted towards the width correctly. Previously, spaces got discarded and not handled correctly.

Add OnClick handler that returns a capture mode to allow for child elements to block parent elements from handling the same click event. It takes a button, left or right, and a clickType (clicked, justReleased, held). Held will allow for drag events.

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