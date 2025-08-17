### examples for [3b-openxr](https://github.com/3b/3b-openxr)

Not much here yet, just code used to test while writing the bindings.
Draws a floor, some floating squares, pose+velocity for left hand, and
full joints for right hand. see https://www.youtube.com/watch?v=i_PkCtLr-C8

Currently assumes win32 and my current monitor/window layout, and
might depend on sbcl or specifics of the valve index controllers.

To run:

install this and `3b-openxr` somewhere `ASDF` can find them, then

```lisp
(ql:quickload '3b-openxr-example)
(3b-openxr-example::run)
```



