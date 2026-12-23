app [main] {
	pf: platform "../../../platform/main.roc",
	ui: "../../../ui/main.roc",
}

import pf.Engine
import PrimitivesApp

## The `ui/` package's primitives as plain buttons, each with a disabled item.
main : Engine.Program
main = PrimitivesApp.program

## Check that the default first page mounts while this app compiles.
mounted : U64
mounted = Engine.mounts(main)
