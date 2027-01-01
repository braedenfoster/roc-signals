app [main] {
	pf: platform "../../platform/main.roc",
	ui: "../../ui/main.roc",
}

import pf.Engine
import Workshop

## Slab: a component library with its own look, built on the `ui` primitives.
main : Engine.Program
main = Workshop.program

## Check that the default first page mounts while this app compiles.
mounted : U64
mounted = Engine.mounts(main)
