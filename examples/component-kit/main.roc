app [main] {
	pf: platform "../../platform/main.roc",
	ui: "../../ui/main.roc",
}

import pf.Engine
import Settings

## Component Kit: an account settings page built from the components in
## `kit/`, which are meant to be copied into an app and changed there.
main : Engine.Program
main = Settings.program

## Check that the default first page mounts while this app compiles.
mounted : U64
mounted = Engine.mounts(main)
