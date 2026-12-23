import pf.Engine exposing [Attr, Signal]
import pf.Html

## What the kit's components share: one `class` made of the kit's names and
## the caller's, and optional attributes.
Cn := [].{

	## The kit's own classes, then the caller's. Every rule in `kit.css` is one
	## class strong, so load that file before your own stylesheet and your
	## rules win.
	class : Str, Signal(ctx, Str) -> Attr(ctx)
	class = |own, extra| Engine.class_s(extra.map(|more| if (more.is_empty()) own else "${own} ${more}"))

	## The `disabled` attribute of a control whose props may leave it out.
	disabled : Try(Signal(ctx, Bool), [MissingField]) -> List(Attr(ctx))
	disabled = |given| match given {
		Ok(off) => [Html.disabled(off)]
		Err(MissingField) => []
	}
}
