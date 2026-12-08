// Test data for coloring the panel's Agda names: the exact wire-format JSON
// messages the extension host would send to set the token styles and to
// display a piece of text tagged with an aspect class. Uses the real
// `View`/`Item` encoders instead of hand-rolling the wire format.

let css = ".agda-aspect-function { color: #dcdcaa; }"

let tokenStylesEvent: View.RequestOrEventToView.t = Event(SetTokenStyles(css))

let item: Item.t = Unlabeled(
  RichText.RichText([RichText.Inline.Text("N", ["agda-aspect-function"])]),
  None,
  None,
)

let displayEvent: View.RequestOrEventToView.t = Event(Display(Plain("Inferred Type"), [item]))

let tokenStylesJson = JSON.stringify(View.RequestOrEventToView.encode(tokenStylesEvent))
let displayJson = JSON.stringify(View.RequestOrEventToView.encode(displayEvent))
