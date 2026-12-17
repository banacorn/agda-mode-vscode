// Test data for naming the arguments Agda displays in the panel header: the
// exact wire-format JSON messages the extension host would send, and the one
// the panel sends back once it listens. Uses the real `View` encoders instead
// of hand-rolling the wire format.

let encode = (event: View.EventToView.t) =>
  JSON.stringify(View.RequestOrEventToView.encode(Event(event)))

let initializedJson = JSON.stringify(View.ResponseOrEventFromView.encode(Event(Initialized)))

type case = {header: string, visibilityJson: string, displayJson: string}

let makeCase = (header, implicit, irrelevant) => {
  header,
  visibilityJson: encode(SetArgumentVisibility(implicit, irrelevant)),
  displayJson: encode(Display(Plain(header), [])),
}

let both = makeCase("Both shown", true, true)
let implicitOnly = makeCase("Implicit shown", true, false)
let none = makeCase("None shown", false, false)
