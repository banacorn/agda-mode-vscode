open Common

type t =
  | SrcLoc(AgdaRange.t)
  | Hole(int)
  // a web address, opened in the browser
  | Url(string)
  // a definition site: the file path as Agda sends it, and Agda's 1-based code-point offset
  | Definition(string, int)

let toString = x =>
  switch x {
  | SrcLoc(range) => AgdaRange.toString(range)
  | Hole(int) => "?" ++ string_of_int(int)
  | Url(url) => url
  | Definition(file, offset) => file ++ ":" ++ string_of_int(offset)
  }

let decode = {
  open JsonCombinators.Json.Decode
  let srcLoc = AgdaRange.decode->map((. range) => SrcLoc(range))
  field("tag", string)->flatMap(tag => {
    switch tag {
    // ALS sends the range itself. The webview wraps it in LinkRange.
    | "Range" | "NoRange" => srcLoc
    | "LinkRange" => field("contents", srcLoc)
    | "LinkHole" => field("contents", int->map((. index) => Hole(index)))
    | "LinkUrl" => field("contents", string->map((. url) => Url(url)))
    | "LinkDefinition" =>
      field("contents", pair(string, int)->map((. (file, offset)) => Definition(file, offset)))
    | tag => raise(DecodeError("[View.Link] Unknown constructor: " ++ tag))
    }
  })
}

let encode = {
  open JsonCombinators.Json.Encode
  Util.Encode.sum(x =>
    switch x {
    | SrcLoc(range) => Payload("LinkRange", AgdaRange.encode(range))
    | Hole(index) => Payload("LinkHole", int(index))
    | Url(url) => Payload("LinkUrl", string(url))
    | Definition(file, offset) => Payload("LinkDefinition", pair(string, int)((file, offset)))
    }
    , ...
  )
}

module Event = {
  type t =
    | JumpToTarget(t)
    | MouseOver(t)
    | MouseOut(t)

  let chan: Chan.t<t> = Chan.make()
  let eventContext = React.createContext(chan)

  module Provider = {
    let makeProps = (~value, ~children, ()) =>
      {
        "value": value,
        "children": children,
      }

    let make = React.Context.provider(eventContext)
  }

  let decode = {
    Util.Decode.sum(x => {
      switch x {
      | "JumpToTarget" =>
        Payload(decode->JsonCombinators.Json.Decode.map((. target) => JumpToTarget(target)))
      | "MouseOver" =>
        Payload(decode->JsonCombinators.Json.Decode.map((. target) => MouseOver(target)))
      | "MouseOut" =>
        Payload(decode->JsonCombinators.Json.Decode.map((. target) => MouseOut(target)))
      | tag =>
        raise(JsonCombinators.Json.Decode.DecodeError("[Link.Event] Unknown constructor: " ++ tag))
      }
    })
  }

  let encode = {
    Util.Encode.sum(x =>
      switch x {
      | JumpToTarget(link) => Payload("JumpToTarget", encode(link))
      | MouseOver(link) => Payload("MouseOver", encode(link))
      | MouseOut(link) => Payload("MouseOut", encode(link))
      }
      , ...
    )
  }
}

@react.component
let make = (~target=SrcLoc(NoRange), ~jump=false, ~hover=false, ~className=[], ~children) => {
  let sanitizedTarget = switch target {
  | SrcLoc(NoRange)
  | SrcLoc(Range(_, [])) =>
    None
  | Hole(index) => Some(Hole(index))
  | Url(url) => Some(Url(url))
  | Definition(file, offset) => Some(Definition(file, offset))
  | SrcLoc(range) => Some(SrcLoc(range))
  }

  let link = React.useContext(Event.eventContext)
  switch sanitizedTarget {
  | None => <span className={className->Array.join(" ")}> children </span>
  | Some(t) =>
    <span
      className={["component-link", ...className]->Array.join(" ")}
      onClick={_ => {
        if jump {
          link->Chan.emit(Event.JumpToTarget(t))
        }
      }}
      onMouseOver={_ =>
        if hover {
          link->Chan.emit(Event.MouseOver(t))
        }}
      onMouseOut={_ =>
        if hover {
          link->Chan.emit(Event.MouseOut(t))
        }}>
      children
    </span>
  }
}
