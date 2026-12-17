open React

@react.component
let make = (
  ~header: View.Header.t,
  ~connectionStatus: string,
  // whether Agda displays implicit and irrelevant arguments
  ~argumentVisibility as (implicit, irrelevant): (bool, bool),
  ~onConnectionStatusClick: unit => unit,
) => {
  let shownArgument = (shown, word) =>
    shown
      ? <div
          className="agda-mode-header-shown-argument"
          title={word ++ " arguments are shown. Reloading the file restores its default."}>
          {string(word)}
        </div>
      : React.null
  let status =
    <div className="agda-mode-header-status">
      {shownArgument(implicit, "Implicit")}
      {shownArgument(irrelevant, "Irrelevant")}
      <div
        className="agda-mode-header-connection-status clickable"
        onClick={_ => onConnectionStatusClick()}
        title="Click to switch Agda version">
        {string(connectionStatus)}
      </div>
    </div>
  switch header {
  | Plain(text) => <div className="agda-mode-header"> {string(text)} {status} </div>
  | Success(text) => <div className="agda-mode-header success"> {string(text)} {status} </div>
  | Warning(text) => <div className="agda-mode-header warning"> {string(text)} {status} </div>
  | Error(text) => <div className="agda-mode-header error"> {string(text)} {status} </div>
  }
}
