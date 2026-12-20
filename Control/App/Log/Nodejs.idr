module Control.App.Log.Nodejs

import Control.App
import Nodejs.Console
import public Control.App.Log

||| Send scoped log messages to the Node console.
export
withNodeLogger : CanIO e => (Log e => App {l} e a) -> App {l} e a
withNodeLogger app = withLogger Nodejs.Console.log app
