// The host app of the Quick Look extension: it declares the types
// `org.rtemis.r8d` and `org.rtemis.r8h` and carries the extension. Opened, it
// states what it installs and quits.
// spec: R8/quicklook#where-the-code-lives-and-its-build

import AppKit

let app = NSApplication.shared
app.setActivationPolicy(.regular)
let alert = NSAlert()
alert.messageText = "R8 Quick Look"
alert.informativeText =
    "Quick Look shows .r8d and .r8h files: select one in Finder and press the space bar."
alert.addButton(withTitle: "OK")
app.activate(ignoringOtherApps: true)
alert.runModal()
