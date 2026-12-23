# R8 Quick Look

A macOS app that declares the file types of R8, `.r8d` and `.r8h`, with their icons, and carries the Quick Look extension that previews them in Finder. The preview is in development: it shows a fixed example page, not the content of the file.

```sh
just build        # target/macos/R8 Quick Look.app
just register     # build it, and register it with macOS
just preview FILE # open the Quick Look panel on a file
just unregister
```

The build needs macOS 14 or later, Xcode, ImageMagick, `rsvg-convert`, and R with R8 installed. It signs the app for this machine alone unless `R8_SIGN_ID` names a signing identity.

| Directory | Contents |
|---|---|
| `App/` | The host app and its declaration of the file types |
| `Preview/` | The Quick Look extension |
| `Icons/` | The logo that the icons are drawn from |
| `scripts/` | The assembly of the app, its icons, and the example page |
