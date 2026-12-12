// The Quick Look extension of `.r8d` and `.r8h` files: a data-based preview
// that returns a page of HTML. The spike's page is fixed (`page.html` in the
// extension's resources); the extension reads the file's head of 16 bytes, so
// that the log states whether the sandbox grants the read.
// spec: R8/quicklook#who-reads-the-file

import Foundation
import QuickLookUI
import UniformTypeIdentifiers
import os

@objc(PreviewProvider)
final class PreviewProvider: QLPreviewProvider, QLPreviewingController {
    private let log = Logger(subsystem: "org.rtemis.r8.quicklook", category: "preview")

    func providePreview(for request: QLFilePreviewRequest) async throws -> QLPreviewReply {
        let file = request.fileURL
        let head = try FileHandle(forReadingFrom: file).read(upToCount: 16) ?? Data()
        let hex = head.map { String(format: "%02x", $0) }.joined(separator: " ")
        log.notice("preview of \(file.lastPathComponent, privacy: .public): head \(hex, privacy: .public)")
        guard let page = Bundle.main.url(forResource: "page", withExtension: "html") else {
            throw CocoaError(.fileNoSuchFile)
        }
        let data = try Data(contentsOf: page)
        return QLPreviewReply(
            dataOfContentType: .html,
            contentSize: CGSize(width: 960, height: 720)
        ) { _ in data }
    }
}
