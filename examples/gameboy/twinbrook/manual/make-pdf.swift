// make-pdf.swift -- prints manual.html as a PDF with one square page for each <section>.  macOS only.
//   swift make-pdf.swift manual.html ../manual.pdf
import WebKit
import PDFKit

let source = URL(fileURLWithPath: CommandLine.arguments[1]), target = URL(fileURLWithPath: CommandLine.arguments[2])
let side: CGFloat = 440

final class Printer: NSObject, WKNavigationDelegate {
    let view = WKWebView(frame: NSRect(x: 0, y: 0, width: side, height: side))
    let document = PDFDocument()
    func start() {
        view.navigationDelegate = self
        view.loadFileURL(source, allowingReadAccessTo: source.deletingLastPathComponent())
    }
    func webView(_ view: WKWebView, didFinish navigation: WKNavigation!) {
        view.evaluateJavaScript("document.querySelectorAll('section').length") { count, _ in
            let pages = count as! Int
            view.frame = NSRect(x: 0, y: 0, width: side, height: side * CGFloat(pages))
            DispatchQueue.main.asyncAfter(deadline: .now() + 1) { self.printPage(0, of: pages) }
        }
    }
    func printPage(_ n: Int, of pages: Int) {
        if n == pages {
            print(document.write(to: target) ? "\(target.path): \(pages) pages" : "could not write \(target.path)")
            exit(0)
        }
        let area = WKPDFConfiguration()
        area.rect = CGRect(x: 0, y: side * CGFloat(n), width: side, height: side)
        view.createPDF(configuration: area) { result in
            switch result {
            case .success(let data): self.document.insert(PDFDocument(data: data)!.page(at: 0)!, at: n); self.printPage(n + 1, of: pages)
            case .failure(let error): print(error); exit(1)
            }
        }
    }
}
let app = NSApplication.shared
app.setActivationPolicy(.prohibited)
let printer = Printer()
printer.start()
app.run()
