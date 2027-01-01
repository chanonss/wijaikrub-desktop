import Cocoa
import WebKit
import Darwin

/// The beta is a separate app (packaging/macos/local-app.sh), so its windows say so.
let isBeta = Bundle.main.bundleIdentifier?.hasSuffix(".beta") == true
let appName = isBeta ? "WijaiKrub Beta" : "WijaiKrub"

/// Remembers the last press, so the page can ask for the window to follow it (`performDrag`).
final class PageView: WKWebView {
    private(set) var lastMouseDown: NSEvent?

    override func mouseDown(with event: NSEvent) {
        lastMouseDown = event
        super.mouseDown(with: event)
    }
}

/// Passes page messages on without keeping the app delegate alive.
final class MessageRelay: NSObject, WKScriptMessageHandler {
    private let handler: (String) -> Void

    init(_ handler: @escaping (String) -> Void) {
        self.handler = handler
    }

    func userContentController(_ controller: WKUserContentController, didReceive message: WKScriptMessage) {
        if let text = message.body as? String { handler(text) }
    }
}

final class AppDelegate: NSObject, NSApplicationDelegate, NSWindowDelegate, WKNavigationDelegate, WKUIDelegate, WKDownloadDelegate {
    private var window: NSWindow!
    private var webView: PageView!
    private var rProcess: Process?
    private var serverPort: UInt16 = 0
    private var serverReady = false
    private var isShuttingDown = false
    private var rLogBuffer = ""

    func applicationDidFinishLaunching(_ notification: Notification) {
        setupMenus()
        setupWindow()

        guard let appDir = locateAppDirectory() else {
            showFatalError(
                title: "ไม่พบไฟล์แอปพลิเคชัน",
                message: "ไม่พบโฟลเดอร์ app ของ WijaiKrub ภายในชุดโปรแกรม"
            )
            return
        }

        guard let rscriptPath = locateRscript() else {
            showFatalError(
                title: "ไม่พบโปรแกรม R บนเครื่องนี้",
                message: "WijaiKrub ต้องการ R เวอร์ชัน 4.6 เพื่อประมวลผลทางสถิติ\nกรุณาติดตั้ง R จาก https://cran.r-project.org แล้วเปิด WijaiKrub ใหม่อีกครั้ง"
            )
            return
        }

        guard let port = findFreePort() else {
            showFatalError(
                title: "ไม่สามารถเปิดพอร์ตภายในเครื่องได้",
                message: "ไม่พบพอร์ตว่างบน 127.0.0.1 สำหรับเริ่มบริการประมวลผล R"
            )
            return
        }
        serverPort = port

        loadSplashScreen(appDir: appDir)
        startRServer(rscriptPath: rscriptPath, appDir: appDir, port: port)
        pollServerUntilReady(port: port, attemptsRemaining: 200)
    }

    func applicationShouldTerminateAfterLastWindowClosed(_ sender: NSApplication) -> Bool {
        return true
    }

    func applicationWillTerminate(_ notification: Notification) {
        stopRServer()
    }

    func windowWillClose(_ notification: Notification) {
        stopRServer()
    }

    // MARK: - Window & Menu Bar

    private func setupWindow() {
        let screenFrame = NSScreen.main?.visibleFrame ?? NSRect(x: 0, y: 0, width: 1440, height: 900)
        let width = min(1360, max(1024, screenFrame.width * 0.88))
        let height = min(880, max(700, screenFrame.height * 0.88))
        let rect = NSRect(
            x: screenFrame.midX - width / 2,
            y: screenFrame.midY - height / 2,
            width: width,
            height: height
        )

        window = NSWindow(
            contentRect: rect,
            styleMask: [.titled, .closable, .miniaturizable, .resizable, .fullSizeContentView],
            backing: .buffered,
            defer: false
        )
        window.title = "\(appName) — วิจัยครับ"
        // One bar, as in the other KrubOffice apps: the page's top bar is the title bar.
        window.titleVisibility = .hidden
        window.titlebarAppearsTransparent = true
        window.appearance = NSAppearance(named: .aqua)  // the interface is light only
        window.minSize = NSSize(width: 900, height: 640)
        window.delegate = self

        let config = WKWebViewConfiguration()
        config.preferences.setValue(true, forKey: "developerExtrasEnabled")
        config.userContentController.addUserScript(
            WKUserScript(source: Self.titleBarScript, injectionTime: .atDocumentStart, forMainFrameOnly: true))
        config.userContentController.add(MessageRelay { [weak self] in self?.titleBarMessage($0) }, name: "titlebar")
        webView = PageView(frame: window.contentView!.bounds, configuration: config)
        webView.autoresizingMask = [.width, .height]
        webView.navigationDelegate = self
        webView.uiDelegate = self

        window.contentView?.addSubview(webView)
        window.makeKeyAndOrderFront(nil)
        NSApp.activate(ignoringOtherApps: true)
        placeWindowButtons()
    }

    // MARK: - Title Bar

    /// The height of the page's top bar (`.krub-one-bar`), in points at normal zoom.
    private static let barHeight: CGFloat = 42

    /// The empty parts of the top bar move the window and a double-click zooms it. The window follows
    /// only once the pointer moves, so ordinary clicks still reach the page.
    private static let titleBarScript = """
    (() => {
      document.documentElement.classList.add('mac-app');
      const send = text => window.webkit.messageHandlers.titlebar.postMessage(text);
      const onBar = event => {
        const bar = document.querySelector('.krub-one-bar');
        if (event.button !== 0 || event.clientY > (bar ? bar.offsetHeight : \(Int(barHeight)))) return false;
        if (event.target.closest('button, a, input, select, textarea, [role="menuitem"], .menu-panel, .modal-dialog')) return false;
        return !bar || bar.contains(event.target) || event.target.matches('.modal, .modal-backdrop');
      };
      let start = null;
      document.addEventListener('mousedown', event => { start = onBar(event) ? [event.clientX, event.clientY] : null; }, true);
      document.addEventListener('mousemove', event => {
        if (!start || Math.hypot(event.clientX - start[0], event.clientY - start[1]) < 3) return;
        start = null; send('drag');
      }, true);
      document.addEventListener('mouseup', () => { start = null; }, true);
      document.addEventListener('dblclick', event => { if (onBar(event)) send('zoom'); }, true);
    })();
    """

    private func titleBarMessage(_ text: String) {
        if text == "drag" {
            if let press = webView.lastMouseDown, NSEvent.pressedMouseButtons & 1 == 1 {
                window.performDrag(with: press)
            }
        } else if text == "zoom" {
            // The same choice as System Settings > Desktop & Dock > double-click a title bar.
            switch UserDefaults.standard.string(forKey: "AppleActionOnDoubleClick") {
            case "None": break
            case "Minimize": window.performMiniaturize(nil)
            default: window.performZoom(nil)
            }
        }
    }

    /// Centres the close, minimise and zoom buttons in the page's top bar. AppKit puts them back
    /// whenever it lays the title bar out, so this runs again after each of those moments.
    private func placeWindowButtons() {
        guard let window = window, !window.styleMask.contains(.fullScreen) else { return }
        let buttons = [NSWindow.ButtonType.closeButton, .miniaturizeButton, .zoomButton]
            .compactMap { window.standardWindowButton($0) }
        guard let titleBar = buttons.first?.superview, let container = titleBar.superview,
              let frameView = container.superview else { return }
        let height = Self.barHeight * webView.pageZoom
        var frame = container.frame
        frame.size.height = height
        frame.origin.y = frameView.isFlipped ? 0 : frameView.bounds.height - height
        container.frame = frame
        for button in buttons {
            button.setFrameOrigin(NSPoint(x: button.frame.origin.x, y: (titleBar.bounds.height - button.frame.height) / 2))
        }
    }

    /// Tells the page about zoom and full screen, which change the room it leaves for the buttons.
    private func updatePageTitleBar() {
        let fullScreen = window.styleMask.contains(.fullScreen)
        webView.evaluateJavaScript("""
        document.documentElement.classList.toggle('mac-fullscreen', \(fullScreen));
        document.documentElement.style.setProperty('--page-zoom', '\(webView.pageZoom)');
        """)
        placeWindowButtons()
    }

    func windowDidResize(_ notification: Notification) { placeWindowButtons() }
    func windowDidBecomeKey(_ notification: Notification) { placeWindowButtons() }
    func windowDidResignKey(_ notification: Notification) { placeWindowButtons() }
    func windowDidChangeBackingProperties(_ notification: Notification) { placeWindowButtons() }
    func windowDidEnterFullScreen(_ notification: Notification) { updatePageTitleBar() }
    func windowDidExitFullScreen(_ notification: Notification) { updatePageTitleBar() }
    func webView(_ webView: WKWebView, didFinish navigation: WKNavigation!) { updatePageTitleBar() }

    private func setupMenus() {
        let mainMenu = NSMenu()

        // App menu
        let appItem = NSMenuItem()
        mainMenu.addItem(appItem)
        let appMenu = NSMenu(title: appName)
        appMenu.addItem(withTitle: "ซ่อน \(appName)", action: #selector(NSApplication.hide(_:)), keyEquivalent: "h")
        appMenu.addItem(NSMenuItem.separator())
        appMenu.addItem(withTitle: "ออกจาก \(appName)", action: #selector(NSApplication.terminate(_:)), keyEquivalent: "q")
        appItem.submenu = appMenu

        // Edit menu (enables Cmd+C/V/X/A/Z inside WKWebView)
        let editItem = NSMenuItem()
        mainMenu.addItem(editItem)
        let editMenu = NSMenu(title: "แก้ไข")
        editMenu.addItem(withTitle: "เลิกทำ", action: Selector(("undo:")), keyEquivalent: "z")
        editMenu.addItem(withTitle: "ทำซ้ำ", action: Selector(("redo:")), keyEquivalent: "Z")
        editMenu.addItem(NSMenuItem.separator())
        editMenu.addItem(withTitle: "ตัด", action: #selector(NSText.cut(_:)), keyEquivalent: "x")
        editMenu.addItem(withTitle: "คัดลอก", action: #selector(NSText.copy(_:)), keyEquivalent: "c")
        editMenu.addItem(withTitle: "วาง", action: #selector(NSText.paste(_:)), keyEquivalent: "v")
        editMenu.addItem(withTitle: "เลือกทั้งหมด", action: #selector(NSText.selectAll(_:)), keyEquivalent: "a")
        editItem.submenu = editMenu

        // View menu
        let viewItem = NSMenuItem()
        mainMenu.addItem(viewItem)
        let viewMenu = NSMenu(title: "มุมมอง")
        let reloadItem = NSMenuItem(title: "โหลดหน้าใหม่", action: #selector(reloadPage), keyEquivalent: "r")
        reloadItem.target = self
        viewMenu.addItem(reloadItem)
        viewMenu.addItem(NSMenuItem.separator())
        let zoomIn = NSMenuItem(title: "ขยาย", action: #selector(zoomInPage), keyEquivalent: "+")
        zoomIn.target = self
        viewMenu.addItem(zoomIn)
        let zoomOut = NSMenuItem(title: "ย่อ", action: #selector(zoomOutPage), keyEquivalent: "-")
        zoomOut.target = self
        viewMenu.addItem(zoomOut)
        let zoomReset = NSMenuItem(title: "ขนาดปกติ", action: #selector(zoomResetPage), keyEquivalent: "0")
        zoomReset.target = self
        viewMenu.addItem(zoomReset)
        viewItem.submenu = viewMenu

        // Window menu
        let windowItem = NSMenuItem()
        mainMenu.addItem(windowItem)
        let windowMenu = NSMenu(title: "หน้าต่าง")
        windowMenu.addItem(withTitle: "ย่อเก็บ", action: #selector(NSWindow.performMiniaturize(_:)), keyEquivalent: "m")
        windowMenu.addItem(withTitle: "ปิดหน้าต่าง", action: #selector(NSWindow.performClose(_:)), keyEquivalent: "w")
        windowItem.submenu = windowMenu

        NSApp.mainMenu = mainMenu
    }

    @objc private func reloadPage() {
        if serverReady, let url = URL(string: "http://127.0.0.1:\(serverPort)/") {
            webView.load(URLRequest(url: url))
        }
    }

    @objc private func zoomInPage() {
        webView.pageZoom = min(2.0, webView.pageZoom + 0.1)
        updatePageTitleBar()
    }

    @objc private func zoomOutPage() {
        webView.pageZoom = max(0.6, webView.pageZoom - 0.1)
        updatePageTitleBar()
    }

    @objc private func zoomResetPage() {
        webView.pageZoom = 1.0
        updatePageTitleBar()
    }

    // MARK: - Splash Screen

    private func loadSplashScreen(appDir: String) {
        let iconPath = (appDir as NSString).appendingPathComponent("www/wijaikrub-mark.png")
        var imgTag = ""
        if let data = try? Data(contentsOf: URL(fileURLWithPath: iconPath)) {
            let b64 = data.base64EncodedString()
            imgTag = "<img src=\"data:image/png;base64,\(b64)\" alt=\"WijaiKrub\" />"
        }
        let html = """
        <!doctype html>
        <html lang="th">
        <head>
        <meta charset="utf-8">
        <style>
          html, body { overscroll-behavior: none; }
          body {
            margin: 0; height: 100vh; display: flex; flex-direction: column;
            align-items: center; justify-content: center; gap: 16px;
            background: #ffffff;
            font-family: -apple-system, BlinkMacSystemFont, "Sarabun", "Thonburi", sans-serif;
            color: #171c26; user-select: none;
          }
          img { width: 96px; height: 96px; border-radius: 22px; }
          h1 { margin: 0; font-size: 24px; font-weight: 700; letter-spacing: -0.01em; }
          p { margin: 0; font-size: 14px; color: #454e5e; }
          .bar { width: 200px; height: 6px; box-sizing: border-box; border: 1px solid #7d8797; background: #ffffff; overflow: hidden; margin-top: 6px; }
          .bar::after {
            content: ""; display: block; width: 42%; height: 100%;
            background: #5b21b6;
            animation: slide 1.1s ease-in-out infinite;
          }
          @keyframes slide { 0% { transform: translateX(-100%); } 100% { transform: translateX(300%); } }
        </style>
        </head>
        <body>
          \(imgTag)
          <h1>\(appName) — วิจัยครับ</h1>
          <p>กำลังเตรียมเครื่องมือวิเคราะห์สถิติ R…</p>
          <div class="bar"></div>
        </body>
        </html>
        """
        webView.loadHTMLString(html, baseURL: nil)
    }

    // MARK: - R Shiny Subprocess

    private func locateAppDirectory() -> String? {
        if let res = Bundle.main.resourcePath {
            let bundled = (res as NSString).appendingPathComponent("app")
            if FileManager.default.fileExists(atPath: (bundled as NSString).appendingPathComponent("app.R")) {
                return bundled
            }
        }
        let cwd = FileManager.default.currentDirectoryPath
        let local = (cwd as NSString).appendingPathComponent("app")
        if FileManager.default.fileExists(atPath: (local as NSString).appendingPathComponent("app.R")) {
            return local
        }
        return nil
    }

    private func locateRscript() -> String? {
        let candidates = [
            "/usr/local/bin/Rscript",
            "/opt/homebrew/bin/Rscript",
            "/Library/Frameworks/R.framework/Resources/bin/Rscript",
            "/usr/bin/Rscript"
        ]
        for p in candidates where FileManager.default.isExecutableFile(atPath: p) {
            return p
        }
        return nil
    }

    private func findFreePort() -> UInt16? {
        let fd = socket(AF_INET, SOCK_STREAM, 0)
        if fd < 0 { return nil }
        defer { close(fd) }

        var addr = sockaddr_in()
        addr.sin_len = UInt8(MemoryLayout<sockaddr_in>.size)
        addr.sin_family = sa_family_t(AF_INET)
        addr.sin_addr.s_addr = inet_addr("127.0.0.1")
        addr.sin_port = 0

        let bindRes = withUnsafePointer(to: &addr) {
            $0.withMemoryRebound(to: sockaddr.self, capacity: 1) {
                Darwin.bind(fd, $0, socklen_t(MemoryLayout<sockaddr_in>.size))
            }
        }
        if bindRes != 0 { return nil }

        var len = socklen_t(MemoryLayout<sockaddr_in>.size)
        let nameRes = withUnsafeMutablePointer(to: &addr) {
            $0.withMemoryRebound(to: sockaddr.self, capacity: 1) {
                getsockname(fd, $0, &len)
            }
        }
        if nameRes != 0 { return nil }
        return UInt16(bigEndian: addr.sin_port)
    }

    private func startRServer(rscriptPath: String, appDir: String, port: UInt16) {
        let proc = Process()
        proc.executableURL = URL(fileURLWithPath: rscriptPath)
        proc.currentDirectoryURL = URL(fileURLWithPath: appDir)

        var env = ProcessInfo.processInfo.environment
        let localLib = (appDir as NSString).appendingPathComponent(".local/R-library")
        if FileManager.default.fileExists(atPath: localLib) {
            env["R_LIBS_USER"] = localLib
        }
        env["LANG"] = "en_US.UTF-8"
        env["LC_ALL"] = "en_US.UTF-8"
        proc.environment = env

        let expr = """
        .local_lib <- file.path(getwd(), ".local", "R-library");
        if (dir.exists(.local_lib)) .libPaths(c(.local_lib, .libPaths()));
        options(shiny.port = \(port)L, shiny.host = "127.0.0.1", shiny.launch.browser = FALSE);
        shiny::runApp(".", host = "127.0.0.1", port = \(port)L, launch.browser = FALSE)
        """
        proc.arguments = ["--vanilla", "-e", expr]

        let pipe = Pipe()
        proc.standardOutput = pipe
        proc.standardError = pipe
        pipe.fileHandleForReading.readabilityHandler = { [weak self] handle in
            let data = handle.availableData
            if !data.isEmpty, let chunk = String(data: data, encoding: .utf8) {
                DispatchQueue.main.async {
                    self?.rLogBuffer.append(chunk)
                    if let count = self?.rLogBuffer.count, count > 8000 {
                        self?.rLogBuffer = String(self!.rLogBuffer.suffix(8000))
                    }
                }
            }
        }

        proc.terminationHandler = { [weak self] p in
            DispatchQueue.main.async {
                guard let self = self, !self.isShuttingDown else { return }
                if !self.serverReady {
                    self.showFatalError(
                        title: "เริ่มเครื่องมือวิเคราะห์ R ไม่สำเร็จ",
                        message: "R หยุดทำงานก่อนพร้อมใช้งาน (รหัส \(p.terminationStatus))\nWijaiKrub ต้องใช้ R เวอร์ชัน 4.6 หากเครื่องมีเวอร์ชันอื่น กรุณาติดตั้ง R 4.6 จาก https://cran.r-project.org\n\n\(self.rLogBuffer.suffix(800))"
                    )
                }
            }
        }

        do {
            try proc.run()
            rProcess = proc
        } catch {
            showFatalError(
                title: "ไม่สามารถเริ่ม Rscript ได้",
                message: error.localizedDescription
            )
        }
    }

    private func pollServerUntilReady(port: UInt16, attemptsRemaining: Int) {
        if isShuttingDown { return }
        if attemptsRemaining <= 0 {
            showFatalError(
                title: "ใช้เวลารอนานเกินไป",
                message: "ไม่สามารถเชื่อมต่อกับบริการ R ภายในเครื่องได้\n\n\(rLogBuffer.suffix(800))"
            )
            return
        }

        guard let url = URL(string: "http://127.0.0.1:\(port)/") else { return }
        var req = URLRequest(url: url)
        req.timeoutInterval = 1.0

        URLSession.shared.dataTask(with: req) { [weak self] _, response, _ in
            guard let self = self else { return }
            if let http = response as? HTTPURLResponse, http.statusCode == 200 {
                DispatchQueue.main.async {
                    self.serverReady = true
                    self.webView.load(URLRequest(url: url))
                }
            } else {
                DispatchQueue.main.asyncAfter(deadline: .now() + 0.15) {
                    self.pollServerUntilReady(port: port, attemptsRemaining: attemptsRemaining - 1)
                }
            }
        }.resume()
    }

    private func stopRServer() {
        isShuttingDown = true
        if let proc = rProcess, proc.isRunning {
            proc.terminate()
            let deadline = Date().addingTimeInterval(1.5)
            while proc.isRunning && Date() < deadline {
                usleep(50_000)
            }
            if proc.isRunning {
                kill(proc.processIdentifier, SIGKILL)
            }
        }
        rProcess = nil
    }

    private func showFatalError(title: String, message: String) {
        let alert = NSAlert()
        alert.alertStyle = .critical
        alert.messageText = title
        alert.informativeText = message
        alert.addButton(withTitle: "ปิดโปรแกรม")
        alert.runModal()
        NSApp.terminate(nil)
    }

    // MARK: - WKUIDelegate (Native File Upload & JS Alerts)

    func webView(
        _ webView: WKWebView,
        runOpenPanelWith parameters: WKOpenPanelParameters,
        initiatedByFrame frame: WKFrameInfo,
        completionHandler: @escaping ([URL]?) -> Void
    ) {
        let panel = NSOpenPanel()
        panel.canChooseFiles = true
        panel.canChooseDirectories = false
        panel.allowsMultipleSelection = parameters.allowsMultipleSelection
        panel.beginSheetModal(for: window) { response in
            completionHandler(response == .OK ? panel.urls : nil)
        }
    }

    func webView(
        _ webView: WKWebView,
        runJavaScriptAlertPanelWithMessage message: String,
        initiatedByFrame frame: WKFrameInfo,
        completionHandler: @escaping () -> Void
    ) {
        let alert = NSAlert()
        alert.messageText = appName
        alert.informativeText = message
        alert.addButton(withTitle: "ตกลง")
        alert.beginSheetModal(for: window) { _ in completionHandler() }
    }

    func webView(
        _ webView: WKWebView,
        runJavaScriptConfirmPanelWithMessage message: String,
        initiatedByFrame frame: WKFrameInfo,
        completionHandler: @escaping (Bool) -> Void
    ) {
        let alert = NSAlert()
        alert.messageText = appName
        alert.informativeText = message
        alert.addButton(withTitle: "ตกลง")
        alert.addButton(withTitle: "ยกเลิก")
        alert.beginSheetModal(for: window) { resp in
            completionHandler(resp == .alertFirstButtonReturn)
        }
    }

    // MARK: - WKNavigationDelegate & WKDownloadDelegate (Native Save As Dialog)

    func webView(
        _ webView: WKWebView,
        decidePolicyFor navigationAction: WKNavigationAction,
        decisionHandler: @escaping (WKNavigationActionPolicy) -> Void
    ) {
        if let url = navigationAction.request.url {
            if let scheme = url.scheme, (scheme == "http" || scheme == "https"),
               url.host != "127.0.0.1", url.host != "localhost",
               navigationAction.navigationType == .linkActivated {
                NSWorkspace.shared.open(url)
                decisionHandler(.cancel)
                return
            }
            if navigationAction.shouldPerformDownload {
                decisionHandler(.download)
                return
            }
        }
        decisionHandler(.allow)
    }

    func webView(
        _ webView: WKWebView,
        decidePolicyFor navigationResponse: WKNavigationResponse,
        decisionHandler: @escaping (WKNavigationResponsePolicy) -> Void
    ) {
        if let http = navigationResponse.response as? HTTPURLResponse,
           let disp = http.value(forHTTPHeaderField: "Content-Disposition"),
           disp.lowercased().contains("attachment") {
            decisionHandler(.download)
            return
        }
        if !navigationResponse.canShowMIMEType {
            decisionHandler(.download)
            return
        }
        decisionHandler(.allow)
    }

    func webView(_ webView: WKWebView, navigationAction: WKNavigationAction, didBecome download: WKDownload) {
        download.delegate = self
    }

    func webView(_ webView: WKWebView, navigationResponse: WKNavigationResponse, didBecome download: WKDownload) {
        download.delegate = self
    }

    func download(
        _ download: WKDownload,
        decideDestinationUsing response: URLResponse,
        suggestedFilename: String,
        completionHandler: @escaping (URL?) -> Void
    ) {
        let panel = NSSavePanel()
        panel.nameFieldStringValue = suggestedFilename.isEmpty ? "WijaiKrub-export" : suggestedFilename
        panel.canCreateDirectories = true
        panel.beginSheetModal(for: window) { response in
            completionHandler(response == .OK ? panel.url : nil)
        }
    }
}

let app = NSApplication.shared
app.setActivationPolicy(.regular)
let delegate = AppDelegate()
app.delegate = delegate
app.run()
