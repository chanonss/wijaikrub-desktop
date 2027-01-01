using System;
using System.Diagnostics;
using System.Drawing;
using System.IO;
using System.Linq;
using System.Net;
using System.Net.Http;
using System.Net.Sockets;
using System.Reflection;
using System.Text;
using System.Threading.Tasks;
using System.Windows.Forms;
using Microsoft.Web.WebView2.Core;
using Microsoft.Web.WebView2.WinForms;

namespace WijaiKrubDesktop;

internal static class Program
{
    // "WijaiKrub Beta" in a beta build (see the .csproj), which is installed beside the normal app.
    internal static readonly string AppName =
        typeof(Program).Assembly.GetCustomAttribute<AssemblyProductAttribute>()?.Product ?? "WijaiKrub";

    [STAThread]
    static void Main()
    {
        Application.EnableVisualStyles();
        Application.SetCompatibleTextRenderingDefault(false);
        Application.Run(new MainForm());
    }
}

internal sealed class MainForm : Form
{
    private readonly WebView2 _webView = new() { Dock = DockStyle.Fill };
    private Process? _rProcess;
    private bool _shuttingDown;
    private readonly StringBuilder _rLogs = new();

    public MainForm()
    {
        Text = $"{Program.AppName} — วิจัยครับ";
        AutoScaleMode = AutoScaleMode.None;   // sizes are scaled in FitToScreen
        StartPosition = FormStartPosition.Manual;

        var icoPath = Path.Combine(AppContext.BaseDirectory, "WijaiKrub.ico");
        if (File.Exists(icoPath))
            Icon = new Icon(icoPath);

        Controls.Add(_webView);
        Load += (_, _) => FitToScreen();
        Load += OnFormLoad;
        DpiChanged += (_, e) => MinimumSize = ScaledSize(920, 640, e.DeviceDpiNew, Screen.FromRectangle(e.SuggestedRectangle));
        FormClosing += (_, _) => StopRServer();
    }

    // A size at 100%, scaled to the screen's setting (125%, 150%, ...) but never larger than the screen.
    private static Size ScaledSize(int width, int height, int dpi, Screen screen) => new(
        Math.Min(width * dpi / 96, screen.WorkingArea.Width), Math.Min(height * dpi / 96, screen.WorkingArea.Height));

    private void FitToScreen()
    {
        var screen = Screen.FromControl(this);
        MinimumSize = ScaledSize(920, 640, DeviceDpi, screen);
        Size = ScaledSize(1360, 860, DeviceDpi, screen);
        Location = new Point(screen.WorkingArea.Left + (screen.WorkingArea.Width - Width) / 2,
            screen.WorkingArea.Top + (screen.WorkingArea.Height - Height) / 2);
    }

    private async void OnFormLoad(object? sender, EventArgs e)
    {
        var appDir = LocateAppDirectory();
        if (appDir is null)
        {
            MessageBox.Show("ไม่พบโฟลเดอร์ app ของ WijaiKrub", Program.AppName, MessageBoxButtons.OK, MessageBoxIcon.Error);
            Close();
            return;
        }

        var rscript = LocateRscript();
        if (rscript is null)
        {
            MessageBox.Show(
                "ไม่พบโปรแกรม R บนเครื่องนี้\nกรุณาติดตั้ง R (4.2 ขึ้นไป) จาก https://cran.r-project.org แล้วเปิด WijaiKrub ใหม่อีกครั้ง",
                Program.AppName, MessageBoxButtons.OK, MessageBoxIcon.Error);
            Close();
            return;
        }

        var userDataFolder = Path.Combine(
            Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData),
            Program.AppName, "WebView2");
        Directory.CreateDirectory(userDataFolder);
        var env = await CoreWebView2Environment.CreateAsync(null, userDataFolder);
        await _webView.EnsureCoreWebView2Async(env);

        // Web links open in the user's own browser; pages and downloads of the app itself stay here.
        _webView.CoreWebView2.NewWindowRequested += (_, ev) =>
        {
            if (!Uri.TryCreate(ev.Uri, UriKind.Absolute, out var link) || link.IsLoopback
                || (link.Scheme != Uri.UriSchemeHttps && link.Scheme != Uri.UriSchemeHttp)) return;
            ev.Handled = true;
            try { Process.Start(new ProcessStartInfo(link.AbsoluteUri) { UseShellExecute = true })?.Dispose(); }
            catch { /* no browser is set */ }
        };

        ShowSplash(appDir);

        var port = FindFreePort();
        StartRServer(rscript, appDir, port);

        var ready = await WaitForServerAsync(port, TimeSpan.FromSeconds(35));
        if (_shuttingDown) return;

        if (!ready)
        {
            var tail = _rLogs.ToString();
            if (tail.Length > 800) tail = tail.Substring(tail.Length - 800);
            MessageBox.Show($"เริ่มเครื่องมือวิเคราะห์ R ไม่สำเร็จ\n\n{tail}", Program.AppName, MessageBoxButtons.OK, MessageBoxIcon.Error);
            Close();
            return;
        }

        _webView.CoreWebView2.Navigate($"http://127.0.0.1:{port}/");
    }

    private void ShowSplash(string appDir)
    {
        var markPath = Path.Combine(appDir, "www", "wijaikrub-mark.png");
        var imgTag = File.Exists(markPath)
            ? $"<img src=\"data:image/png;base64,{Convert.ToBase64String(File.ReadAllBytes(markPath))}\" />"
            : "";
        var html = $@"<!doctype html><html lang='th'><head><meta charset='utf-8'><style>
          html, body {{ overscroll-behavior:none; }}
          body {{ margin:0; height:100vh; display:flex; flex-direction:column; align-items:center; justify-content:center; gap:14px;
            background:linear-gradient(160deg,#faf7ff,#f1eafc); font-family:'Segoe UI',sans-serif; color:#2d1b4e; user-select:none; }}
          img {{ width:92px; height:92px; border-radius:20px; box-shadow:0 10px 26px rgba(91,38,176,.22); }}
          h1 {{ margin:0; font-size:22px; }} p {{ margin:0; font-size:13.5px; color:#5b4b78; }}
        </style></head><body>{imgTag}<h1>{Program.AppName} — วิจัยครับ</h1><p>กำลังเตรียมเครื่องมือวิเคราะห์สถิติ R…</p></body></html>";
        _webView.NavigateToString(html);
    }

    private static string? LocateAppDirectory()
    {
        var candidates = new[]
        {
            Path.Combine(AppContext.BaseDirectory, "app"),
            Path.Combine(Directory.GetCurrentDirectory(), "app")
        };
        return candidates.FirstOrDefault(d => File.Exists(Path.Combine(d, "app.R")));
    }

    private static string? LocateRscript()
    {
        var bundled = new[]
        {
            Path.Combine(AppContext.BaseDirectory, "R", "bin", "x64", "Rscript.exe"),
            Path.Combine(AppContext.BaseDirectory, "R", "bin", "Rscript.exe")
        };
        foreach (var p in bundled)
            if (File.Exists(p)) return p;

        var pf = Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.ProgramFiles), "R");
        if (Directory.Exists(pf))
        {
            var found = Directory.GetDirectories(pf, "R-*")
                .OrderByDescending(d => d)
                .SelectMany(d => new[] { Path.Combine(d, "bin", "x64", "Rscript.exe"), Path.Combine(d, "bin", "Rscript.exe") })
                .FirstOrDefault(File.Exists);
            if (found is not null) return found;
        }
        return null;
    }

    private static int FindFreePort()
    {
        var listener = new TcpListener(IPAddress.Loopback, 0);
        listener.Start();
        try { return ((IPEndPoint)listener.LocalEndpoint).Port; }
        finally { listener.Stop(); }
    }

    private void StartRServer(string rscriptPath, string appDir, int port)
    {
        var expr = $".local_lib <- file.path(getwd(), '.local', 'R-library'); " +
                   $"if (dir.exists(.local_lib)) .libPaths(c(.local_lib, .libPaths())); " +
                   $"shiny::runApp('.', host = '127.0.0.1', port = {port}L, launch.browser = FALSE)";

        var psi = new ProcessStartInfo
        {
            FileName = rscriptPath,
            WorkingDirectory = appDir,
            Arguments = $"--vanilla -e \"{expr}\"",
            UseShellExecute = false,
            CreateNoWindow = true,
            RedirectStandardOutput = true,
            RedirectStandardError = true
        };
        var localLib = Path.Combine(appDir, ".local", "R-library");
        if (Directory.Exists(localLib))
            psi.Environment["R_LIBS_USER"] = localLib;

        var proc = new Process { StartInfo = psi, EnableRaisingEvents = true };
        proc.OutputDataReceived += (_, ev) => { if (ev.Data is not null) _rLogs.AppendLine(ev.Data); };
        proc.ErrorDataReceived += (_, ev) => { if (ev.Data is not null) _rLogs.AppendLine(ev.Data); };
        proc.Start();
        proc.BeginOutputReadLine();
        proc.BeginErrorReadLine();
        _rProcess = proc;
    }

    private async Task<bool> WaitForServerAsync(int port, TimeSpan timeout)
    {
        using var http = new HttpClient(new HttpClientHandler { UseProxy = false }) { Timeout = TimeSpan.FromSeconds(1) };
        var deadline = DateTime.UtcNow + timeout;
        while (DateTime.UtcNow < deadline && !_shuttingDown)
        {
            if (_rProcess is { HasExited: true }) return false;
            try
            {
                using var resp = await http.GetAsync($"http://127.0.0.1:{port}/");
                if (resp.IsSuccessStatusCode) return true;
            }
            catch { /* retry */ }
            await Task.Delay(150);
        }
        return false;
    }

    // Rscript starts R as a child process, so end both. .NET Framework has no Kill(entireProcessTree).
    private static void KillTree(Process process)
    {
        using var taskkill = Process.Start(new ProcessStartInfo
        {
            FileName = Path.Combine(Environment.SystemDirectory, "taskkill.exe"),
            Arguments = $"/PID {process.Id} /T /F",
            UseShellExecute = false,
            CreateNoWindow = true
        });
        taskkill?.WaitForExit(5000);
        if (!process.HasExited) process.Kill();
    }

    private void StopRServer()
    {
        _shuttingDown = true;
        try
        {
            if (_rProcess is { HasExited: false })
                KillTree(_rProcess);
        }
        catch { /* ignore */ }
        _rProcess = null;
    }
}
