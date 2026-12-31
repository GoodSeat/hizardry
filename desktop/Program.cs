using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Drawing;
using System.IO;
using System.Linq;
using System.Runtime.InteropServices;
using System.Text;
using System.Threading;
using System.Threading.Tasks;
using System.Windows.Forms;
using Microsoft.Web.WebView2.Core;
using Microsoft.Web.WebView2.WinForms;

namespace Hizardry.Desktop
{
    internal static class Program
    {
        [STAThread]
        private static void Main(string[] args)
        {
            Application.EnableVisualStyles();
            Application.SetCompatibleTextRenderingDefault(false);

            bool startEditor = args.Any(a => string.Equals(a, "--editor", StringComparison.OrdinalIgnoreCase));
            string portArg = ParseFlag(args, "--port") ?? "0";
            string rootArg = ParseFlag(args, "--root");
            string scenarioArg = ParseFlag(args, "--scenario");
            string keyArg = ParseFlag(args, "--key");

            string rootDir = ResolveRootDir(rootArg);
            string backendExe = FindBackendExe(rootDir);
            if (backendExe == null)
            {
                MessageBox.Show(
                    "バックエンド実行ファイルが見つかりません。\n" +
                    "bin\\hizardry-core.exe（または開発ビルドの hizardry-web.exe）を確認してください。\n\n" +
                    "探索ルート: " + rootDir,
                    "Hizardry 起動エラー",
                    MessageBoxButtons.OK,
                    MessageBoxIcon.Error
                );
                return;
            }

            using (var host = new BackendHost(rootDir, backendExe, portArg, scenarioArg, keyArg))
            {
                string baseUrl;
                try
                {
                    baseUrl = host.StartAndWaitReady(TimeSpan.FromSeconds(15));
                }
                catch (Exception ex)
                {
                    MessageBox.Show(
                        "Hizardry サーバーの起動に失敗しました。\n\n" + ex.Message,
                        "Hizardry 起動エラー",
                        MessageBoxButtons.OK,
                        MessageBoxIcon.Error
                    );
                    return;
                }

                string initialUrl = startEditor ? baseUrl + "editor/" : baseUrl;
                if (!IsWebView2Available())
                {
                    MessageBox.Show(
                        "Microsoft Edge WebView2 ランタイムが見つからないため、既定のブラウザで開きます。\n" +
                        "ゲームを終了するときは OK を押してください。",
                        "Hizardry",
                        MessageBoxButtons.OK,
                        MessageBoxIcon.Information
                    );
                    Process.Start(new ProcessStartInfo(initialUrl) { UseShellExecute = true });
                    return;
                }

                using (var form = new MainForm(baseUrl, initialUrl, startEditor))
                {
                    Application.Run(form);
                }
            }
        }

        private static bool IsWebView2Available()
        {
            try
            {
                string ver = CoreWebView2Environment.GetAvailableBrowserVersionString();
                return !string.IsNullOrWhiteSpace(ver);
            }
            catch
            {
                return false;
            }
        }

        private static string ParseFlag(string[] args, string flag)
        {
            for (int i = 0; i < args.Length - 1; i++)
            {
                if (string.Equals(args[i], flag, StringComparison.OrdinalIgnoreCase))
                    return args[i + 1];
            }
            return null;
        }

        private static string ResolveRootDir(string explicitRoot)
        {
            if (!string.IsNullOrWhiteSpace(explicitRoot) && Directory.Exists(explicitRoot))
                return Path.GetFullPath(explicitRoot);

            string cur = Path.GetFullPath(AppDomain.CurrentDomain.BaseDirectory);
            // Walk up up to 4 levels so launching from desktop/bin/Release/ during dev finds repo root
            for (int i = 0; i < 5; i++)
            {
                if (Directory.Exists(Path.Combine(cur, "scenarios")) &&
                    (Directory.Exists(Path.Combine(cur, "res")) || Directory.Exists(Path.Combine(cur, "bin"))))
                {
                    return cur;
                }
                DirectoryInfo parent = Directory.GetParent(cur);
                if (parent == null) break;
                cur = parent.FullName;
            }
            return Path.GetFullPath(AppDomain.CurrentDomain.BaseDirectory);
        }

        private static string FindBackendExe(string rootDir)
        {
            string[] directCandidates =
            {
                Path.Combine(rootDir, "bin", "hizardry-core.exe"),
                Path.Combine(rootDir, "bin", "hizardry-web.exe"),
                Path.Combine(rootDir, "hizardry-core.exe"),
                Path.Combine(rootDir, "hizardry-web.exe")
            };
            foreach (string c in directCandidates)
            {
                if (File.Exists(c)) return c;
            }

            // Dev fallback: newest hizardry-web.exe in .stack-work/install
            string stackInstall = Path.Combine(rootDir, ".stack-work", "install");
            if (Directory.Exists(stackInstall))
            {
                try
                {
                    string best = Directory
                        .EnumerateFiles(stackInstall, "hizardry-web.exe", SearchOption.AllDirectories)
                        .OrderByDescending(File.GetLastWriteTimeUtc)
                        .FirstOrDefault();
                    if (best != null) return best;
                }
                catch { }
            }
            return null;
        }
    }

    internal sealed class MainForm : Form
    {
        private readonly string _baseUrl;
        private readonly string _initialUrl;
        private readonly WebView2 _webView;
        private readonly List<Form> _childForms = new List<Form>();
        private CoreWebView2Environment _wvEnv;

        public MainForm(string baseUrl, string initialUrl, bool startEditor)
        {
            _baseUrl = baseUrl;
            _initialUrl = initialUrl;

            Text = startEditor ? "Hizardry Studio" : "Hizardry";
            Width = 1320;
            Height = 860;
            MinimumSize = new Size(900, 620);
            StartPosition = FormStartPosition.CenterScreen;
            BackColor = Color.FromArgb(11, 13, 19);
            ForeColor = Color.FromArgb(226, 232, 240);

            var menu = BuildMenuStrip();
            _webView = new WebView2
            {
                Dock = DockStyle.Fill,
                DefaultBackgroundColor = Color.FromArgb(11, 13, 19)
            };

            Controls.Add(_webView);
            Controls.Add(menu);
            MainMenuStrip = menu;

            Load += async (s, e) => await InitWebViewAsync();
            FormClosing += (s, e) =>
            {
                foreach (var cf in _childForms.ToArray())
                {
                    try { if (!cf.IsDisposed) cf.Close(); } catch { }
                }
            };
        }

        private MenuStrip BuildMenuStrip()
        {
            var strip = new MenuStrip
            {
                BackColor = Color.FromArgb(17, 22, 34),
                ForeColor = Color.FromArgb(226, 232, 240),
                Renderer = new DarkMenuRenderer(),
                Padding = new Padding(4, 1, 4, 1)
            };

            var btnGame = new ToolStripMenuItem("ゲーム画面") { ForeColor = Color.FromArgb(226, 232, 240) };
            btnGame.Click += (s, e) => NavigateTo(_baseUrl, "Hizardry");

            var btnEditor = new ToolStripMenuItem("シナリオエディタ") { ForeColor = Color.FromArgb(226, 232, 240) };
            btnEditor.Click += (s, e) => NavigateTo(_baseUrl + "editor/", "Hizardry Studio");

            var btnReload = new ToolStripMenuItem("再読み込み") { ForeColor = Color.FromArgb(180, 196, 218) };
            btnReload.Click += (s, e) => _webView.CoreWebView2?.Reload();

            var btnBrowser = new ToolStripMenuItem("外部ブラウザで開く") { ForeColor = Color.FromArgb(180, 196, 218) };
            btnBrowser.Click += (s, e) =>
            {
                string target = _webView.Source != null ? _webView.Source.ToString() : _baseUrl;
                Process.Start(new ProcessStartInfo(target) { UseShellExecute = true });
            };

            strip.Items.Add(btnGame);
            strip.Items.Add(btnEditor);
            strip.Items.Add(new ToolStripSeparator());
            strip.Items.Add(btnReload);
            strip.Items.Add(btnBrowser);
            return strip;
        }

        private void NavigateTo(string url, string title)
        {
            Text = title;
            if (_webView.CoreWebView2 != null)
                _webView.CoreWebView2.Navigate(url);
        }

        private async Task InitWebViewAsync()
        {
            string userDataDir = Path.Combine(Path.GetTempPath(), "HizardryWebView2");
            _wvEnv = await CoreWebView2Environment.CreateAsync(null, userDataDir);
            await _webView.EnsureCoreWebView2Async(_wvEnv);

            _webView.CoreWebView2.Settings.IsStatusBarEnabled = false;
            _webView.CoreWebView2.Settings.AreDefaultContextMenusEnabled = true;
            _webView.CoreWebView2.Settings.AreDevToolsEnabled = true;

            // Open window.open (e.g. "Instant Playtest" from Studio Editor) in a clean child WebView2 window
            _webView.CoreWebView2.NewWindowRequested += (s, e) =>
            {
                e.Handled = true;
                string uri = e.Uri;
                if (string.IsNullOrWhiteSpace(uri)) return;
                if (uri.StartsWith(_baseUrl, StringComparison.OrdinalIgnoreCase))
                {
                    OpenChildWindow(uri);
                }
                else
                {
                    Process.Start(new ProcessStartInfo(uri) { UseShellExecute = true });
                }
            };

            _webView.CoreWebView2.Navigate(_initialUrl);
        }

        private void OpenChildWindow(string url)
        {
            var child = new Form
            {
                Text = "Hizardry テストプレイ",
                Width = 1180,
                Height = 780,
                StartPosition = FormStartPosition.CenterParent,
                BackColor = Color.FromArgb(11, 13, 19)
            };
            var wv = new WebView2
            {
                Dock = DockStyle.Fill,
                DefaultBackgroundColor = Color.FromArgb(11, 13, 19)
            };
            child.Controls.Add(wv);
            child.Load += async (s, e) =>
            {
                await wv.EnsureCoreWebView2Async(_wvEnv);
                wv.CoreWebView2.Settings.IsStatusBarEnabled = false;
                wv.CoreWebView2.Navigate(url);
            };
            child.FormClosed += (s, e) => _childForms.Remove(child);
            _childForms.Add(child);
            child.Show(this);
        }
    }

    internal sealed class DarkMenuRenderer : ToolStripProfessionalRenderer
    {
        public DarkMenuRenderer() : base(new DarkColorTable()) { }
    }

    internal sealed class DarkColorTable : ProfessionalColorTable
    {
        public override Color MenuStripGradientBegin => Color.FromArgb(17, 22, 34);
        public override Color MenuStripGradientEnd => Color.FromArgb(17, 22, 34);
        public override Color MenuItemSelected => Color.FromArgb(37, 50, 74);
        public override Color MenuItemBorder => Color.FromArgb(60, 82, 118);
        public override Color MenuItemPressedGradientBegin => Color.FromArgb(30, 41, 59);
        public override Color MenuItemPressedGradientEnd => Color.FromArgb(30, 41, 59);
    }

    internal sealed class BackendHost : IDisposable
    {
        private readonly string _rootDir;
        private readonly string _exePath;
        private readonly string _portArg;
        private readonly string _scenarioArg;
        private readonly string _keyArg;
        private Process _proc;
        private ChildJobObject _job;

        public BackendHost(string rootDir, string exePath, string portArg, string scenarioArg, string keyArg)
        {
            _rootDir = rootDir;
            _exePath = exePath;
            _portArg = portArg;
            _scenarioArg = scenarioArg;
            _keyArg = keyArg;
        }

        public string StartAndWaitReady(TimeSpan timeout)
        {
            var argList = new List<string>
            {
                "--web",
                "--port", _portArg,
                "--root", QuoteArg(_rootDir)
            };
            if (!string.IsNullOrWhiteSpace(_scenarioArg))
            {
                argList.Add("--scenario");
                argList.Add(QuoteArg(_scenarioArg));
            }
            if (!string.IsNullOrWhiteSpace(_keyArg))
            {
                argList.Add("--key");
                argList.Add(QuoteArg(_keyArg));
            }

            var psi = new ProcessStartInfo
            {
                FileName = _exePath,
                Arguments = string.Join(" ", argList),
                WorkingDirectory = _rootDir,
                UseShellExecute = false,
                CreateNoWindow = true,
                RedirectStandardOutput = true,
                RedirectStandardError = true,
                StandardOutputEncoding = Encoding.UTF8,
                StandardErrorEncoding = Encoding.UTF8
            };

            var readyEvent = new ManualResetEventSlim(false);
            string readyUrl = null;
            var errBuf = new StringBuilder();

            _proc = new Process { StartInfo = psi, EnableRaisingEvents = true };
            _proc.OutputDataReceived += (s, e) =>
            {
                if (e.Data == null) return;
                if (readyUrl == null && e.Data.StartsWith("HIZARDRY_READY ", StringComparison.Ordinal))
                {
                    readyUrl = e.Data.Substring("HIZARDRY_READY ".Length).Trim();
                    readyEvent.Set();
                }
            };
            _proc.ErrorDataReceived += (s, e) =>
            {
                if (e.Data != null && errBuf.Length < 4096) errBuf.AppendLine(e.Data);
            };
            _proc.Exited += (s, e) => readyEvent.Set();

            _proc.Start();
            try
            {
                _job = new ChildJobObject();
                _job.AssignProcess(_proc);
            }
            catch
            {
                // Job object assignment is best-effort; Dispose() still kills the process cleanly.
            }

            _proc.BeginOutputReadLine();
            _proc.BeginErrorReadLine();

            if (!readyEvent.Wait(timeout) || string.IsNullOrWhiteSpace(readyUrl))
            {
                string detail = errBuf.Length > 0 ? "\n" + errBuf.ToString() : "";
                Dispose();
                throw new InvalidOperationException("サーバーからの準備完了通知がタイムアウトしました。" + detail);
            }

            return readyUrl;
        }

        private static string QuoteArg(string s)
        {
            if (string.IsNullOrEmpty(s)) return "\"\"";
            if (!s.Contains(" ") && !s.Contains("\"")) return s;
            return "\"" + s.Replace("\"", "\\\"") + "\"";
        }

        public void Dispose()
        {
            try
            {
                if (_proc != null && !_proc.HasExited)
                {
                    _proc.Kill();
                    _proc.WaitForExit(2000);
                }
            }
            catch { }
            try { _proc?.Dispose(); } catch { }
            try { _job?.Dispose(); } catch { }
            _proc = null;
            _job = null;
        }
    }

    // Ensures child hizardry-core.exe is terminated automatically by Windows even if Hizardry.exe crashes.
    internal sealed class ChildJobObject : IDisposable
    {
        private IntPtr _handle;

        public ChildJobObject()
        {
            _handle = CreateJobObject(IntPtr.Zero, null);
            if (_handle == IntPtr.Zero) return;
            var info = new JOBOBJECT_EXTENDED_LIMIT_INFORMATION
            {
                BasicLimitInformation = new JOBOBJECT_BASIC_LIMIT_INFORMATION
                {
                    LimitFlags = 0x2000 // JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE
                }
            };
            int len = Marshal.SizeOf(typeof(JOBOBJECT_EXTENDED_LIMIT_INFORMATION));
            IntPtr ptr = Marshal.AllocHGlobal(len);
            try
            {
                Marshal.StructureToPtr(info, ptr, false);
                SetInformationJobObject(_handle, 9 /* ExtendedLimitInformation */, ptr, (uint)len);
            }
            finally
            {
                Marshal.FreeHGlobal(ptr);
            }
        }

        public void AssignProcess(Process proc)
        {
            if (_handle != IntPtr.Zero && proc != null)
                AssignProcessToJobObject(_handle, proc.Handle);
        }

        public void Dispose()
        {
            if (_handle != IntPtr.Zero)
            {
                CloseHandle(_handle);
                _handle = IntPtr.Zero;
            }
        }

        [DllImport("kernel32.dll", CharSet = CharSet.Unicode)]
        private static extern IntPtr CreateJobObject(IntPtr lpJobAttributes, string lpName);

        [DllImport("kernel32.dll")]
        private static extern bool SetInformationJobObject(IntPtr hJob, int infoType, IntPtr lpJobObjectInfo, uint cbJobObjectInfoLength);

        [DllImport("kernel32.dll")]
        private static extern bool AssignProcessToJobObject(IntPtr hJob, IntPtr hProcess);

        [DllImport("kernel32.dll")]
        private static extern bool CloseHandle(IntPtr hObject);

        [StructLayout(LayoutKind.Sequential)]
        private struct JOBOBJECT_BASIC_LIMIT_INFORMATION
        {
            public long PerProcessUserTimeLimit;
            public long PerJobUserTimeLimit;
            public uint LimitFlags;
            public UIntPtr MinimumWorkingSetSize;
            public UIntPtr MaximumWorkingSetSize;
            public uint ActiveProcessLimit;
            public UIntPtr Affinity;
            public uint PriorityClass;
            public uint SchedulingClass;
        }

        [StructLayout(LayoutKind.Sequential)]
        private struct IO_COUNTERS
        {
            public ulong ReadOperationCount;
            public ulong WriteOperationCount;
            public ulong OtherOperationCount;
            public ulong ReadTransferCount;
            public ulong WriteTransferCount;
            public ulong OtherTransferCount;
        }

        [StructLayout(LayoutKind.Sequential)]
        private struct JOBOBJECT_EXTENDED_LIMIT_INFORMATION
        {
            public JOBOBJECT_BASIC_LIMIT_INFORMATION BasicLimitInformation;
            public IO_COUNTERS IoInfo;
            public UIntPtr ProcessMemoryLimit;
            public UIntPtr JobMemoryLimit;
            public UIntPtr PeakProcessMemoryUsed;
            public UIntPtr PeakJobMemoryUsed;
        }
    }
}
