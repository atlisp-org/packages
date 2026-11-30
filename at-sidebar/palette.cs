
namespace AtPaletteSet
{
    public class AtLispPalette 
    {
	public static PaletteSet ps = new PaletteSet("@LISP");

	// 借鉴 AutoCAD-CS 的 HostCompatibility：DLL 按系列编译（build-matrix.ps1），
	// 运行时再核对 ACADVER，避免 2021-2024 的 net48 模块被 2027 加载后莫名报错。
	private static bool HostOk()
	{
	    string raw;
	    try { raw = Convert.ToString(Application.GetSystemVariable("ACADVER")) ?? ""; }
	    catch { raw = ""; }
	    string[] parts = raw.Split('.');
	    int major = 0, minor = 0;
	    if (parts.Length > 0) int.TryParse(parts[0], out major);
	    string minorPart = parts.Length > 1
		? new string(parts[1].TakeWhile(char.IsDigit).ToArray())
		: "0";
	    int.TryParse(minorPart, out minor);
#if ACAD2021
	    bool ok = major == 24 && minor <= 3;
	    const string family = "AutoCAD 2021-2024";
#elif ACAD2025
	    bool ok = major == 25 && minor <= 1;
	    const string family = "AutoCAD 2025-2026";
#elif ACAD2027
	    bool ok = major == 26;
	    const string family = "AutoCAD 2027";
#else
	    bool ok = true;
	    const string family = "unspecified";
#endif
	    if (ok && Environment.Is64BitProcess) return true;
	    Application.DocumentManager.MdiActiveDocument?.Editor.WriteMessage(
		"\nat-sidebar: this module is for " + family + " x64; ACADVER=" + raw
		+ ". Run build-matrix.ps1 and load the matching net/<series> module.\n");
	    return false;
	}

        [CommandMethod("@Palette")]
	//[CommandMethod("AtPalette")]
	public void AtPalette()
	{
	    if (!HostOk()) return;
	    ps.MinimumSize = new System.Drawing.Size(150, 600);
	    ps.Size = new System.Drawing.Size(200, 600);

	    //UserControl myui = new UserControl();
	    //ps.Add("我的",myui);

	    var palettes = new Dictionary<string, string>{
		{"我的","http://s3.atlisp.cn/palette-mymenu.html"},
		{"@LISP","http://s3.atlisp.cn/palette.html"},
		{"国标", "http://s3.atlisp.cn/gb"},
		{"图库", "http://s3.atlisp.cn/dw/library/"},
		{"填充", "http://s3.atlisp.cn/dw/pattern/"}
	    };
	    for (int i = 0; i < palettes.Count; i++){
		ps.Add(palettes.ElementAt(i).Key,
		       new AtLispWv(palettes.ElementAt(i).Value));
	    }
	    ps.Visible = true;
		ps.DockEnabled = DockSides.Left | DockSides.Right;
	    ps.Dock = DockSides.Left;
	    // ps.KeepFocus=true;
	    // 设置面板样式和透明度
	    // ps.Style = PaletteSetStyles.ShowTabForSingle;
	    //ps.Opacity = 90;
	}
	
    }
}
