"""Regenerate export_content.js from build_report.js (run after editing the report text)."""
from pathlib import Path
H = Path(__file__).resolve().parent
L = (H / "build_report.js").read_text(encoding="utf8").split("\n")
def find(prefix): return next(i for i, l in enumerate(L) if l.startswith(prefix))
head = "\n".join(L[1:3]) + "\n" + "\n".join(L[8:21])
helpers = '''
const P = (text, o = {}) => ({ type: "p", text, o });
const H1 = (t) => ({ type: "h1", text: t });
const H2 = (t) => ({ type: "h2", text: t });
function figure(file, caption, widthIn) { return [{ type: "fig", file, caption }]; }
function table(caption, header, rows, widths, opts = {}) { return [{ type: "table", caption, header, rows, widths }]; }
'''
out = (head + helpers
       + "\n".join(L[find("// ---------- data"):find("// ======================= CONTENT")]) + "\n"
       + "\n".join(L[find("const body = [];"):find('body.push(new Paragraph({ children: [new TextRun({ text: "References"')]) + "\n"
       + "\n".join(L[find("const refs = ["):find("refs.forEach")])
       + '\nfs.writeFileSync(path.join(__dirname, "content.json"), JSON.stringify({ body, refs }, null, 1));\n'
       + 'console.log("items", body.length, "refs", refs.length);\n')
(H / "export_content.js").write_text(out, encoding="utf8")
