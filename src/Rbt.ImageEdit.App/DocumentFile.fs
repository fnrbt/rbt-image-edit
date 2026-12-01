module Rbt.ImageEdit.App.DocumentFile

open System
open System.IO
open System.Globalization
open System.Collections.Generic
open Rbt.Renderer
open Rbt.ImageEdit
open Rbt.Sexp

// Fonts retain their decoded data in the AST. Remember their filenames for Save As.
type Document = { Path: string; Config: Rbt.ImageEdit.Sexp.ImageConfig; Root: Layer; FontPath: Text.FontData -> string }

let load path =
    let path = Path.GetFullPath path
    let fonts = Dictionary<Text.FontData,string>(HashIdentity.Reference)
    let resolveFont full =
        let font = Core.Font.load full
        fonts.[font] <- full
        font
    let cfg, root = Rbt.ImageEdit.Sexp.loadFileWithFont resolveFont path
    { Path = path; Config = cfg; Root = Doc.normalize root; FontPath = fun f -> fonts.[f] }

let private number (v:float) = v.ToString("R", CultureInfo.InvariantCulture)
let private num v = SAtom(number v)
let private xy (v:Vec2) = [num (float v.X); num (float v.Y)]
let private col (c:Color) = SAtom(sprintf "#%02x%02x%02x%02x" c.R c.G c.B c.A)
let private boolean b = SAtom(if b then "true" else "false")
let private form h args = SList(SAtom h :: args)
let private kw k v = [SAtom(":" + k); v]
let private rectForm (r:Rect) = SList(xy r.Pos @ xy r.Size)
let rec private param = function
    | PFloat f -> num f | PInt i -> SAtom(string i) | PBool b -> boolean b
    | PColor c -> col c | PStr s -> SStr s | PList xs -> SList(List.map param xs)
let private arguments (a:AdjustRef) = SStr a.Name :: [for KeyValue(k,v) in a.Params do yield! kw k (param v)]
let private gradient = function
    | LinearGradient(a,b,stops,Pad) -> form "linear" ([SList(xy a); SList(xy b)] @ [for s in stops -> col s.StopColor])
    | RadialGradient(c,r,stops,Pad) -> form "radial" ([SList(xy c); num (float r)] @ [for s in stops -> col s.StopColor])
    | _ -> invalidOp "The document contains a paint not supported by .imed."
let private paint = function Solid c -> col c | g -> gradient g
let private svgPath segs =
    let pt (v:Vec2) = number (float v.X) + " " + number (float v.Y)
    segs |> List.map (function
        | MoveTo p -> "M" + pt p | LineTo p -> "L" + pt p | Close -> "Z"
        | QuadTo(c,p) -> "Q" + pt c + " " + pt p
        | CubicTo(a,b,p) -> "C" + pt a + " " + pt b + " " + pt p
        | ArcTo(rx,ry,rot,large,sweep,p) -> String.concat " " ["A" + number (float rx);number (float ry);number (rot*180./Math.PI);string (int (Convert.ToByte large));string (int (Convert.ToByte sweep));pt p]) |> String.concat " " |> SStr

let save path (doc:Document) root =
    let directory = Path.GetDirectoryName(Path.GetFullPath path)
    let asset full = SStr(Path.GetRelativePath(directory, full))
    let rec layer = function
        | Empty -> form "->" []
        | SolidFill c -> form "solid" [col c]
        | GradientFill g -> gradient g
        | Bitmap r -> form "raster" [asset r.Path]
        | Shape(segs,p,rule) -> form "shape" (kw "d" (svgPath segs) @ kw "fill" (paint p) @ (if rule = EvenOdd then kw "rule" (SAtom "evenodd") else []))
        | Caption t -> form "text" ([SStr t.Text] @ kw "size" (num t.Size) @ kw "fill" (col t.Fill) @ kw "x" (num t.X) @ kw "y" (num t.Y) @ kw "bold" (boolean t.Bold) @ (match t.Font with Some f -> kw "font" (asset (doc.FontPath f)) | None -> []))
        | Stack kids -> form "stack" (List.map layer kids)
        | Folder(n,vis,opacity,c) -> form "group" ([SStr n] @ kw "visible" (boolean vis) @ kw "opacity" (num opacity) @ [layer c])
        | Blended(mode,c) -> form "blend" [SAtom(Doc.blendName mode);layer c]
        | Placed(c,xf) ->
            let m = xf.M
            form "place" (kw "matrix" (SList(List.map num [m.M11;m.M12;m.M21;m.M22;m.DX;m.DY])) @ kw "opacity" (num xf.Opacity) @ [layer c])
        | Masked(c,m) -> form "mask" [layer c;layer m]
        | Clipped(r,c) -> form "crop" [rectForm r;layer c]
        | Adjust(a,c) -> form "adjust" (arguments a @ [layer c])
        | AdjustBelow(a,region) ->
            let crop = match region with
                       | None -> []
                       | Some [MoveTo tl;LineTo _;LineTo br;LineTo _;Close] -> kw "region" (SList(xy tl @ [num(float(br.X-tl.X));num(float(br.Y-tl.Y))]))
                       | Some _ -> invalidOp "Adjustment region must be rectangular."
            form "adjust-below" (arguments a @ crop)
    let cfg = doc.Config
    let sx = form "image" ([SList [SAtom(string cfg.W); SAtom(string cfg.H)]] @ kw "bg" (col cfg.Bg) @ kw "out" (SStr cfg.Out) @ [form "canvas" [layer root]])
    let serialized = Rbt.Sexp.Sexp.print 100 sx + Environment.NewLine
    let tmp = Path.Combine(directory, Path.GetRandomFileName())
    try
        File.WriteAllText(tmp, serialized)
        File.Move(tmp, path, true)
    finally
        if File.Exists tmp then File.Delete tmp
