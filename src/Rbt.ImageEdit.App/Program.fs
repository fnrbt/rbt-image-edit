module Rbt.ImageEdit.App.Program

open System
open System.IO
open System.Collections.Generic
open Rbt.Renderer
open Rbt.ImageEdit
open Wisp.Reactive
open Wisp.Layout
open Wisp.Widgets
open Wisp.Tk86Menus
open Wisp.Tk86FilePicker
open Rbt.ImageEdit.App
open Rbt.ImageEdit.App.History

module Controls = Wisp.Tk86Controls
module Forms = Wisp.Tk86Forms
module Surfaces = Wisp.Tk86Surfaces

// ── adjustment catalogue (drives the toolbar + dialogs) ──
type ParamSpec = { Key: string; Label: string; Min: float; Max: float; Default: float }
type AdjKind = KSliders of ParamSpec list | KCurves | KLevels
type AdjSpec = { Name: string; Title: string; Kind: AdjKind }

let private ps key label mn mx def = { Key = key; Label = label; Min = mn; Max = mx; Default = def }
let adjustments =
    [ { Name = "brightness";  Title = "Brightness";  Kind = KSliders [ ps "amount" "Amount" 0.0 2.0 1.2 ] }
      { Name = "contrast";    Title = "Contrast";    Kind = KSliders [ ps "amount" "Amount" 0.0 2.0 1.3 ] }
      { Name = "saturate";    Title = "Saturation";  Kind = KSliders [ ps "amount" "Amount" 0.0 3.0 1.5 ] }
      { Name = "temperature"; Title = "Temperature"; Kind = KSliders [ ps "amount" "Warm ↔ Cool" -1.0 1.0 0.3 ] }
      { Name = "hue";         Title = "Hue";         Kind = KSliders [ ps "degrees" "Degrees" -180.0 180.0 0.0 ] }
      { Name = "grayscale";   Title = "Grayscale";   Kind = KSliders [ ps "amount" "Amount" 0.0 1.0 1.0 ] }
      { Name = "sharpen";     Title = "Sharpen";     Kind = KSliders [ ps "amount" "Amount" 0.0 2.0 0.8 ] }
      { Name = "blur";        Title = "Blur";        Kind = KSliders [ ps "radius" "Radius" 0.0 30.0 8.0 ] }
      { Name = "vignette";    Title = "Vignette";    Kind = KSliders [ ps "amount" "Amount" 0.0 1.0 0.6; ps "radius" "Radius" 0.0 1.0 0.5 ] }
      { Name = "curves";      Title = "Curves";      Kind = KCurves }
      { Name = "levels";      Title = "Levels";      Kind = KLevels } ]

type Tool = HandTool | MoveTool | TextTool | ShapeTool | GradientTool | PickTool

/// A chat entry's role — mirrors chatkit's EntryKind (User/Assistant/Tool/Status), the subset the
/// local mini-agent produces. Tool entries render as a collapsible tool-call card.
type ChatRole = RYou | RAssistant | RTool | RStatus

/// A chat entry. A Tool entry carries a status (`Ok`), the param/diff `Details` (collapsible), and —
/// for edits — the resulting doc `Snapshot` (+ AST diff), so the conversation can optionally restore
/// that document state, independent of undo (dual time-travel).
type ChatEntry =
    { Role: ChatRole; Title: string; Text: string; Ok: bool; Details: string list; Snapshot: Layer option }

type DialogState =
    { LayerIdx: int
      Spec: AdjSpec
      Params: Dictionary<string, Signal<float>>
      Points: Signal<(float * float) list> }

let private buildRef (ds: DialogState) : AdjustRef =
    match ds.Spec.Kind with
    | KCurves ->
        let flat = ds.Points.Peek() |> List.collect (fun (a, b) -> [ PFloat a; PFloat b ])
        { Name = "curves"; Params = pmap [ "points", PList flat ] }
    | _ ->
        { Name = ds.Spec.Name; Params = pmap [ for kv in ds.Params -> kv.Key, PFloat(kv.Value.Peek()) ] }

/// Renders the latest requested document on a background thread, coalescing to the most recent
/// request (intermediate drag ticks are skipped) and posting the framebuffer back to the UI thread.
type private RenderService(render: Layer -> int -> Framebuffer, onFb: Framebuffer -> unit) =
    let gate = obj ()
    let mutable pending: (Layer * int) option = None
    let mutable busy = false
    let rec pump () =
        let work = lock gate (fun () -> let p = pending in pending <- None; (if p.IsNone then busy <- false); p)
        match work with
        | Some(doc, dim) ->
            let fb = render doc dim
            Wisp.Host.uiPost.Value (fun () -> onFb fb)
            pump ()
        | None -> ()
    member _.Request(doc: Layer, dim: int) =
        lock gate (fun () ->
            pending <- Some(doc, dim)
            if not busy then busy <- true; System.Threading.Tasks.Task.Run(pump) |> ignore)

// ── application state ────────────────────────────────────
type AppState(cfg: Sexp.ImageConfig, initialDoc: Layer, headless: bool) =
    let history = History(initialDoc)
    let docSig = refSignal initialDoc
    let currentFb = refSignal (None: Framebuffer option)
    let previewSig = refSignal (None: Layer option)   // live dialog preview overrides docSig
    let dialogSig = refSignal (None: DialogState option)
    let mutable dialogDisposer: unit -> unit = ignore
    let histTick = signal 0
    let zoom = signal 1.0
    let panX = signal 0.0
    let panY = signal 0.0
    let selected = signal 0
    let currentTool = signal HandTool
    let pickedColor = signal Color.white
    let shapeColor = signal (Color.rgb 232uy 88uy 88uy)
    // tool-option state (driven by the per-tool options bar)
    let shapeKind = signal 0                                   // 0 rect · 1 ellipse
    let gradStart = signal (Color.rgb 74uy 132uy 224uy)
    let gradEnd = signal (Color.rgb 244uy 246uy 252uy)
    let gradDir = signal 0                                     // 0 horizontal · 1 vertical
    let textValue = signal "Text"
    let textSize = signal 72.0
    let textBold = signal true
    let textColor = signal Color.white
    let chatLog =
        refSignal
            [ { Role = RAssistant; Title = ""
                Text = "Hi - tell me how to edit the image. Try 'make it vintage', 'boost saturation', or 'add a vignette'."
                Ok = true; Details = []; Snapshot = None } ]
    let chatInput = signal ""

    // Render the whole scene scaled into a `maxDim`-capped framebuffer (display res, not full res).
    let renderInto (doc: Layer) (maxDim: int) : Framebuffer =
        let s = min 1.0 (float maxDim / float (max cfg.W cfg.H))
        let w' = max 1 (int (float cfg.W * s))
        let h' = max 1 (int (float cfg.H * s))
        let frame : Frame = { W = float cfg.W; H = float cfg.H }
        Rbt.Renderer.Scene.render (Raster.create ()) w' h'
            (Clear cfg.Bg :: [ Group(Matrix3x2.scale s s, 1.0, eval frame doc) ])

    let service = RenderService(renderInto, (fun fb -> currentFb.Value <- Some fb; Scheduler.requestFrame ()))

    // initial synchronous render so the first frame (and --shot) has content
    do currentFb.Value <- Some(renderInto initialDoc 1100)
    // on doc/preview change: headless renders synchronously; live mode renders async (coalesced).
    let mutable firstRun = true
    do effect (fun () ->
        let d = match previewSig.Value with Some p -> p | None -> docSig.Value
        if firstRun then firstRun <- false
        elif headless then currentFb.Value <- Some(renderInto d 1400)
        else service.Request(d, (if previewSig.Peek().IsSome then 760 else 1100))) |> ignore

    let bump () =
        selected.Value <- min (selected.Peek()) (max 0 (Doc.layerCount (docSig.Peek()) - 1))
        histTick.Value <- histTick.Peek() + 1
    let closeDialog () =
        dialogDisposer (); dialogDisposer <- ignore
        previewSig.Value <- None
        dialogSig.Value <- None

    member _.Cfg = cfg
    member _.History = history
    member _.HistTick = histTick
    member _.Doc = docSig
    member _.Fb = currentFb
    member _.Zoom = zoom
    member _.PanX = panX
    member _.PanY = panY
    member _.Selected = selected
    member _.DialogSig = dialogSig
    member _.CurrentTool = currentTool
    member _.PickedColor = pickedColor
    member _.ShapeColor = shapeColor
    member _.ShapeKind = shapeKind
    member _.GradStart = gradStart
    member _.GradEnd = gradEnd
    member _.GradDir = gradDir
    member _.TextValue = textValue
    member _.TextSize = textSize
    member _.TextBold = textBold
    member _.TextColor = textColor

    /// Sample a pixel colour from the cached framebuffer at a document-space point (for eyedropper).
    member _.SamplePixel(docX: float, docY: float) =
        match currentFb.Peek() with
        | Some f ->
            let px = int (docX / float cfg.W * float f.W)
            let py = int (docY / float cfg.H * float f.H)
            if px >= 0 && px < f.W && py >= 0 && py < f.H then
                let c = Color.fromPremul (Pixel.toColor f.Px.Span.[py * f.W + px])
                pickedColor.Value <- { c with A = 255uy }
        | None -> ()

    member _.Apply(f: Layer -> Layer, label: string) =
        let d = f (docSig.Peek()) in history.Push(d, label); docSig.Value <- d; bump ()
    member _.ApplyLive(f: Layer -> Layer, label: string) =
        let d = f (docSig.Peek()) in history.ReplaceOrPush(d, label); docSig.Value <- d; bump ()
    member _.Undo() = if history.Undo() then docSig.Value <- history.CurrentDoc; bump ()
    member _.Redo() = if history.Redo() then docSig.Value <- history.CurrentDoc; bump ()
    member _.JumpTo(id) = history.JumpTo id; docSig.Value <- history.CurrentDoc; bump ()

    /// Open an adjustment dialog on a layer; a live-preview effect updates the canvas as params change.
    member _.OpenDialog(spec: AdjSpec, layerIdx: int) =
        closeDialog ()
        let prms = Dictionary<string, Signal<float>>()
        (match spec.Kind with
         | KSliders specs -> for p in specs do prms.[p.Key] <- signal p.Default
         | KLevels -> prms.["black"] <- signal 0.0; prms.["white"] <- signal 255.0; prms.["gamma"] <- signal 1.0
         | KCurves -> ())
        let points = signal [ 0.0, 0.0; 255.0, 255.0 ]
        let ds = { LayerIdx = layerIdx; Spec = spec; Params = prms; Points = points }
        dialogDisposer <-
            effect (fun () ->
                for kv in prms do kv.Value.Value |> ignore   // subscribe
                points.Value |> ignore
                previewSig.Value <- Some(Doc.applyAdjust layerIdx (buildRef ds) (docSig.Peek())))
        dialogSig.Value <- Some ds

    member _.CloseDialog() = closeDialog ()
    member _.ApplyDialog() =
        match dialogSig.Peek() with
        | Some ds ->
            let d = Doc.applyAdjust ds.LayerIdx (buildRef ds) (docSig.Peek())
            history.Push(d, ds.Spec.Name); docSig.Value <- d
            closeDialog (); bump ()
        | None -> ()

    /// 256-bin luminance histogram of the current framebuffer (sampled), normalized to 0..1.
    member _.HistogramBins() : float[] =
        match currentFb.Peek() with
        | Some f ->
            let bins = Array.zeroCreate 256
            let span = f.Px.Span
            let stride = max 1 (f.Px.Length / 40000)
            let mutable k = 0
            while k < f.Px.Length do
                let c = Color.fromPremul (Pixel.toColor span.[k])
                let lum = int (0.299 * float c.R + 0.587 * float c.G + 0.114 * float c.B)
                bins.[max 0 (min 255 lum)] <- bins.[max 0 (min 255 lum)] + 1.0
                k <- k + stride
            let mx = Array.max bins
            if mx > 0.0 then bins |> Array.map (fun v -> v / mx) else bins
        | None -> Array.zeroCreate 256

    member _.ChatLog = chatLog
    member _.ChatInput = chatInput
    /// Send a chat instruction: the mini-agent edits the doc, the turn records the resulting snapshot
    /// (+ AST diff), and the edit is committed to the undo history.
    member _.SendChat() =
        let txt = chatInput.Peek().Trim()
        if txt <> "" then
            let before = docSig.Peek()
            let after, reply, tool = Chat.interpret txt before
            let changed = not (System.Object.ReferenceEquals(before, after))
            let dlines = if changed then Diff.diff before after else []
            let you = { Role = RYou; Title = ""; Text = txt; Ok = true; Details = []; Snapshot = None }
            let toolCard =
                if changed then
                    [ { Role = RTool; Title = tool
                        Text = sprintf "%d node%s changed" dlines.Length (if dlines.Length = 1 then "" else "s")
                        Ok = true; Details = dlines; Snapshot = Some after } ]
                else []
            let assistant = { Role = RAssistant; Title = ""; Text = reply; Ok = true; Details = []; Snapshot = None }
            chatLog.Value <- chatLog.Peek() @ [ you ] @ toolCard @ [ assistant ]
            chatInput.Value <- ""
            if changed then history.Push(after, "chat: " + txt); docSig.Value <- after; bump ()
    /// Dual time-travel: restore the document to a past chat turn's snapshot (records an undo node),
    /// WITHOUT altering the conversation — the chat and document histories are decoupled.
    member _.RestoreChat(snap: Layer) = history.Push(snap, "revert to chat"); docSig.Value <- snap; bump ()

let private ink = Color.rgb 30uy 40uy 46uy
let private slate = Color.rgb 42uy 53uy 60uy
let private accent = Color.rgb 255uy 200uy 86uy
let private enabled () = false
let private button name disabled action = Controls.button (fun () -> name) disabled action
let private btn name action = (button name enabled action).Element
let private label s = Surfaces.label (fun () -> s)
let private heading s = padXY 3. 3. (textBold 13. ink s)
let private gap () = expanded 1 (canvas 1. 1. (fun _ _ _ _ -> []))
let private fit (s:AppState) () = batch (fun () -> s.Zoom.Value <- 1.; s.PanX.Value <- 0.; s.PanY.Value <- 0.)
let private zoomBy (s:AppState) factor () = s.Zoom.Value <- Math.Clamp(s.Zoom.Peek()*factor, 0.1, 8.)
let private radio name choice (sg:Signal<_>) =
    (Forms.radio (fun () -> name) choice (fun () -> sg.Value) enabled (fun v -> sg.Value <- v)).Element
let private scale length mn mx step value changed = (Forms.scale length mn mx step value enabled changed).Element
let private colorPicker (sg:Signal<Color>) =
    (Forms.colorChooser
        (fun () -> let c = sg.Value in (int c.R <<< 16) ||| (int c.G <<< 8) ||| int c.B) enabled
        (fun rgb -> sg.Value <- Color.rgb (byte (rgb >>> 16)) (byte (rgb >>> 8)) (byte rgb))).Element
let private entry columns value submit =
    let key sym _ _ _ _ _ = if sym = 0xff0du || sym = 0xff8du then submit (); true else false
    (Controls.entryWithKeys columns value enabled key ignore).Control.Element

let private canvasView (s: AppState) : Element =
    let vp = ref (0.0, 0.0, 1.0)                  // localLeft, localTop, scale
    let cvSize = ref (0.0, 0.0)                    // canvas viewport size (for pan clamping)
    let toDoc lx ly = let l, t, sc = vp.Value in (lx - l) / sc, (ly - t) / sc
    let panLast = ref (0.0, 0.0)
    // Clamp pan to the image's overflow past the viewport: at fit the image can't move; zoomed in
    // you can only pan within the image (no dragging it off / no empty gaps).
    let clampPan () =
        let cw, ch = cvSize.Value
        let scale = (min (cw / float s.Cfg.W) (ch / float s.Cfg.H)) * s.Zoom.Peek()
        let limX = max 0.0 ((float s.Cfg.W * scale - cw) / 2.0)
        let limY = max 0.0 ((float s.Cfg.H * scale - ch) / 2.0)
        s.PanX.Value <- max -limX (min limX (s.PanX.Peek()))
        s.PanY.Value <- max -limY (min limY (s.PanY.Peek()))
    let moveBase = ref (0.0, 0.0, 0.0, 0.0, -1)   // startDocX, startDocY, baseTx, baseTy, layerIdx
    let shapeStart = ref (0.0, 0.0, 0.0, 0.0)     // startDocX, startDocY, startLx, startLy
    let band = ref (None: (float * float * float * float) option)   // rubber-band local rect
    let handle kind lx ly =
        let docX, docY = toDoc lx ly
        match s.CurrentTool.Peek() with
        | HandTool ->
            match kind with
            | Down -> panLast.Value <- (lx, ly)
            | Move ->
                let px, py = panLast.Value
                s.PanX.Value <- s.PanX.Peek() + (lx - px)
                s.PanY.Value <- s.PanY.Peek() + (ly - py)
                clampPan ()
                panLast.Value <- (lx, ly)
            | Up -> ()
        | MoveTool ->
            match kind with
            | Down -> let idx = s.Selected.Peek() in let bx, by = Doc.getTranslate idx (s.Doc.Peek()) in moveBase.Value <- (docX, docY, bx, by, idx)
            | Move -> let sx, sy, bx, by, idx = moveBase.Value in if idx >= 0 then s.ApplyLive(Doc.setTranslate idx (bx + docX - sx) (by + docY - sy), "move")
            | Up -> ()
        | TextTool ->
            (match kind with
             | Down ->
                 s.Apply(Doc.appendLayer "text" (Doc.textLayerEx docX docY (s.TextValue.Peek()) (s.TextSize.Peek()) (s.TextColor.Peek()) (s.TextBold.Peek())), "add text")
                 s.Selected.Value <- Doc.layerCount (s.Doc.Peek()) - 1
             | _ -> ())
        | ShapeTool | GradientTool ->
            match kind with
            | Down -> shapeStart.Value <- (docX, docY, lx, ly); band.Value <- Some(lx, ly, 0.0, 0.0)
            | Move -> let _, _, slx, sly = shapeStart.Value in band.Value <- Some(min slx lx, min sly ly, abs (lx - slx), abs (ly - sly))
            | Up ->
                let sdx, sdy, _, _ = shapeStart.Value
                (if abs (docX - sdx) > 3.0 && abs (docY - sdy) > 3.0 then
                    let r = rect (min sdx docX) (min sdy docY) (abs (docX - sdx)) (abs (docY - sdy))
                    let layer, name =
                        match s.CurrentTool.Peek() with
                        | GradientTool -> Doc.gradientLayer r (s.GradStart.Peek()) (s.GradEnd.Peek()) (s.GradDir.Peek() = 0), "gradient"
                        | _ when s.ShapeKind.Peek() = 1 -> Doc.shapeEllipseLayer r (s.ShapeColor.Peek()), "ellipse"
                        | _ -> Doc.shapeRectLayer r (s.ShapeColor.Peek()), "shape"
                    s.Apply(Doc.appendLayer name layer, "add " + name)
                    s.Selected.Value <- Doc.layerCount (s.Doc.Peek()) - 1)
                band.Value <- None
        | PickTool -> (match kind with Down -> s.SamplePixel(docX, docY) | _ -> ())
    let el =
        pointerRegion handle
            (canvasFill (fun x y w h ->
                let scale = (min (w / float s.Cfg.W) (h / float s.Cfg.H)) * s.Zoom.Peek()
                let dw, dh = float s.Cfg.W * scale, float s.Cfg.H * scale
                let ll = (w - dw) / 2.0 + s.PanX.Peek()
                let tt = (h - dh) / 2.0 + s.PanY.Peek()
                vp.Value <- (ll, tt, scale)
                cvSize.Value <- (w, h)
                let bg = FillRect(rect x y w h, slate)
                let img =
                    match s.Fb.Peek() with
                    | Some f -> [ DrawImage(f, rect 0.0 0.0 (float f.W) (float f.H), rect (x + ll) (y + tt) dw dh, true) ]
                    | None -> []
                let rb =
                    match band.Value with
                    | Some(bx, by, bw, bh) -> [ StrokeRect(rect (x + bx) (y + by) bw bh, accent, 1.5<px>) ]
                    | None -> []
                bg :: [ Cmd.Clip(Core.rectPath (rect x y w h), NonZero, img @ rb) ]))
    el.OnScroll <- Some(fun dy ->
        s.Zoom.Value <- max 0.1 (min 8.0 (s.Zoom.Peek() * (if dy > 0.0 then 1.1 else 1.0 / 1.1)))
        clampPan ())
    el

let private toolOptions (s:AppState) =
    let opts =
        dyn (fun () -> s.CurrentTool.Value) (fun () ->
            let tools =
                match s.CurrentTool.Peek() with
                | HandTool ->
                    [label "Magnification"; btn "−" (zoomBy s 0.8); Surfaces.label (fun () -> sprintf "%.0f%%" (s.Zoom.Value*100.))
                     btn "+" (zoomBy s 1.25); btn "Fit" (fit s); label "Drag to pan when zoomed in."]
                | MoveTool ->
                    [label "Drag the selected layer."; btn "Reset position" (fun () -> s.Apply(Doc.setTranslate (s.Selected.Peek()) 0. 0., "reset position"))]
                | TextTool ->
                    [label "Caption"; entry 16 s.TextValue ignore; label "Size"
                     scale 110 8. 200. 1. (fun () -> s.TextSize.Value) (fun v -> s.TextSize.Value <- v)
                     (Controls.checkbutton (fun () -> "Bold") enabled s.TextBold).Element; colorPicker s.TextColor
                     label "Click the canvas to place text."]
                | ShapeTool ->
                    [radio "Rectangle" 0 s.ShapeKind; radio "Ellipse" 1 s.ShapeKind; label "Fill"; colorPicker s.ShapeColor
                     label "Drag across the canvas to draw."]
                | GradientTool ->
                    [label "From"; colorPicker s.GradStart; label "To"; colorPicker s.GradEnd
                     radio "Horizontal" 0 s.GradDir; radio "Vertical" 1 s.GradDir; label "Drag to fill a region."]
                | PickTool ->
                    [label "Sample"; canvas 32. 18. (fun x y w h -> [FillRect(rect x y w h,s.PickedColor.Peek())])
                     Surfaces.label (fun () -> let c = s.PickedColor.Value in sprintf "#%02X%02X%02X" c.R c.G c.B)
                     label "Click an image pixel to sample its color."]
            toolbar tools)
    opts

let private assistantPanel (s:AppState) =
    let bubble (e:ChatEntry) =
        let wrap str = Wisp.Atrium.wrapText 13. ink str
        let role = match e.Role with RYou -> "You" | RAssistant -> "Assistant" | RTool -> "Edit" | RStatus -> "Status"
        let details = signal false
        Surfaces.frame Surfaces.Sunken (padding 7. (columnA MStart CStretch 5. [
            textBold 12. ink role
            if e.Title <> "" then wrap e.Title
            wrap e.Text
            if not e.Details.IsEmpty then
                (Controls.checkbutton (fun () -> "Show changes") enabled details).Element
                Wisp.Layout.show (fun () -> details.Value) (fun () -> columnA MStart CStretch 3. [for d in e.Details -> wrap d])
            match e.Snapshot with Some snap -> btn "Restore this version" (fun () -> s.RestoreChat snap) | None -> () ]))
    columnA MStart CStretch 7. [
        heading "Local editing assistant"
        expanded 1 (scrollView (signal 0.) (forEachCol 6. CStretch (fun () -> s.ChatLog.Value |> List.indexed) fst (snd >> bubble)))
        rowA MStart CCenter 4. [expanded 1 (entry 22 s.ChatInput s.SendChat); btn "Send" s.SendChat] ]

let private inspector (s:AppState) adjust =
    let info = memo (fun () -> Doc.layers s.Doc.Value)
    let count () = (info.Value).Length
    let selection () = s.Selected.Value
    let layer () = info.Value |> List.tryFind (fun l -> l.Index = selection ())
    let edit fn name = s.Apply(fn (selection ()), name)
    let move direction () =
        let i = selection ()
        batch (fun () -> s.Apply(Doc.moveLayer i (i+direction), "reorder layer"); s.Selected.Value <- i+direction)
    let layerButton name disable action = (button name disable action).Element
    let browser rows current choose =
        let labels = memo rows
        let scroll = Wisp.Tk86Workspace.scrollModel ()
        let selected = signal -1
        effect (fun () -> selected.Value <- current ()) |> ignore
        let list =
            Wisp.Tk86Workspace.rowList 21 (fun () -> Array.length labels.Value) selected scroll
                (fun r i y _ _ -> r.Text(6, y+2+Wisp.Tk86Raster.ascent, labels.Peek().[i], 0))
                (fun index _ -> choose index)
        Wisp.Tk86Workspace.scrolled None (Some scroll) list
    let layers =
        browser (fun () -> info.Value |> List.map (fun l -> (if l.Visible then "" else "[hidden] ") + l.Name) |> Array.ofList)
                (fun () -> count () - 1 - selection ())
                (fun row -> s.Selected.Value <- count () - 1 - row)
    let history =
        browser (fun () ->
                    s.HistTick.Value |> ignore
                    s.History.Nodes |> List.map (fun n -> sprintf "%s%02d   %s" (String.replicate (s.History.Depth n.Id) "  ") n.Id n.Label) |> Array.ofList)
                (fun () -> s.HistTick.Value |> ignore; s.History.CurrentId) s.JumpTo
    let selectedTools =
        rowA MStart CCenter 4. [
            (Controls.button (fun () -> if layer () |> Option.exists (fun l -> l.Visible) then "Hide" else "Show") enabled
                (fun () -> layer () |> Option.iter (fun l -> edit (fun i -> Doc.setVisible i (not l.Visible)) "visibility"))).Element
            (Controls.button (fun () -> layer () |> Option.map (fun l -> l.Blend) |> Option.defaultValue "Blend") enabled
                (fun () -> edit Doc.cycleBlend "blend")).Element
            label "Opacity"
            expanded 1 (scale 78 0. 1. 0.01 (fun () -> layer () |> Option.map (fun l -> l.Opacity) |> Option.defaultValue 1.)
                            (fun v -> s.ApplyLive(Doc.setOpacity (selection ()) v, "opacity"))) ]
    columnA MStart CStretch 5. [
        heading "Layers  /  front to back"
        expanded 3 layers
        rowA MStart CCenter 3. [
            btn "Add" (fun () ->
                let r = rect (float s.Cfg.W * 0.3) (float s.Cfg.H * 0.3) (float s.Cfg.W * 0.4) (float s.Cfg.H * 0.4)
                s.Apply(Doc.appendLayer "shape" (Doc.shapeRectLayer r (s.ShapeColor.Peek())), "add layer")
                s.Selected.Value <- count () - 1)
            layerButton "Up" (fun () -> selection () >= count ()-1) (move 1)
            layerButton "Down" (fun () -> selection () <= 0) (move -1)
            layerButton "Delete" (fun () -> count () < 2) (fun () ->
                let i = selection ()
                batch (fun () -> s.Apply(Doc.removeLayer i, "delete layer"); s.Selected.Value <- min i (count ()-1))) ]
        selectedTools
        heading "Adjustments"
        for chunk in List.chunkBySize 3 adjustments do
            rowA MStart CCenter 2. [
                for a in chunk -> expanded 1 (btn (if a.Name = "temperature" then "Temp" else a.Title) (fun () -> adjust a))
                for _ in chunk.Length .. 2 -> gap () ]
        heading "Document history"
        expanded 2 history ]

let private adjustmentDialog host (s:AppState) spec =
    s.OpenDialog(spec, s.Selected.Peek())
    let ds = s.DialogSig.Peek().Value
    host.ShowDialog(fun () ->
        let controls = ResizeArray<Controls.Control>()
        let slider title key mn mx step =
            let sg = ds.Params.[key]
            let slider = Forms.scale 156 mn mx step (fun () -> sg.Value) enabled (fun v -> sg.Value <- v)
            controls.Add slider
            rowA MStart CCenter 4. [fixedWidth 66. (label title); slider.Element; Surfaces.label (fun () -> sprintf "%.2f" sg.Value)]
        let body =
            match spec.Kind with
            | KCurves -> curveEditor 235. ds.Points
            | KLevels ->
                columnA MStart CCenter 7. [histogram 240. 70. s.HistogramBins; slider "Black" "black" 0. 255. 1.
                                           slider "White" "white" 0. 255. 1.; slider "Gamma" "gamma" 0.1 3. 0.01]
            | KSliders ps ->
                columnA MStart CStart 6. [for p in ps -> slider p.Label p.Key p.Min p.Max (if p.Max >= 30. then 1. else 0.01)]
        let apply () = s.ApplyDialog(); host.Dismiss()
        let ok, cancel = button "Apply" enabled apply, button "Cancel" enabled (fun () -> s.CloseDialog(); host.Dismiss())
        { Content = dialogCard (spec.Title + "  /  live preview") body [ok.Element; cancel.Element]
          FocusOrder = List.ofSeq controls @ [ok;cancel]; OnAccept = Some apply; OnDismiss = s.CloseDialog })

let private editor (file:DocumentFile.Document) (s:AppState) openDoc stage =
    let path = signal file.Path
    let status = signal "Ready"
    let savedRoot = refSignal (s.Doc.Peek())
    let dirty () = not (obj.ReferenceEquals(savedRoot.Value, s.Doc.Value))
    let tab = signal 0
    let mutable host = Unchecked.defaultof<Shell>
    let report action =
        try action () with
        | :? IOException as e -> status.Value <- e.Message
        | :? UnauthorizedAccessException as e -> status.Value <- e.Message
        | :? FormatException as e -> status.Value <- e.Message
        | :? ArgumentException as e -> status.Value <- e.Message
        | :? IndexOutOfRangeException as e -> status.Value <- e.Message
        | Failure message -> status.Value <- message
    let choose name ext initial picker apply =
        let opts = { InitialDirectory = Path.GetDirectoryName(path.Peek()); InitialName = initial
                     Filters = [| { Label = name; Patterns = [| "*." + ext |] } |] }
        picker host opts (Option.iter (fun p -> report (fun () -> apply p)))
    let saveTo p =
        DocumentFile.save p file (s.Doc.Peek())
        savedRoot.Value <- s.Doc.Peek()
        path.Value <- p; status.Value <- "Saved " + Path.GetFileName p
    let saveAs () = choose "Image document (*.imed)" "imed" (Path.GetFileName(path.Peek())) saveFile saveTo
    let save () = report (fun () -> saveTo (path.Peek()))
    let openFileDialog () =
        let pick () = choose "Image document (*.imed)" "imed" "" openFile (DocumentFile.load >> openDoc)
        if not (dirty ()) then pick () else
            host.ShowDialog(fun () ->
                let discard = button "Discard and open" enabled (fun () -> host.Dismiss(); pick ())
                let cancel = button "Cancel" enabled host.Dismiss
                { Content = dialogCard "Unsaved edits" (label "Open another document without saving these changes?") [cancel.Element;discard.Element]
                  FocusOrder = [cancel;discard]; OnAccept = Some host.Dismiss; OnDismiss = ignore })
    let export () =
        choose "PNG image (*.png)" "png" (Path.GetFileNameWithoutExtension(path.Peek()) + ".png") saveFile (fun p ->
            Export.renderToFile file.Config (s.Doc.Peek()) (Some p) |> ignore
            status.Value <- "Exported " + Path.GetFileName p)
    let adjust spec = adjustmentDialog host s spec
    let item n act = Command(Wisp.Tk86Menus.label n, act)
    let shortcut n key shift action =
        let chord = { Text = (if shift then "Ctrl+Shift+" else "Ctrl+") + string (Char.ToUpperInvariant key)
                      KeySym = uint32 key; Ctrl = true; Shift = shift; Alt = false }
        let l = { Wisp.Tk86Menus.label n with Shortcut = Some chord }
        Command(l, action)
    let menuTitle n = { Wisp.Tk86Menus.label n with Underline = Some 0 }
    let filters = [for spec in adjustments -> item spec.Title (fun () -> adjust spec)]
    let menus =
        [menu (menuTitle "File") [shortcut "Open…" 'o' false openFileDialog; shortcut "Save" 's' false save; shortcut "Save as…" 's' true saveAs; Separator; item "Export PNG…" export]
         menu (menuTitle "Edit") [shortcut "Undo" 'z' false s.Undo; shortcut "Redo" 'z' true s.Redo; Separator
                                  item "Duplicate layer" (fun () -> s.Apply(Doc.duplicateLayer (s.Selected.Peek()), "duplicate"))]
         menu (menuTitle "Filters") filters
         menu (menuTitle "View") [item "Zoom in" (zoomBy s 1.25); item "Zoom out" (zoomBy s 0.8); item "Fit image" (fit s)]]
    shell menus (fun shellHost ->
        host <- shellHost
        let strip = toolbar [
            for t,name in [HandTool,"Hand";MoveTool,"Move";TextTool,"Text";ShapeTool,"Shape";GradientTool,"Gradient";PickTool,"Sample"] do
                radio name t s.CurrentTool
            gap ()
            (button "Undo" (fun () -> s.HistTick.Value |> ignore; not s.History.CanUndo) s.Undo).Element
            (button "Redo" (fun () -> s.HistTick.Value |> ignore; not s.History.CanRedo) s.Redo).Element
            btn "Open…" openFileDialog; btn "Save as…" saveAs; btn "Export PNG…" export ]
        let pane = widthBox 312. (padding 6. (columnA MStart CStretch 5. [
            rowA MStart CCenter 6. [radio "Inspector" 0 tab; radio "Assistant" 1 tab]
            expanded 1 (dyn (fun () -> tab.Value) (fun () -> if tab.Peek() = 0 then inspector s adjust else assistantPanel s)) ]))
        let footer = statusBar [
            { Text = (fun () -> Path.GetFileName(path.Value) + "   •   " + status.Value + (if dirty () then "   •   Modified" else "")); Width = None }
            { Text = (fun () -> sprintf "%d × %d px" s.Cfg.W s.Cfg.H); Width = Some 140. }
            { Text = (fun () -> sprintf "%d layers" (Doc.layerCount s.Doc.Value)); Width = Some 100. }
            { Text = (fun () -> sprintf "%.0f%%" (s.Zoom.Value * 100.)); Width = Some 80. } ]
        let body = background Surfaces.face (columnA MStart CStretch 0. [
            strip; toolOptions s
            expanded 1 (rowA MStart CStretch 0. [expanded 1 (Surfaces.frame Surfaces.Sunken (canvasView s)); pane])
            footer ])
        body.OnPreviewKeyDown <- Some(fun _ sym shift ctrl alt ->
            if ctrl && not (shift || alt) && (sym = uint32 'y' || sym = uint32 'Y') then s.Redo(); true else false)
        match stage with
        | Some "chat" -> tab.Value <- 1; s.ChatInput.Value <- "make it vintage"; s.SendChat()
        | Some "menu" -> host.PostMenu (At(strip, 72., 0.)) filters
        | Some tool ->
            match tool with
            | "text" -> s.CurrentTool.Value <- TextTool | "shape" -> s.CurrentTool.Value <- ShapeTool
            | "gradient" -> s.CurrentTool.Value <- GradientTool | "pick" -> s.CurrentTool.Value <- PickTool; s.SamplePixel(float s.Cfg.W/2., float s.Cfg.H/2.)
            | _ -> adjustments |> List.tryFind (fun a -> a.Name = tool) |> Option.iter adjust
        | None -> ()
        body)

// ── headless verification of edit + history logic ────────
let private selfTest (loaded: Layer) : int =
    let mutable ok = 0
    let mutable bad = 0
    let check name c = if c then ok <- ok + 1; printfn "  ok   %s" name else bad <- bad + 1; printfn "  FAIL %s" name
    let h = History(Doc.normalize loaded)
    let top () = List.head (Doc.layers h.CurrentDoc)
    let v0 = (top ()).Visible
    check "doc has layers" (not (List.isEmpty (Doc.layers h.CurrentDoc)))
    h.Push(Doc.setVisible (top ()).Index (not v0) h.CurrentDoc, "visibility")
    check "visibility edit applied" ((top ()).Visible = not v0)
    h.Undo() |> ignore
    check "undo reverts" ((top ()).Visible = v0)
    h.Redo() |> ignore
    check "redo re-applies" ((top ()).Visible = not v0)
    let n0 = Doc.layerCount h.CurrentDoc
    h.Push(Doc.applyAdjust (top ()).Index { Name = "curves"; Params = pmap [ "points", PList [ PFloat 0.0; PFloat 0.0; PFloat 255.0; PFloat 255.0 ] ] } h.CurrentDoc, "curves")
    check "adjustment applied (layer count stable)" (Doc.layerCount h.CurrentDoc = n0)
    h.Push(Doc.appendLayer "text" (Doc.textLayer 100.0 100.0 "Hi") h.CurrentDoc, "add text")
    check "tool: appendLayer grows stack" (Doc.layerCount h.CurrentDoc = n0 + 1)
    h.Push(Doc.setTranslate 0 50.0 25.0 h.CurrentDoc, "move")
    let tx, ty = Doc.getTranslate 0 h.CurrentDoc
    check "tool: translate round-trips" (abs (tx - 50.0) < 1e-6 && abs (ty - 25.0) < 1e-6)
    // chat mini-agent + dual time-travel
    let cbefore = Doc.normalize loaded
    let cafter, creply, ctool = Chat.interpret "make it vintage" cbefore
    check "chat: interpret edits the doc" (not (System.Object.ReferenceEquals(cbefore, cafter)))
    check "chat: reply is non-empty" (creply.Length > 0)
    check "chat: tool label is set" (ctool <> "")
    check "chat: edit yields an AST diff" (not (List.isEmpty (Diff.diff cbefore cafter)))
    let cnoop, _, _ = Chat.interpret "asdf" cbefore
    check "chat: unknown command is a no-op" (System.Object.ReferenceEquals(cbefore, cnoop))
    h.JumpTo 0
    check "time-travel to root restores initial" ((top ()).Visible = v0)
    printfn ""
    printfn "Rbt.ImageEdit.App: %d passed, %d failed" ok bad
    if bad = 0 then 0 else 1

[<EntryPoint>]
let main argv =
    let args = Array.toList argv
    let docPath = args |> List.tryFind (fun a -> a.EndsWith(".imed", StringComparison.OrdinalIgnoreCase))
                       |> Option.defaultWith (fun () -> let local = "docs/compose.imed" in if File.Exists local then local else Path.Combine(__SOURCE_DIRECTORY__, "../../", local))
    let document = DocumentFile.load docPath
    if List.contains "--selftest" args then selfTest document.Root else
    let shot = match args with "--shot" :: p :: _ -> Some p | _ -> None
    let stage = match args with "--shot" :: _ :: v :: _ when not (v.EndsWith(".imed")) -> Some v | _ -> None
    let root () =
        let current = refSignal document
        dyn (fun () -> current.Value) (fun () ->
            let file = current.Peek()
            let state = AppState(file.Config, file.Root, shot.IsSome)
            editor file state (fun doc -> Focus.blur(); current.Value <- doc) stage)
    match shot with
    | Some path -> Wisp.Host.shot 1200 760 root path; printfn "Wrote %s" path
    | None -> Wisp.Host.run "Rbt.ImageEdit" 1200 760 root
    0
