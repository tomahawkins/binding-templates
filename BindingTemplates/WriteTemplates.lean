import BindingTemplates.Drawing
import BindingTemplates.Svg
import BindingTemplates.Templates

-- Toe or heel page or section.
inductive Binding where
  | toe
  | heel

def createDir' (dir : System.FilePath) : IO Unit := do
  if <- System.FilePath.isDir dir then
    pure ()
  else
    IO.FS.createDir dir

def createDir (company product : String) (bsl : Option Nat) : IO System.FilePath := do
  let generatedTemplates := "generated-templates"
  let company := s!"{generatedTemplates}/{company}"
  createDir' generatedTemplates
  createDir' company
  match bsl with
    | none => return s!"{company}/{product}"
    | some bsl => do
      let dir := s!"{company}/{product}"
      let file := s!"{dir}/{product}-{bsl}"
      createDir' dir
      return file

def drawHoles (h : Holes) : Drawing :=
  match h with
  | Holes.center y => target (0, y)
  | Holes.pair w y => target (-w / 2, y) ++ target (w / 2, y)
  | Holes.triple w y => target (-w / 2, y) ++ target (w / 2, y) ++ target (0, y)

def concat {a : Type} [Append a] [Inhabited a] (lst : List a) : a :=
  List.foldl Append.append default lst

def concatMap (f : a → Drawing) (b : List a) :=
  concat (b.map f)

-- For toe.  Flip for heel.
def trimMountLine : Drawing :=
  dashedLine (0, 2.5) (10, -7.5) ++
  dashedLine (0, 2.5) (-10, -7.5)

def mountLine (b : Binding) : Drawing :=
  translate (55, 0) (text 4 "Mount Line") ++
  line (-40, 0) (40, 0) ++
  -- Dashed lines for trimming.
  match b with
  | Binding.toe => trimMountLine
  | Binding.heel => scale (1, -1) trimMountLine

def bootLine (b : Binding) : Drawing :=
  let msg := match b with
    | Binding.toe => "Boot Toe Edge"
    | Binding.heel => "Boot Heel Edge"
  translate (45, 0) (text 4 msg) ++
  dashedLine (-20, 0) (20, 0)

def skiCenterLine : Binding → Drawing
  | Binding.toe =>
      translate (20, 250) (text 4 "Ski Center Line") ++
      line (0, 0) (0, 300)
  | Binding.heel =>
      translate (20, -250) (text 4 "Ski Center Line") ++
      line (0, 0) (0, -300)

def drawTemplateRegularToe (desc : String) (holes : List Holes) (bsl : Option Nat) : Drawing :=
  -- Toe binding.
  translate (0, - Page.height / 2 + 10) (
    translate (-80, 250) (text 8 desc) ++
    translate (-80, 240) (text 8 "Toe") ++
    (match bsl with
     | none => Drawing.empty
     | some n => translate (-80, 230) (text 8 ("BSL: " ++ toString n))
    ) ++
    mountLine Binding.toe ++
    -- Ski center line.
    skiCenterLine Binding.toe ++
    -- Toe binding.
    match bsl with
    | none => concatMap drawHoles holes
    | some bsl => translate (0, bsl.toFloat / 2) (bootLine Binding.toe ++ concatMap drawHoles holes)
  )

def drawTemplateRegularHeel (desc : String) (holes : List Holes) (bsl : Option Nat) : Drawing :=
  -- Heel binding.
  translate (0, Page.height / 2 - 10) (
    translate (-80, -230) (text 8 desc) ++
    translate (-80, -240) (text 8 "Heel") ++
    (match bsl with
     | none => Drawing.empty
     | some n => translate (-80, -250) (text 8 ("BSL: " ++ toString n))
    ) ++
    mountLine Binding.heel ++
    -- Ski center line.
    skiCenterLine Binding.heel ++
    -- Toe binding.
    match bsl with
    | none => concatMap drawHoles holes
    | some bsl => translate (0, - bsl.toFloat / 2) (bootLine Binding.heel ++ concatMap drawHoles holes)
  )

def coordinatesSvg (d : Drawing) : Drawing :=
  translate (Page.width / 2, Page.height / 2) (scale (1, -1) d)

def drawTemplateRegular (t : Template) (toeHoles heelHoles : List Holes) (bsl : Nat) : IO Unit := do
  IO.println s!"Writing template for {t.company} {t.product} with {bsl} BSL..."
  let file <- createDir t.company t.product (some bsl)
  pdf file [
    (coordinatesSvg (drawTemplateRegularToe t.description toeHoles (Option.some bsl))),
    (coordinatesSvg (drawTemplateRegularHeel t.description heelHoles (Option.some bsl))),
  ]

def drawTemplateCustom (t : Template) (holes : Float → List Holes) (bsl : Nat) : IO Unit := do
  IO.println s!"Writing template for {t.company} {t.product} with {bsl} BSL..."
  let (frontHoles, backHoles) := partitionHoles (holes bsl.toFloat)
  let frontHolesShifted := frontHoles.map (shiftHoles (- bsl.toFloat / 2))
  let backHolesShifted := backHoles.map (shiftHoles (bsl.toFloat / 2))
  let file <- createDir t.company t.product (some bsl)
  pdf file [
    (coordinatesSvg (drawTemplateRegularToe t.description frontHolesShifted (Option.some bsl))),
    (coordinatesSvg (drawTemplateRegularHeel t.description backHolesShifted (Option.some bsl))),
  ]

def drawTemplatePlate (t : Template) (holes : List Holes) : IO Unit := do
  IO.println s!"Writing template for {t.company} {t.product}..."
  let (frontHoles, backHoles) := partitionHoles holes
  let file <- createDir t.company t.product .none
  pdf file [
    coordinatesSvg (drawTemplateRegularToe t.description frontHoles .none),
    coordinatesSvg (drawTemplateRegularHeel t.description backHoles .none),
  ]

def bslRange : List Nat :=
  List.range' 240 (350 - 240 + 1) 1

def drawTemplate (t : Template) : IO Unit :=
  match t.template with
  | TemplateType.regular toe heel => do
      let _ <- bslRange.mapM (drawTemplateRegular t toe heel)
  | TemplateType.custom f => do
      let _ <- bslRange.mapM (drawTemplateCustom t f)
  | TemplateType.plate holes =>
      drawTemplatePlate t holes

def writeTemplates : IO Unit := do
  IO.println "Writing templates..."
  let _ <- templates.mapM drawTemplate
