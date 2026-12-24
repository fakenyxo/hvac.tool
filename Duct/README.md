# Duct for ZWCAD · 2D HVAC drafting

**[Download Duct.zip](https://github.com/fakenyxo/hvac.tool/raw/refs/heads/main/Duct/Duct.zip)** · [View Duct.lsp](Duct.lsp) · [Share this guide](https://github.com/fakenyxo/hvac.tool/tree/main/Duct)

Draw a rectangular duct by entering its width, height and airflow, then picking centreline points. Duct adds elbows, transitions, collars and labels. You can edit the connected network later with grips or the Duct ribbon.

**Tested on Windows with ZWCAD 2026 Professional.** Other CAD products and editions have not been verified.

[Install](#installation) · [Ribbon](#ribbon) · [Shortcuts](#shortcuts) · [First run](#first-run) · [All commands](#commands) · [Grip editing](#grips) · [Troubleshooting](#troubleshooting) · [Support](#support)

## Quick start

1. Download **Duct.zip** above and choose **Extract All**. Keep the extracted files together in a permanent folder.
2. Open a blank drawing. Run `APPLOAD`, select **Duct.lsp** and click **Load**. The Duct ribbon should appear automatically.
3. Run `DTU` to check the drawing scale. Duct dimensions default to millimetres. Run `DTS` to choose a style and airflow unit.
4. Type `DT` or choose **Duct → Draw → Duct**. Enter width, height and airflow. Click a start point, click two more points to make a turn and press **Enter**.
5. Type `DTR` and select a wall. Check a property to unlock it, edit the value, then click **OK**.

For automatic loading in future drawings, add **Duct.lsp** to the Startup Suite as described below.

<a id="installation"></a>
## Installation

### What to copy to another computer

**Only `Duct.lsp` is required.** It includes the Duct ribbon and all five dynamic damper definitions. Extract the ZIP before loading the LISP. The other files are optional.

| File | Purpose |
| --- | --- |
| [Duct.lsp](Duct.lsp) | Required for drafting, editing, automatic connections and all ten commands. |
| [Duct.cuix](Duct.cuix) | Optional copy of the embedded ribbon for manual loading. |
| [Duct-aliases.txt](Duct-aliases.txt) | Optional autocomplete descriptions for ZWCAD. The LISP already defines the short commands. |
| [DTB-Examples.dwg](DTB-Examples.dwg) | Three end-split layouts to inspect or practise on. |
| [Damper-Examples.dwg](Damper-Examples.dwg) | Five damper types fitted to different duct widths. |
| `README.md` | This guide. |

The tool uses AutoLISP, Visual LISP command reactors, ActiveX and dynamic blocks. If you downloaded the whole GitHub repository, open the extracted **Duct** folder. You can load the files there directly.

### Load the commands and enable automatic startup

1. Save `Duct.lsp` in a permanent local folder, for example `%LOCALAPPDATA%\Duct`.
2. Open ZWCAD and start a blank drawing. Type `APPLOAD` and press **Enter**.
3. Browse to `Duct.lsp`, select it and click **Load**. The command line should display `Duct loaded. DT to draw.`
4. In `APPLOAD`, open **Startup Suite**, choose **Add** and select that same `Duct.lsp`. Close the dialogs. Only the LISP belongs in the Startup Suite.
5. Open a second blank drawing. Type `DUCT` and check that the width prompt appears. Press **Esc** to cancel. Type `DT` and check for the same prompt.
6. Select the **Duct** ribbon tab. Try [the first run](#first-run) and [DTD](#dtd). No separate damper drawing is needed.

<a id="ribbon"></a>
### Ribbon setup and repair

After loading the LISP, run `RIBBON` if the ribbon is hidden. Select **Duct**. If the tab is missing, run `DTRIBBON` once.

| Task | Command line | Duct ribbon |
| --- | --- | --- |
| Draw a main or side collar | `DT` | Draw → Duct |
| Split a free end | `DTB` | Draw → Duct Branch |
| Add or edit dampers | `DTD` | Draw → Damper |
| Add or remove insulation | `DTI` | Draw → Insulation |
| Change size, airflow or insulation | `DTR` | Edit → Resize |
| Change a reducer angle | `DTA` | Edit → Reducer |
| Reverse collar tails | `DTF` | Edit → Reverse |
| Connect existing ductwork | `DTL` | Edit → Link Ducts |
| Edit styles and labels | `DTS` | Setup → Settings |
| Set input and drawing units | `DTU` | Setup → Units |

#### If the tab or buttons are missing

Ribbon buttons use the full command names and work independently of PGP shortcuts.

- If the ribbon is hidden, run `RIBBON`. Run `DTRIBBON` to retry loading the Duct tab. This setup command checks for the NYXODUCT menu group before adding it.
- The LISP writes a small ribbon cache under `%LOCALAPPDATA%\Duct`. If automatic loading fails, run `CUILOAD`, browse to the included `Duct.cuix` and load it as a partial customization. Keep that file in its permanent folder. Avoid loading the same menu group twice.
- If the tab is loaded but hidden in a particular workspace, run `CUI`, edit the current workspace, enable the **Duct** tab under Ribbon Tabs, then apply the changes.
- If a button reports Unknown command, load `Duct.lsp` in that drawing. The ribbon alone does not provide the commands.
- On first damper use the LISP decodes its embedded block library to a temporary file, imports the definitions and removes that file. This requires Windows MSXML 6 and ADODB.Stream. The original user drawing is not needed.

The drawing stores geometry and connection data. Load the LISP in every drawing you edit so grip changes and branch cleanup work. Someone opening a DWG without the tool can still view the geometry.

<a id="shortcuts"></a>
### Optional autocomplete and the DT text shortcut

If `DT` shows `DT (TEXT)` or the list shows bare shortcuts such as `DTB`, update the active profile's alias file.

1. At the CAD command line, enter `(findfile "ZWCAD.pgp")` to locate the active file. Make a backup of it.
2. Open that file and `Duct-aliases.txt` in a text editor. Match the ten shortcuts in the [command reference](#commands). Replace conflicting lines and add missing ones. Keep unrelated aliases intact.
3. For example, the entries for drawing, splitting and dampers should read as follows.

```text
DT,        *DUCT
DTB,       *DUCTBRANCH
DTD,       *DUCTDAMPER
DTI,       *DUCTINSULATION
```

4. Save the PGP file and restart ZWCAD.
5. Type `DT` to check the suggestions. Use `TEXT` or `DTEXT` for single-line lettering. If you prefer to keep your text shortcut, use the full command `DUCT` for drafting.

### Updating an existing installation

Back up the working files and a sample drawing. Replace `Duct.lsp` in its permanent folder. If the path changed, remove the obsolete Startup Suite entry and add the new one. Restart ZWCAD or reload the new LISP with `APPLOAD` in each open drawing. Avoid loading two versions at once.

<a id="first-run"></a>
## First run

Use a blank millimetre drawing in model space, World UCS, plan view. Make a visible, thawed, unlocked layer current. Duct draws in the XY plane. Width controls the distance across the plan. Height is the second dimension in the label. This example uses the Standard style and cubic feet per minute (CFM). Use [DTS](#dts) to change airflow units.

1. Type `DT`. Enter `600` for width, `300` for height and `1000` for CFM. Press **Enter** after each value.
2. Enter `0,0` for the start and `5000,0` for the next centreline point. Start at the equipment end so collar tails face it.
3. Enter `5000,3000`. The turn produces an elbow with a 150 mm inner radius and a 750 mm outer radius.
4. Type `S` for **Size**. Enter `400`, `200` and `650`. Enter `5000,5500` for the next point. The size change creates a reducer.
5. Press **Enter** to finish. Use Zoom Extents if the drawing is outside the view. Check the closed free ends and the size above the airflow on each labelled straight.
6. To try a collar, start `DT` again. Enter `250`, `150` and `200`. Use **Nearest** to pick the upper wall near `2000,300`. Pick `2000,2000` and press **Enter**. The branch should meet the main squarely.

You can pick points with the mouse throughout. The coordinates above are for a repeatable example. Press **F8** for orthogonal routing. At a prompt, **Enter** accepts the value in angle brackets. A prompt without a default requires input.

<a id="commands"></a>
## Command reference

| Shortcut | Full name | Use it to |
| --- | --- | --- |
| [DT](#dt) | `DUCT` | Draw, extend or branch from a side wall. |
| [DTB](#dtb) | `DUCTBRANCH` | Divide a free end into two outlets. |
| [DTR](#dtr) | `DUCTRESIZE` | Edit size, airflow or insulation on a segment or run. |
| [DTA](#dta) | `DUCTANGLE` | Change the angle of an existing reducer. |
| [DTD](#dtd) | `DUCTDAMPER` | Place, change, flip, reposition or remove a damper. |
| [DTI](#dti) | `DUCTINSULATION` | Set or remove exterior insulation across a network or selected area. |
| [DTF](#dtf) | `DUCTREVERSE` | Reverse collar tails on a host run. |
| [DTL](#dtl) | `DUCTLINK` | Convert existing geometry or join managed runs. |
| [DTS](#dts) | `DUCTSET` | Manage duct styles, airflow units, labels, insulation colours and reducer defaults. |
| [DTU](#dtu) | `DUCTUNITS` | Set duct input and drawing coordinate units. |

A **segment** is one straight leg. A **run** follows connected legs through bends and transitions. A **network** includes the main and its attached branch runs. A **managed duct** is one created with `DT` or converted with `DTL`.

<a id="dt"></a>
### DT — Draw and extend ducts

Enter width, height and airflow in the displayed unit, then choose how to begin. All three values must be positive.

| Where you start | Result |
| --- | --- |
| An empty point | Starts an independent centreline. |
| Midpoint of a free downstream end cap | Extends the existing run. A new size creates a reducer and a new direction creates a bend. |
| A straight side wall using **Nearest** | Creates a perpendicular collar. Pick the next point on the side where the branch should go. |
| The unused portion of a `DTB` end seam | Connects branch 2 with the direction saved by `DTB`. |
| Type `Free`, then pick a point | Bypasses automatic connection, useful for a separate duct near existing geometry. |

Continue picking centreline points. To connect an independent run as you finish it, snap the last point to an existing outlet or straight wall. If you already began on a connected duct, finish the run and use [stretch to connect](#grips) for a separate target network.

- **S / Size** changes width, height and airflow for the next leg. Pick the next point to place the transition. Changing airflow alone leaves the wall spacing unchanged.
- **U / Undo** removes the last accepted routing step while you are drawing.
- **Enter or Esc** finishes at the last accepted point and closes free ends. Esc before the first completed leg leaves no new duct.

Elbows use an inner radius of 150 mm and an outer radius of 150 mm plus incoming width. A side collar has a 100 × 100 mm diagonal tail. Its base uses the continuous main wall without a duplicate polyline. To change the tail direction, use [DTF](#dtf).

<a id="dtb"></a>
### DTB — Split a main into two outlets

Use `DTB` at the **end** of a main. For a takeoff along the side, use `DT` instead. Look from the start of the run toward the outlet. Branch 1 occupies the left part of the opening and branch 2 occupies the right.

| Layout | Branch 1 | Branch 2 |
| --- | --- | --- |
| `Both` (default) | Turns left | Turns right |
| `Left` | Turns left | Continues straight |
| `Right` | Continues straight | Turns right |

1. Finish the main. Type `DTB` and select its last straight. If the main has no stored airflow, supply it when prompted.
2. Choose a layout. Enter **only branch 1 airflow**. It must be greater than zero and smaller than the main CFM so both openings have positive width.
3. Read the two calculated opening widths. Enter branch 1's final width and height after its reducer.
4. Click beyond the fitting to set the first straight. The first click projects onto the chosen outlet axis. Continue routing with ordinary points, `S` or `U`. Finish with **Enter** or **Esc**. There is no numerical branch-length prompt.
5. Start `DT` when ready for branch 2. Enter its final width, height and **its own airflow**. Snap to the midpoint of the unused portion of the end seam. Check for the branch 2 connection message, then pick a point beyond the fitting and continue drafting. You can save and reopen the DWG between branches.

**Opening calculation**

```text
Branch 1 opening = main width × branch 1 CFM / main CFM
Branch 2 opening = main width − branch 1 opening
```

For a 600 × 300 main carrying 1,000 CFM, an upstream collar may already take 150 CFM.

| Outlet | Entered airflow | Opening | Size after transition |
| --- | ---: | ---: | ---: |
| Branch 1 | 400 CFM | 240 mm | 400 × 200 mm |
| Branch 2 | 450 CFM | 360 mm | 500 × 200 mm |

The first opening is `600 × 400 / 1000 = 240 mm`. The second gets the remaining 360 mm. The two outlet airflows total 850 CFM. Duct accepts the difference and leaves both values under your control. Changing branch 2 CFM alone leaves both openings unchanged. A straight split outlet uses a 300 mm throat before its reducer.

Open [DTB-Examples.dwg](DTB-Examples.dwg) to compare the three layouts.

<a id="dtr"></a>
### DTR — Edit duct properties

1. Type `DTR` or click **Resize**. Select a managed wall, size note or fitting. Pick a straight wall to identify a specific segment.
2. **Duct Properties** shows that segment’s width, height, airflow and insulation thickness in the units beside each field. **Unset** means an older duct has no recorded airflow. **Mixed** means insulation varies within the segment or at its inlet.
3. Choose **Selected segment** (default) or **Whole run**. A run follows the path through bends and reducers. A side branch has its own run.
4. All four values start locked. Check a property to unlock it and type a new value. Unchecking it restores the displayed original and excludes it from the edit. For **Whole run**, check a property without changing its value to copy that value across the run. Enter **0** to remove insulation. Applying a thickness replaces local overrides in the chosen scope. Use `DTI` for part of a segment.
5. Click **OK** to apply the checked properties, update connected fittings and labels, and exit `DTR`. **Cancel** discards all changes. Equalising adjacent sizes can remove a reducer.

For example, to give a stepped run 50 mm of insulation in a millimetre drawing, choose **Whole run**, enter **50** for insulation and leave the other boxes clear. Each segment keeps its dimensions and airflow.

On a split, changing main width, main CFM or branch 1 CFM recalculates the opening widths. DTR does not rebalance the sibling's CFM. To refresh an older network, work on a copy, choose `Segment`, retain the dimensions and supply airflow if missing. Check the new clearances and collar positions before saving.

<a id="dta"></a>
### DTA — Adjust one reducer

1. Type `DTA`. Pick the sloping side, a reducer seam or the straight immediately **after** the reducer.
2. Enter an angle of at least **60°** and less than **90°**. The angle is measured from the cross seam to the sloping side. Increasing it makes a longer, gentler transition.
3. Check the downstream clearance. The reducer retains its angle when its connected sizes change. Save the drawing.

For a centred 500 to 300 mm reduction, each side steps in 100 mm. At 60° the length is about 173.2 mm. At 70° it is about 274.7 mm. A height-only change uses the height difference and displays a diagonal within the transition.

**Grip alternative:** Select the outlet seam, activate its middle grip and move it along the duct axis. You can also stretch the outlet end of a sloping side. Shortening stops at 60°. To set the starting angle for future runs, use [DTS](#dts).

<a id="dtd"></a>
### DTD — Fit a dynamic damper

Click **Damper** or type `DTD` and click a straight duct wall at the required position. Choose a code from the table. The first placement imports the embedded dynamic blocks automatically.

| Code | Block | Example drawing order |
| --- | --- | --- |
| `VCD` | Volume Control Damper | Top |
| `FD` | Fire Damper | Second |
| `MD` | Motorized Damper | Third |
| `MFD` | Motorized Fire Damper | Fourth |
| `NRD` | Non-Return Damper | Bottom |

The dynamic block's `Distance1` follows the duct width. The body measures approximately **140.93 mm** along the duct. Handles and actuators can project beyond it. Allow about **341 mm** of clear straight for the body and 100 mm on either side. The tool looks for a nearby clear position if the selected point conflicts with a collar.

| To change an existing damper | What to do |
| --- | --- |
| Change type | Run `DTD`, select the damper and choose another code. |
| Move it | Run `DTD`, select the damper, choose `Move` and pick a new location along the same straight. |
| Reverse it | Select the damper with `DTD` and choose `Flip` to rotate it 180°. |
| Remove it | Select it with `DTD` and choose `Remove`. |
| Fit a new duct width | Run `DTR` on the duct. A change from 600 to 800 mm changes the block span to 800 mm. |

**Place several dampers on a duct, collar run or split branch**

1. Place the first damper on the straight section.
2. Run `DTD` again, select that damper, choose `Next` and pick the new type. Repeat on the last damper to extend the row. To leave more room, select an exposed wall at the desired location instead.
3. Check the layout. The tool aims for **25 mm of clear space between bodies** with `Next` (165.93 mm centre to centre). It keeps 100 mm at ends and fittings. Two bodies need at least 506.86 mm of unobstructed straight. Check projecting actuators separately.
4. If the preferred spot is blocked, the tool looks for a free position on that straight. It can shift existing dampers to fit the row. If the row cannot fit, the previous layout stays in place.

Each damper follows the usable straight as the duct changes. Use [Damper-Examples.dwg](Damper-Examples.dwg) to inspect the five blocks.

<a id="dti"></a>
### DTI — Insulate ducts and fittings

1. Choose **Duct → Draw → Insulation** or type `DTI`.
2. Select a duct wall, fitting or existing insulation outline. For plain CAD linework, use `DTL` first.
3. Press **Enter** for **Network** or choose a scope below.
4. Enter the thickness on **each side** in the duct units shown. Choose **Remove** at the thickness prompt or enter `0`. Use `DTU` to change the input units.

**Remove existing insulation** — Select the duct or insulation, choose **Remove** (`RE`), and choose the scope. For **Portion**, click the two limits. No thickness is needed.

**Refresh an older drawing** — Select any part of the network and choose **Update**. This redraws its outlines while keeping the existing thicknesses and local overrides. Repeat once per separate network. The main duct wall stays continuous. Its insulation outline meets the two sides of each collar and leaves the opening clear. At a reducer, the sloped insulation meets each adjacent straight directly. If a very short straight or abrupt thickness change puts the intersection beyond a fitting, the outline joins the seam endpoints instead. Check the clearance there.

| Scope | What changes |
| --- | --- |
| **Network** (default) | All currently connected runs, collars, branches, elbows and reducers in the selected network. Separate networks stay unchanged. Applying this again replaces local overrides. |
| **Run** | The selected path through bends and size changes. Side branches and split outlets keep their settings. |
| **Branch** | The selected branch from its connection, including downstream subbranches. Pick a branch wall, even if the change starts at its collar. |
| **Collar** | Only the side takeoff fitting at the start of the selected branch. Select the sloped tail or a wall of that branch. |
| **Segment** | One straight and its inlet fitting, including a bend, collar or reducer at the start of that leg. |
| **Portion** | Pick two points in either order along one straight. Duct projects them onto the axis and limits them to the usable straight. Fittings and other portions keep their thickness. Repeat for additional straights. |

**Outdoor to indoor example**

In millimetres, apply **Network** at `25`. Select the straight crossing the exterior wall, choose **Portion**, click the outdoor end and the wall crossing, then enter `50`. A 600 mm duct now measures 700 mm overall outdoors and 650 mm indoors. The duct size label, CFM and damper span stay unchanged. For a room served by a separate branch, choose **Branch** on that outlet instead.

The outlines use `M-DUCT-INSULATION`, which defaults to gray (ACI 8). Updating a network changes the old green layer default (ACI 3) to gray throughout the drawing, preserving other custom layer colours. Keep this layer unlocked during edits. Set the outline colour under **DTS → Modify → Insulation**. Layer Properties controls visibility and the colour of ByLayer outlines. Use `DTI` to change the thickness and the original duct walls for grip edits. Save the DWG to keep the settings.

- Portion limits follow **fractions of the straight length**. After stretching or moving a duct, check the boundary against the room or exterior wall.
- A new side branch takes its initial thickness from its connection point. A new bend or split outlet uses the incoming end thickness. Reapply **Network** to make a newly joined network uniform.
- Insulation around an elbow must be thinner than the 150 mm inside radius. Check tight takeoffs and nearby equipment visually. Duct does not check for clashes with other systems.

<a id="dtf"></a>
### DTF — Reverse collar tails

A new run assumes the equipment is at its starting end. If the duct was drawn from the opposite end, type `DTF` and select a wall on the **host main**. All collar tails on that run reverse together. Repeat to restore their original direction.

Selecting a branch changes the direction for collars hosted on that branch. DTF leaves the airflow values and the drawing order of the run unchanged. Use `DTD` → `Flip` to reverse an individual damper.

<a id="dtl"></a>
### DTL — Link existing duct geometry

Save a copy first. DTL replaces the selected geometry after confirmation. Work on one continuous route at a time.

1. Type `DTL`. Select the two walls of each straight, both arcs of each bend, and both sloping sides of each reducer. You may include matching end seams. Press **Enter** to finish selection.
2. For an already managed network, selecting one wall or fitting includes its complete network and attached branches. Select a component from each network you want to join. Main runs must meet end to end.
3. For plain geometry, enter the height and airflow in the current style. DTL measures widths and taper angles from the plan. Existing managed sizes are retained.
4. Review the recognised parts and replacement count. Choose `Yes` to convert. The default `No` leaves the originals in place.
5. Select a wall with `DTR` to check the connection. Adjacent compatible straight sections can merge. Look for duplicate annotations because independent text stays in the drawing.

**Selection rules**

- Use coplanar `LINE` walls of matching length and alignment, and concentric `ARC` pairs with a 150 mm inner radius. Matching corners must meet within 0.01 mm.
- Use centred reducers of at least 60° measured from the seam. You can link an isolated fitting first, then include it with adjoining straights in another DTL selection.
- For a closed rectangle, pick just the two side walls. Avoid unrelated linework. Existing multi-leg runs should follow the same route direction.
- Blocks, polylines, loops and plain branch junctions cannot be traced as a duct path. Link the main first and use `DT` for new collars. For two separate managed ends that need a new fitting, use [stretch to connect](#grips).

<a id="dts"></a>
### DTS — Duct Style Manager

Choose **Duct → Setup → Settings** or type `DTS`. Each DWG has its own list of styles. The preview shows a sample reducer, the insulation colour and the equivalent of 1,000 CFM. The drawing starts with **Standard** (CFM) plus presets for **L/s**, **m^3/s** and **m^3/h**.

**Start a project in L/s**

1. Select **Metric - L/s**. Click **Set Current** and **Save and Close**. New independent ducts now prompt for L/s.
2. To create a variation, select the style and click **New**. Give the copy a unique name, for example *Supply L/s - Blue*. Choose the settings described below and click **OK**.
3. Select the copy and click **Set Current** for future ducts. Click **Apply to ducts** to save the style list and assign the highlighted style to existing networks. Select a wall, fitting or label on each network, then press **Enter**. Selecting one piece updates that entire connected system.
4. Save the DWG. Reopen `DTS` to change the style later. **Cancel** discards pending dialog changes.

**Edit the current style** with **DTS → Modify**. Change one or more categories, then click **OK**. This saves pending style changes, updates linked ducts in the active space and closes DTS. You do not need to select the ducts. For a different style, **OK** returns to the manager. Use **Save and Close** to commit those edits.

| Category | Settings |
| --- | --- |
| Airflow | Choose the input and label unit, 0–6 decimal places and whether to trim trailing zeros. Small positive flows that round to zero get extra digits. |
| Annotation | Show or hide duct sizes, toggle the airflow line below them and choose automatic or fixed text height. |
| Insulation | Enter an AutoCAD Color Index from 1 to 255 or use **Select color**. Choose 0 for ByLayer or 8 for gray. Use `DTI` for thickness. |
| Fittings | Set the reducer angle from 60° up to, but excluding, 90°. Reducers matching the previous default follow the new angle. Different angles set by `DTA` or grips are preserved. |

**Choose a text height**

In **DTS → Modify → Annotation**, set **Text height** to **Automatic by duct width** to follow the width of each straight. Adjust **Auto scale** from 10% to 500%. Choose **Fixed for all widths** and enter a positive height in the duct units shown beside the field to keep the same size through reducers and resizes. For example, a fixed 65 mm gives both the size and airflow lines a 65 mm model-space text height on 300 mm and 600 mm ducts. Check that both lines fit your narrowest duct. Click **OK** for the current style. Use **Apply to ducts** for networks using another style.

The built-in volumetric units are CFM (ft³/min), L/s, m³/s, m³/h, m³/min, L/min, L/h, ft³/s, ft³/h, US gal/min, Imperial gal/min and mL/s. The unit list, preview, command prompts and drawing labels show cubic powers as m³/s, m³/h and ft³/s. You can type `^3` for a cubic power in a custom symbol. Custom symbols also support superscripts such as ², ⁴ and ⁻¹. To refresh existing labels, run `DTI`, select a network and choose **Update**. Use a text style with the required superscript glyphs. For another volumetric unit choose **Custom** and enter its symbol and the number of litres per second in one unit. For example, use `kL/s` and `1000`. Mass flow and air changes per hour require additional information and are outside this conversion.

**Changing existing ducts**

- **Set Current** affects new work. Choose **Apply to ducts** to convert older networks or switch a network to a different style. Older unstyled networks retain CFM until assigned a style. Joining ducts creates one network with one style.
- Saving changes to a style refreshes networks using it in the active model or paper space. For another space, switch to it and use **Apply to ducts**. If a network is skipped, check for locked layers or missing geometry before reapplying.
- **Rename** keeps the network assignments. **Delete** is disabled for Standard, the current style and any style still used by a network.
- Airflow stays in CFM internally for compatibility. Input and label conversion does not rebalance a branch. A 500 L/s main with a 200 L/s first branch displays 0.5 and 0.2 m³/s after conversion. A 600 mm main still gives a 240 mm branch opening.
- `DT` asks for airflow before you pick a start point. Enter it in the displayed unit. When attaching to an existing duct, the tool converts the value to the host style for display. `DTR` and `DTB` use the selected network's style. Pressing **Enter** retains the unrounded default.

<a id="dtu"></a>
### DTU — Set mixed units for a drawing

Duct sizes default to millimetres. For drawing coordinates, Duct reads `INSUNITS` when it recognises the value and otherwise assumes millimetres. Use `DTU` if the actual drawing scale differs or you want another input unit.

1. Type `DTU` or click **Duct → Setup → Units** to open **Duct Units**.
2. Under **Duct input**, select the units used to enter sizes and insulation thickness. Under **Drawing units**, select the real length represented by one drawing unit. Each dropdown offers millimeters, centimeters, meters, inches and feet.
3. **Use detected** copies the DWG insertion unit to the drawing dropdown. This button is disabled for unitless drawings and unsupported values. In those cases, choose the scale manually using a known distance.
4. Check **Sample output** as you change the dropdowns. It shows a typical duct size, the resulting distance between walls and the 100 mm fitting gap. Use **Help** for a mixed-unit example.
5. Click **OK** and save the DWG. **Cancel** or **Esc** leaves the previous settings in place. These choices belong to Duct and leave CAD's `UNITS` and `INSUNITS` unchanged.

| Duct input | Drawing coordinates | Entered width | Expected wall spacing |
| --- | --- | ---: | ---: |
| MM | MM | 600 | 600 drawing units |
| MM | Meters | 600 | 0.6 drawing units |
| Inches | MM | 24 | 609.6 drawing units |

DTU leaves existing entities and airflow values unchanged. Set airflow units with DTS. Existing networks retain their coordinate scale. Match that scale when connecting to older work. The 150 mm inner radius and 100 mm clearance are physical dimensions converted to drawing units.

<a id="grips"></a>
## Grip editing and automatic connections

Keep the LISP loaded. Fittings update when the edit finishes. Rebuilding replaces entities, so select the rebuilt wall again before the next edit.

| Task | Procedure |
| --- | --- |
| Stretch a free end | Select its cap, click the middle grip, then pick a destination. A wall endpoint grip or crossing `STRETCH` across one end also works. |
| Move a straight | Activate the middle grip of a straight wall and pick its new position. Check the adjacent legs after the redraw. |
| Slide a branch | Move the first branch wall's middle grip along the main. Check the collar and the next bend. |
| Move a network together | Use `MOVE` and select the walls of the whole network. |
| Change width or height | Use `DTR` so both walls and adjoining fittings update consistently. |

### Stretch to connect

Use two separate managed networks at the same elevation. Stretch **one free end** and keep the target stationary. Snap accurately within the 2 mm connection tolerance. An ordinary `MOVE` keeps networks separate.

- **End to end:** Snap to the midpoint of the other duct's start or end cap. Matching straight sizes join directly. A size change produces a reducer, a turn produces an elbow, and a joint requiring both gets 100 mm between them.
- **End to side:** Approach roughly perpendicular and use **Nearest** on a straight main wall. The branch connects squarely with a collar and an equipment-facing tail.
- **Older uncapped straight:** Target the centre of the opening on an isolated linked straight. If necessary, refresh the older duct with `DTR` first.

Make one connection per stretch. A loop within the same network is unsupported. If a join would require reversing an existing combined bend and reducer, try the other free end or redraw the short connecting section.

### Erase, restore and replace a collar branch

1. Run `ERASE` or press **Delete** on a collar line or a wall of the first branch straight. Keep the main wall out of the selection.
2. The tool removes that branch and its downstream fittings and subbranches. Other connected branches remain. Erasing a size note alone leaves the branch in place.
3. To restore the complete branch immediately, press **Ctrl+Z** once. To replace it instead, run `DT` and snap to the same point on the main wall.

### Before issuing a drawing

Review clearances around bends, reducers, collars, dampers and fixed equipment. The tool can shift a collar, extend a short leg or move downstream geometry to fit the connection. Check for clashes with unrelated routes and verify the specified airflows separately.

Avoid scaling or copying managed geometry as a way to create another connected run. Use the wall grips and commands above. Direct edits to text, arcs or accessory graphics can disappear on a rebuild. Recheck dimensions that depend on entity handles.

<a id="troubleshooting"></a>
## Troubleshooting

| Symptom | What to check |
| --- | --- |
| `DT` starts text or shows Unknown command | Try `DUCT`. If it works, check the active PGP alias. If it fails, load `Duct.lsp` in this drawing and verify the startup path. |
| Grips move only a line | Undo the edit. Reload the LISP and check that the layer is on, thawed and unlocked. Use `DTR` to confirm the wall is managed. |
| A wall is reported as unmanaged | Use `DTL` on the complete supported path. A plain line or copied entity may lack a valid network link. |
| DTL finds no continuous run | Check for gaps, unmatched corners, missing inner arcs, differing elevations, unsupported geometry or unrelated lines. Try a shorter complete section. |
| Branch 2 starts independently | Start `DT` with the intended size and CFM. Use **Midpoint** on the unused section of the end seam. Avoid the `Free` option. |
| A reducer angle cannot be applied | Select the reducer or its downstream straight. Confirm that the adjacent sizes differ and the angle is at least 60° and below 90°. |
| DTD cannot find the block or change `Distance1` | Check that Windows allows the temporary file and COM components listed above. Test in a blank drawing to check for an existing block with the same name and different properties. |
| An older drawing reports a missing leg | Save a copy. Start `DT` from the intact main. A successful rebuild can discard disconnected descendants. If the main is missing, use Undo or a backup. |
| A duct measures too large or too small | Check both `DTU` choices against a known distance. Avoid changing drawing units midway through an existing network. |

<a id="support"></a>
## Author and support

**Created by Mohd Kaif Khan (AKA Fake Nyxo)**

For support, email [fakenyxo@gmail.com](mailto:fakenyxo@gmail.com). Include your CAD product and version, the command you used, the dimensions and units, and the steps that reproduce the issue. A screenshot of the geometry and command line is especially helpful.
