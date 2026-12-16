Open [Room & Envelope](index.html) for marked drawings or [Trace AC rooms](../index.html) to prepare room outlines. Keep the Envelop folder beside the main index.html file.

# Room & Envelope

Turn a marked-up floor plan into a room-by-room Excel schedule for HVAC heat-load preparation. Nyxo reads room boundaries, labels, wall and glass dimensions, and partition runs from a clean 2D drawing. It assigns exposed lengths to eight compass directions using the north angle you enter.

**Start here:** Download the ZIP, extract it, and open [index.html](index.html) in a current desktop version of Chrome or Edge. The app runs locally without an installer, account or internet connection. Drawings stay in your browser.

## Try it in one minute

1. On GitHub, choose **Code → Download ZIP**. If someone sent you a ZIP, start with that file.
2. Extract the folder. Double-click **index.html**. If a text editor opens, right-click the file and choose **Open with → Chrome** or **Microsoft Edge**.
3. The built-in example opens automatically. Look for **2 rooms** and **40.00 m²**.
4. Change **North angle** from 0° to 90°. The open office wall moves from N to W and the meeting room wall moves from E to N. Their lengths stay the same.
5. Click **Load example** to reset the settings. Select **Export Excel** and open the downloaded workbook.

Expected results at 0° north with lengths in metres

| Room | Area | Exposed wall | Glass | Partition |
| --- | ---: | ---: | ---: | ---: |
| Open office | 24 m² | 6 m N | 3 m N | 4 m |
| Meeting room | 16 m² | 4 m E | 2 m E | 4 m |

Both rooms share the same 4 m partition. It appears once in each room’s schedule. The physical partition is still 4 m long.

## Files in this repository

| File | Purpose |
| --- | --- |
| [index.html](index.html) | Complete application, including the drawing reader, example and Excel exporter |
| [Entities.xlsx](Entities.xlsx) | Optional spreadsheet input template with the same two example rooms |
| [HVACDXF.lsp](HVACDXF.lsp) | Optional helper for exporting a DXF from Windows AutoCAD |
| [README.md](README.md) | Setup, measurement rules and troubleshooting |

Only the HTML file is required to run the app. Open a downloaded copy on your computer. GitHub’s file preview displays the source code.

## Prepare your AutoCAD drawing

Use a separate copy of your floor plan. Work in **model space**, in plan view, using the world coordinate system and actual drawing scale. Prepare one floor per file.

1. Copy the relevant room boundaries, labels, dimensions and partitions into a clean drawing. Leave out furniture, hatches, grids, title blocks and unrelated annotations.
2. Draw a closed **PLINE** around each room. Use straight segments. Close the polyline with the **Close** option, even if the endpoints already touch.
3. Place one **TEXT** or **MTEXT** room name inside each boundary. Its insertion point must fall inside the room. Use unique names such as Office 01 and Office 02.
4. Use straight polylines or add **linear** or **aligned** dimensions to exposed walls and glass. Snap the two extension origins to the ends of the measured span. Dimension text can sit outside the room.
5. Split dimensions at room boundaries and changes of exposure. For a stepped façade, use one linear dimension only when you want its straight projected span.
6. Trace partitions using linear or aligned dimensions or separate polylines along the relevant room edges. Draw a shared run once.
7. Check the colours below, then save an **ASCII DXF** copy. Keep your original DWG.

### Default colour mapping

ACI means AutoCAD Colour Index. Change the fields in **CAD colours** if your office uses a different convention.

| Object | CAD entity | Default ACI | Colour |
| --- | --- | ---: | --- |
| Room boundary | Closed polyline | 2 | Yellow |
| Exposed wall | DIM or PLINE | 30 | Orange |
| Exposed glass | DIM or PLINE | 4 | Cyan |
| Partition | DIM or PLINE | 6 | Magenta |
| Room name | TEXT or MTEXT | Any | Any |

Use explicit dimension text colours for predictable results. The reader also checks common dimension-style overrides, object colours and layer colours. The rectangle beside each field updates as you type. Hover over it to see the colour values. Enter multiple codes separated by commas to show them side by side. The app accepts RGB values such as #00FFFF. Use a different colour for each category.

In the built-in example, the open office has two north-facing windows. One cyan DIM measures 1.20 m and a cyan PLINE measures 1.80 m. The Schedule sheet reports 3.00 m under Glass N. The 6 m wall remains separate. Each room gets 4 m of shared partition from a magenta DIM and PLINE. Mark each span only once. Exact duplicate segments of the same category are skipped and flagged. Partial overlaps can still double count.

### Starting with a DWG

Open the drawing in AutoCAD and use **Save As** to make an ASCII DXF copy. Renaming the extension does not convert the file. DWG, DWT, DWS and binary DXF files need conversion before import.

Alternatively, in Windows AutoCAD with Visual LISP and ActiveX support, run **APPLOAD**, select **HVACDXF.lsp**, then run **HVACDXF**. Choose a new filename. The helper exports the entire open drawing, so use your cleaned copy. This optional helper has not been tested in a live AutoCAD session. Use **Save As** if the command is unavailable.

## Import and check a project

1. Select **Open drawing / Excel** and choose the DXF. Confirm that your filename replaces the example.
2. Set **Project / floor** to the name you want in the report.
3. Confirm **Drawing units**. Choose mm, cm, m, in or ft. For example, a line measuring 4000 drawing units for a 4 m wall means the drawing uses mm.
4. Select **Lengths** in m or ft. Floor areas are always reported in both m² and ft².
5. Enter **North angle** and check the colour mapping. Use the drawing’s north arrow as your reference.
6. Review the plan, room count, floor area and warnings. Orange marks walls, cyan marks glass and magenta marks partitions.
7. Select **Export Excel**. Check the **Review** and **Measurements** sheets before using the figures for design.

The offset limit defaults to **100 mm**, irrespective of drawing units. It controls how far a measurement can be from a matching boundary. Start with a small value for precisely snapped drawings. Increasing the limit can bring nearby rooms into the search and make a match ambiguous.

## How the measurements work

### North and exposure

Enter the angle **clockwise from drawing up** to project north.

| North arrow points | Enter |
| --- | ---: |
| Up | 0° |
| Right | 90° |
| Down | 180° |
| Left | 270° |

The tool uses the outward-facing side of the room edge. It assigns each exposure to the closest direction among **N, NE, E, SE, S, SW, W and NW**. A face 15° clockwise from north goes to N. A face at 30° goes to NE. Exact halfway angles round clockwise, so 22.5° goes to NE.

Changing north rotates the direction assignments while preserving measured lengths. The app does not read a north-arrow symbol automatically.

### Wall, glass and partition lengths

- **Linear dimensions** use the straight distance along the CAD measurement axis. If the endpoints are offset by 600 mm across a 4000 mm horizontal span, the reported horizontal length is 4.000 m.
- **Aligned dimensions** follow the straight line between their endpoints. Use a linear dimension when you need a horizontal or vertical projection.
- **Glass** is reported separately. A 6 m wall dimension spanning a 3 m window produces 6 m of wall and 3 m of glass. For 3 m of opaque wall, dimension only the opaque runs.
- **Partitions** have no compass direction. Shared runs count in both rooms, so the room totals can exceed the physical length required for a BOQ.
- **Floor area** comes from the closed polyline. Wall and glass values are lengths. Apply heights and construction properties separately for heat-load calculations.

## Excel report

| Worksheet | What to check |
| --- | --- |
| Summary | Room names, areas, total wall and glass lengths, partitions and CAD IDs |
| Schedule | Eight wall columns and eight glass columns grouped by exposure |
| Measurements | Individual measurements, CAD handles, colours, directions and coordinates |
| Review | Included projections, unmatched runs, excluded lengths and label issues |
| Settings | Source, units, north angle, tolerance and colour mapping |

The Summary and Schedule sheets have frozen headings and filter-aware totals. A dash represents zero. The Summary is set up for A4 landscape and the Schedule for A3 landscape. Coordinates use drawing units. For offset linear dimensions, the register shows points projected onto the straight measurement line.

## Optional Excel input

Make a copy of [Entities.xlsx](Entities.xlsx). Replace the example rows on the first worksheet while keeping its header row. Use one row per entity and enter static values.

| Type | Colour | Name | Coordinates | Closed | ID |
| --- | --- | --- | --- | --- | --- |
| PLINE | 2 | | 0,0;6000,0;6000,4000;0,4000 | Yes | R1 |
| TEXT | 7 | Office | 3000,2000 | No | T1 |
| DIM | 30 | | 0,4000;6000,4000 | No | W1 |
| DIM | 4 | | 1500,4000;4500,4000 | No | G1 |
| PLINE | 6 | | 6000,0;6000,4000 | No | P1 |

These coordinates use millimetres. Separate X and Y with a comma and points with a semicolon. Use a decimal point for fractions. A label needs one point and a dimension needs two. For a projected dimension, supply endpoints on the intended measurement axis.

The importer accepts XLSX and XLSM files in this layout. Macros do not run. Save older XLS or XLSB files as XLSX first. The exported report has a different layout and cannot be reopened as an entity template.

## Troubleshooting

| Problem | What to check |
| --- | --- |
| The example is still visible | Select your file and check the filename and any import message. |
| No rooms appear | Check model space, closed polyline flags, room colours and drawing units. |
| A room has the wrong name | Keep exactly one text insertion point inside its boundary. Remove extra notes. |
| A wall or glass length is missing | Check colours, polyline vertices and extension origins. Split measurements at room corners and inspect the CAD ID in Review. |
| Directions are reversed | Check the north arrow. A downward arrow requires 180°. |
| Areas are much too large or small | Verify the units against a known wall length before exporting again. |
| A length appears twice | Look for overlapping dimensions, duplicate markup and shared partitions. |
| Excel reports a repair | Export again from the latest HTML. If it repeats, keep the Excel repair log and the affected workbook for diagnosis. |

Use simple 2D geometry. Curved polylines, holes, self-intersections, overlapping rooms, nested blocks, external references, paper-space objects and unusual dimension overrides may be skipped or give incorrect results. Verify the measurements against the source drawing before using it in an engineering calculation.

## Reporting an issue

Include the browser version, input format, drawing units, north angle, colour mapping and one expected versus actual measurement. If possible, attach a small anonymised example. Remove client names, title blocks and confidential project information before posting publicly.

## Support the project

If Room & Envelope saves you time on your drawings, you can [buy me a coffee](https://buymeacoffee.com/nyxoedits1) to support future improvements.

Select **Support Nyxo** to choose a payment method.

- **UPI · India** — Select ₹50, ₹100, ₹250 or ₹500, or type a custom amount. Scan the QR code with your UPI app, use the payment button on a compatible phone, or copy the UPI ID. Verify **Mohd Kaif Khan** and **nyxo@ptyes** and check the amount before approving. Confirm the result in your payment app. Nyxo HVAC cannot verify transfers.
- **Buy me a coffee** — Open the embedded checkout. If your browser blocks it, choose **Open separately**.

The QR code is generated locally using the bundled JavaScript QR encoder by Kazuhiko Arase from qrcode-terminal. The support panel connects to Buy Me a Coffee only when you select that option. Closing the panel preserves the drawing and settings.
