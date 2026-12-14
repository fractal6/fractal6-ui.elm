# Graphpack canvas

The interactive chart of an organisation (circle packing, or a node-link tree, see
[Layouts](#layouts)), shown on the Overview page (`src/Org/Overview.elm`). It is a
plain-canvas app living outside Elm:

- `assets/js/graphpack_d3.js` — the whole app (`GraphPack` object): layout, rendering, motion, hit-testing.
- `assets/js/ports.js` — the Elm bridge (`*_GRAPHPACK` actions, one `GraphPack` instance per session).
- `src/Ports.elm` — Elm-side senders/subscriptions.

## Data flow

Elm sends a flat node list (`INIT_GRAPHPACK`). `formatGraph` nests it into a tree
(dropping Owner/Member special roles), `computeDepth` adds stats, then
`d3.hierarchy` + `packGraph` compute the layout (`resetGraphPack`). Other actions:
`FOCUS_GRAPHPACK` (zoom to a node), `DRAW_GRAPHPACK` / `REMOVEDRAW_GRAPHPACK`
(re-layout after node changes), `FLUSH_GRAPHPACK` (recolor only, e.g. theme change).

### Sizing

`packGraph`/`packLayout` pack the tree bottom-up with `d3.packSiblings`, then scale it
to fit the canvas. Circles have a minimum size (`minCircleRayon`) so small ones stay
comparable, and sibling order is deterministic — independent of snapshot order and of
renames.

`nodeMetric` (`#canvasMetric` dropdown, top left, kept in `localStorage.graphpack_metric`)
selects what sizes the nodes:

- `children` (default) — roles weigh by depth (`nodeSize`), circles grow with their content.
- `tensions` — accumulated open tensions: a role weighs `tensionRoleWeight` + its
  `n_open_tensions`, a circle adds its own to its children's area (root excluded).

### Layouts

`nodeLayout` (same `#canvasMetric` dropdown, kept in `localStorage.graphpack_layout`)
selects how the hierarchy is laid out:

- `pack` (default) — the circle packing described in this document.
- `tree` — a radial node-link tree (`treeGraph`, `d3.tree`): root at the center, one ring
  per depth, parent-child links (`drawLinks`). The metric is ignored, so its items and the
  reverse toggle are hidden: nodes are sized by type, and a circle grows with the logarithm of
  the number of nodes under it (`treeCircleGrowth`, capped by `treeCircleMax`), as far as the room around it allows (its siblings step aside for it). The rings are ellipses of the canvas
  aspect, so the tree fills the whole canvas (re-laid out when a resize changes that aspect); the most crowded ones
  set the scale, the room left on the others goes to the circles.

Both give every node an `x, y, r`, so the renderer, the fading (see [Rendering](#rendering)),
the motion (switching morphs one layout into the other) and the ports are shared. What
differs in the tree layout (`isTree`):

- Every node is drawn, where the packing only draws around the focused node.
- Zooming fits the box enclosing the zoomed subtree (`node.view`), not the node itself.
- The view also moves like a map: the wheel zooms around the pointer (and captures the page
  scroll over the canvas), grabbing the background or the focused node pans (mouse and pen
  only, touch keeps the page scroll). Any navigation fits the view again, a background click
  at the root included.
- Every node is hittable, as every node is drawn: any node is one click away;
  the focused node and the background lead to the parent. The hover stays on its node
  across the gaps.
- Names are drawn next to the nodes, for every node where one fits (`drawTreeNames`): placed
  greedily by relevance, the focused node first (never above it, where its tooltip sits),
  abbreviated as in the packing when hemmed in, skipped otherwise.
  Long names are cut (`treeNameWidth`) at the whole tree view, less as the view zooms in
  (the short cut stays the fallback where the longer one does not fit). The nodes up to one
  canvas size around it are placed too, last, and drawn once fully in it. During a pan, a
  resizer grip drag, the re-layout following a resize and a focus change that neither moves
  nor zooms the view (a role of the zoomed node: only fading), the names of the last frame at
  rest (`treeNames`) follow their node on the same side instead of being placed again (they
  would blink or switch sides); they are re-placed on release. During a zoom motion, only
  the focused node and the zoomed node's children are named.

A bare root (no circle nor role under it, membership roles aside) stays packed whatever `nodeLayout`, and the
`#canvasMetric` dropdown is hidden: the in-circle action cards need the circle, and without
the selector there would be no way out of the tree.

### Update payload and identity

`DRAW_GRAPHPACK` receives `{ data, focusid, nodeRenames }`: a complete snapshot plus
an **old nameid → new nameid** map (empty for ordinary updates). Moving a role changes
its ID; circle IDs are flat and unchanged, descendants follow parent links. `TreeMenu`
reparents the confirmed move with `hotNodeMove` and carries the map through
`Overview.OnUpdateTree`, which is also the path for additions, archives, restores and
edits. Moves are applied locally only: `hotNodeMove` also shifts `n_open_tensions`
(−1 old parent, +1 new parent) and the token is refreshed only when the move renames
the node (a role), which is the sole rights-impacting change.

## Rendering

Single visible canvas (`#canvasOrga`). The backing store is scaled by
`devicePixelRatio` (`sizeDom`); drawing and hit-testing stay in CSS pixels through the
context transform. Each frame `drawCanvas` clears the canvas and `drawCurrent` paints the
nodes with their own `node.opacity`, parents first. That opacity is animated by
`startMotion`, towards the same target in both layouts:

- 0 — not in `visibleNodes()`. The packing shows the focused node's parent and
  grandparent, its siblings, and its subtree at most 3 levels deep; the tree shows every node.
- 1 — in the zoomed subtree. A focused leaf zooms on its parent, so that parent and the
  leaf's siblings are in it.
- `dimOpacity` — the other visible nodes.

`drawNode` projects pack coordinates through `zoomCtx`; names, hover borders and the
tooltip are drawn on top. The fills being translucent, a border cannot be painted over:
a hover change repaints the frame. Colors come from CSS variables (`computeCircleColorRange`).
Roles linked to a user draw their avatar under the name, and
hovering it opens the user card (see [avatars.md](avatars.md)).

### Node shapes

`nodeShape` (`circle`, `rounded-hexagon`, `squircle`) is a code-level setting, no
selector. Shapes are drawn inscribed in the packed circle
(`nodePath`), so circle packing still drives the layout: `packLayout` grows parents by
`1 / shapeInradius` so children stay inside the flat sides (the squircle bounds them in
its own L4 norm to use its corners), and `computeGeometry` fits the drawn extent
(`shapeExtent`) to the canvas.
Hit-testing stays circular on purpose (comfort margin around flat sides).

### Motion and lifecycle

One cancelable D3 timer eases both layout and viewport; interruptions resume from the
displayed frame and reduced motion applies endpoints immediately. Interaction
(hit-testing, dragging, keyboard, tooltip actions) is paused during motion. Canvas
removal cancels listeners and timers; empty, unusable or different-org snapshots clear
the old data.

The canvas is resizable by dragging the grips around it (`bindResizer`), width being
split between the two Bulma columns. Sizes are not persisted. The `#overview` row is
`Html.Keyed` so Elm drops those JS inline styles when leaving the page.

## Hit-testing

`getNodeUnderPointer` is purely geometric and shared by both layouts: it inverts the
`zoomCtx` transform and returns the deepest drawn node (`opacity > 0`) containing the
point (`nodeContains`). `getAvatarUnderPointer` is shared the same way: the role whose
avatar disc (`node.ctx.avatar`, set only when drawn in the last frame) contains the point.

Do not replace this with hidden-canvas pixel picking (`getImageData`): browsers with
fingerprinting protection (Brave, Firefox `resistFingerprinting`) add noise to canvas
readbacks, which silently breaks color-keyed lookups.

## Interaction

Pointer handlers registered in `init` (`pointer*` events so mouse, touch and pen share
one path) resolve the node under the pointer and notify Elm through the
`node*FromJs` ports: navigate, hover tooltip, focus, tooltip actions, context menu.

The tooltip (`#nodeTooltip`) is an Elm-rendered element positioned by JS; switching
node keeps it visible and re-places it after Elm renders the options. `isFrozen` locks
the target while the tooltip's `ActionPanel` menu is open — the menu renders inside the
trigger's `#domid` (`Overview.viewActionPanel`), so picking an item is not an outside
click, and the lock is released only by `ActionPanel.OnClose` (`CLEAR_CONTEXT_MENU`).

Onboarding action cards (new tension, project, circle, role) advertise what can be done
in the focused node, in two mutually exclusive places:

- `#canvasCards` — on a fresh orga (root circle with nothing packed inside,
  `Graph.isFreshOrga`), the cards occupy its quarters. `placeCanvasCards` sizes the 2x2
  box to the circle and hides it during zoom or when too small.
- `#welcomeCards` — above the canvas otherwise, toggled by the grid icon in
  `#canvasButtons`.

Both target the focused node; the project card goes to `/p/{nameid}?new=1`, which
`Org.Projects` reads to open the create form. See the shared
[ActionCard component](action-cards.md).

The canvas is focusable (`tabindex=0`) and `canvasKeyDownEvent` navigates: ←/→ cycle
siblings, ↓/Enter dive into the first child, ↑/Esc/Backspace go to the parent, Home goes
to the root. Modifier combos are left to the browser.

## Drag-and-drop move

Dragging a node onto another circle moves it there. Navigation fires on `mouseup` so a
press can become a drag; the drop sends `nodeDraggedFromJs [source, target]`.
`getDropTarget` rejects roles, the current parent and the dragged node's own subtree.

Elm side (`Org/Overview.elm`, `NodeDragged`): gated by `getNodeRights`, then
`ActionPanel.OnMoveTo domid node target` opens `MoveTension` with the target
pre-selected. `domid` must name a rendered panel, as `ActionPanel.view` only renders the
move modal for its own `domid`.

`ActionPanel.openMoveOf` builds the modal input from the tree node, no tension head fetch.

## Tests

- `tests/Js/graphpackHitTest.test.js` — geometric hit-testing of drawn nodes (depth caps, sibling stop level, role factors, transform inversion, tree layout, drop targets), avatar disc and redraw coalescing.
- `tests/Js/graphpackPorts.test.js` — the real canvas renderer with controlled D3 timers: packing, fading, tree layout (rings, wheel zoom, pan), focus/move mapping, motion, tooltip, resize, cleanup, cards placement, avatar hit test.
- `tests/Elm/GraphTest.elm` — subtree discovery, atomic moves, rename payloads, counter shift, `nid2eid`/`nodeIdCodec` roundtrip, drag-modal activation, tooltip menu nesting.
- `tests/Elm/ShapesTest.elm` — quarter-disc path geometry.
