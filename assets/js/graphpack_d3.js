/*
 * Fractale - Self-organisation for humans.
 * Copyright (C) 2026 Fractale Co
 *
 * This file is part of Fractale.
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as
 * published by the Free Software Foundation, either version 3 of the
 * License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Affero General Public License for more details.
 *
 * You should have received a copy of the GNU Affero General Public License
 * along with Fractale.  If not, see <http://www.gnu.org/licenses/>.
 */

import { timer } from 'd3-timer'
import { interpolateZoom } from 'd3-interpolate'
import { easePolyInOut } from 'd3-ease'
import { hierarchy, packSiblings, tree } from 'd3-hierarchy'
//import { scaleOrdinal } from 'd3-scale'
import { shadeColor, ptInTriangle } from './custom.js'
import { showUserCard, hideUserCard, identicon } from './avatars'


/*
 *
 * Graph Packing for Fractale Organisation
 *
 */

const d3 = Object.assign(
    {},
    {
        timer,
        interpolateZoom,
        easePolyInOut,
        hierarchy, packSiblings, tree
        //scaleOrdinal,
    },
)

const NodeType = {
    Circle: "Circle",
    Role: "Role",
}

const RoleType = {
    Owner: "Owner",
    Member: "Member",
    Guest: "Guest",
    Bot: "Bot",
    Retired: "Retired",
    Pending: "Pending",
    Coordinator: "Coordinator",
    Peer: "Peer",
}

const NodeVisibility = {
    Public: "Public",
    Private: "Private",
    Secret: "Secret",
}

// Flat list of nodes (unordered) to nested tree structure
// from: https://stackoverflow.com/questions/18017869/build-tree-array-from-flat-array-in-javascript/40732240#40732240
const formatGraph = dataset => {
    var dataTree = [];
    var dataDict = Object.create(null);

    dataset.forEach((aData, i) => {
        dataDict[aData.nameid] = {
            ...aData,
            children: [],
            depth: 0
        }
    });

    dataset.forEach(aData => {
        // Filter Speciale Role nodes
        if (aData.role_type == RoleType.Member || aData.role_type == RoleType.Owner) {
            delete dataDict[aData.nameid]
            return
        }

        // Filter hidden node
        //if (!aData.parent && aData.nameid.split("#").length > 1) {
        //    delete dataDict[aData.nameid]
        //    return
        //}

        if (aData.parent) {
            // Hidden parent: detach only the graph copy, keeping the snapshot intact for rebuilds.
            if (!dataDict[aData.parent.nameid]) {
                dataDict[aData.nameid].parent = null;
                dataTree.push(dataDict[aData.nameid])
            } else {
                dataDict[aData.parent.nameid].children.push(dataDict[aData.nameid])
            }
        } else {
            dataTree.push(dataDict[aData.nameid])
        }

    })
    return dataTree
}

// Recursively set node.depth on the tree (root at 0) and return the tree height.
const computeDepth = (obj, depth = 0) => {
    obj.depth = depth;
    return (obj.children || []).reduce((m, c) => Math.max(m, computeDepth(c, depth + 1)), depth + 1)
}

export const GraphPack = {

    // Background Colors
    //backgroundColor: "#f1fdff",
    //backgroundColor: "#f0fff0",
    //--
    backgroundColor: "#edfcff",
    //--
    //backgroundColor: "#3e4957",

    // Graph Colors
    //colorCircleRange: ['#d9d9d9','#838383','#4c4c4c','#1c1c1c', '#000000'],
    //colorCircleRange: ['#bfbfbf','#838383','#4c4c4c','#1c1c1c', '#000000'],
    // @obsolete: Color computed in computeCircleColorRange()
    colorCircleRange: [],
    roleColors: {}, // role type -> fill color, set by computeCircleColorRange
    // Custom role colors (ColorPicker palette) retuned per theme:
    // light: too light to see on the light circles, dark: too flashy or too close to the circle titles.
    paletteTones: {
        light: {
            "#DDDDDD": "#cad0d8",
            "#AAAAAA": "#9ca2a9",
            "#7FDBFF": "#6dd1f8",
            "#FFDC00": "#f7d000",
        },
        dark: {
            "#DDDDDD": "#969da7",
            "#AAAAAA": "#71757d",
            "#7FDBFF": "#5fb7da",
            "#39CCCC": "#32b3b3",
            "#2ECC40": "#2bb43b",
            "#01FF70": "#10d163",
            "#FFDC00": "#d9b700",
            "#FF851B": "#e77a1b",
            "#FF4136": "#e93e34",
            "#F012BE": "#d414a7",
        },
    },
    userEmoticonBg: "#eeeeff", // behind the identicon of a role's user (--user-emoticon-bg)
    nameColor: "#474747", // node names (--gp-name-color)
    focusCircleColor: "#4a79ac", // blue>"#368ed3"
    focusCircleWidth: 4, // warning, can break stroke with canvas drawing.
    hoverCircleColor: "#555", //  grey-black>"#3f3f3f"
    hoverCircleWidth: 2, // border of the hovered node, in px

    // Html element ID
    canvasParentId: "canvasParent",
    canvasId: "canvasOrga",

    // Geometry
    minWidth: 300, // canvas minimum size, in px
    minHeight: 444,
    width: null, // canvas size, in CSS px (computeGeometry)
    height: null,
    mobileSize: null, // the window is narrower than 768px
    // Nodes/Circles geometry
    centerX: null, // canvas center, in px
    centerY: null,
    rayon: null, // radius of the whole graph fitted to the canvas, in px
    zoomCtx: null, // {centerX, centerY, scale}: graph point shown at the canvas center, px per graph unit (setViewport)
    circlesPadding: 4, // gap between packed nodes, in px at the root zoom
    circleDamping: 0.7, // big circles grow as r^damping beyond their minimum size (1 = no damping)
    nodeMetric: localStorage.getItem("graphpack_metric") || "children", // what sizes the nodes: children | tensions (#canvasMetric selector)
    tensionRoleWeight: 1, // tensions metric: weight of a role without tension, in tensions (keeps it visible)
    nodeShape: "circle", // circle | rounded-hexagon | squircle (drawn inside the packed circle)
    // Inradius of each shape relative to its circle: parents grow by the inverse so children stay inside.
    // (squircle: its bezier dips 0.6% inside the true superellipse)
    shapeInradius: { "rounded-hexagon": Math.cos(Math.PI / 6), squircle: 0.994 * 2 ** -0.25 },
    // Drawn half-extent [x, y] of each shape relative to its circle, to fit the canvas.
    shapeExtent: { "rounded-hexagon": [0.97, Math.cos(Math.PI / 6)], squircle: [2 ** -0.25, 2 ** -0.25] },
    siblingsRotation: Math.PI / 8, // rotate packed siblings so equal circles (and their titles) don't line up horizontally
    nodeLayout: localStorage.getItem("graphpack_layout") || "pack", // pack (circle packing) | tree (radial node-link tree), #canvasMetric selector
    isTree: false, // the tree layout is the displayed one (a bare root stays packed, see resetGraphPack)
    hasContent: false, // the root holds a circle or a role, memberships aside: there is something to lay out, hence a selector
    // Tree layout: nodes are sized by type (the metric is ignored), in units of a childless circle radius;
    // the circles grow with their content where there is room (treeGraph).
    treeUnit: 0, // that unit in graph coordinates, set by treeGraph
    treeAspect: null, // canvas width / height the tree is laid out for, set by treeGraph
    treeCircleGrowth: 0.5, // radius a circle gains, in that unit, each time its number of nodes is multiplied by e (0: no growth)
    treeCircleMax: 2.5, // radius a circle never grows beyond, in that unit (Infinity: no cap)
    treeRoleRayon: 0.75, // radius of a role
    treeGap: 0.6, // minimum gap between two nodes
    treeZoomFactor: 2.15, // viewport diameter relative to the radius enclosing the zoomed subtree (leaves room for the names)
    treeWheelSpeed: 0.002, // wheel zoom: viewport scale factor exponent per wheel pixel
    treeZoomMax: 4, // wheel zoom in stops when a childless circle fills 1/treeZoomMax of the canvas, zoom out at twice the whole tree view
    treeLinkWidth: 1.5, // px
    fontsizeTree: 15, // names, in px
    treeNameWidth: 120, // names are cut beyond that at the whole tree view, further as the view zooms in
    treeNameMinRayon: 6, // roles smaller than that on screen are not named, but the zoomed node's children
    treeNameWidths: new Map(), // text -> width in the names font, measured once (emptied when the web fonts load)
    treeNames: [], // {nameid, text, ux, uy}: the names placed in the last frame at rest, and their side (drawTreeNames)
    relayoutKeepsNames: false, // the next layout motion keeps those names (re-layout after a resize)
    minCardsSide: 220, // below that, the in-circle action cards are not shown
    fontsizeCircle_start: 22, // circle names in the packing (bold), in px
    fontsizeRole_start: 19, // role names in the packing, in px
    fontstyleCircle: "Quicksand, Roboto, Ubuntu, Oxygen, sans-serif, fractaleicon", // defaultFontFace (_fonts.scss)

    // Graph fx settings
    motionDuration: 400, // zoom and layout transitions, in ms
    dimOpacity: 0.4, // nodes drawn outside the zoomed subtree
    // Packing: viewport diameter relative to the zoomed node radius (2: it fills the canvas), see getZoomFactor
    zoomFactorRoot: 2.02, // also the circles with 10 children or more
    zoomFactorCircle: 2.02,
    zoomFactorRole: 6,
    zoomFactorGuest: 6,
    // Drawn radius of a role relative to its packed circle, by role type (nodeRayon)
    rayonFactorRole: 0.95,
    // Roles are drawn as rounded diamonds, corners on the packed circle: corner radius relative to it (0: sharp, 1: circle)
    roleCorner: 0.33,
    // Role content is laid out within the diamond inradius (half-side), from (h - c)√2 + c = r
    get roleInradius() { return (1 + this.roleCorner * (Math.SQRT2 - 1)) / Math.SQRT2 },
    rayonFactorGuest: 0.75,
    rayonFactorBot: 1,
    guestSizeDivider: 1, // packing weight of a guest role is divided by that (nodeSizeBottomUp only)
    // y-axis offset for the top node
    nodeOffsetY: 0,

    // State
    rootNode: null, // The root node of the graph
    focusedNode: null, // The node that has the active focus
    zoomedNode: null, // The node that has is centered
    hoveredNode: null, // The node that is curently hoovered
    hoverGroup: null, // Several nodes highlighted at once (tree menu roles line)
    isFrozen: false, // Hover/tooltip locked on its node while its ActionPanel menu (or a modal from it) is open
    handlers: [], // [element, event, handler] listeners bound by init, removed by dispose

    // Dragging (move a node by drag-and-drop)
    dragThreshold: 5, // px before a mousedown becomes a drag
    pressed: false, // left button pressed on the canvas
    dragCandidate: null, // {node, x, y} node pressed on, dragged once armed
    dragTarget: null, // circle under the dragged node, when it is a valid drop
    isDragging: false, // the press moved past the threshold
    pan: null, // tree layout: {x, y, vp, moved} background pressed on, the view follows the pointer once moved

    // One motion owns both layout and viewport; node geometry is always the displayed frame.
    ease: d3.easePolyInOut.exponent(3),
    isZooming: false, // a motion is running: input is ignored
    motion: null, // {tracks, drawNodes, changingRadii, interpolate, vp} of the running motion (startMotion)
    motionTimer: null,
    viewport: null, // [x, y, diameter] of the graph area shown in the canvas, in graph coordinates
    exitingNodes: [], // nodes removed by the last update, shrinking out during the motion
    initTimer: null, // debounces DRAW_GRAPHPACK snapshots (ports.js)
    tooltipFrame: null, // pending frame placing the tooltip once Elm has rendered it
    buttonsTimer: null, // debounces DRAW_BUTTONS_GRAPHPACK (ports.js)

    // Avatars (first links of the roles whose names are drawn)
    fileServerUrl: typeof FILE_SERVER_URL !== "undefined" ? FILE_SERVER_URL : "",
    avatarImages: {}, // file id -> {img, ok, mips}
    avatarFrame: null, // pending redraw once avatar images load, coalesced (scheduleAvatarRedraw)
    avatarHovered: null, // username whose avatar disc is under the pointer
    // The avatar disc follows the role size, between:
    avatarMinRayon: 12, // kept on smaller roles, where it takes over the diamond
    avatarMaxRayon: 33, // cap on large roles (a focused one)
    avatarRatio: 0.45, // disc radius relative to the diamond inradius, between those bounds (up to ~0.5: the name line)
    observer: null, // disposes the instance when Elm removes the canvas from the DOM

    // Resizing
    resizeTimer: null,
    delta: 200, // debounce of the window resize, in ms
    userHeight: null, // canvas height set by the user with the resizer grip
    userColWidth: null, // canvas column width set by the user with the resizer grip
    isResizing: false, // a resizer grip is being dragged

    // Html Elements
    $nextToChart: null,
    $canvas: null,
    $canvasButtons: null,
    $canvasMetric: null,
    $tooltip: null,
    // Canvas ctx
    ctx2d: null,

    // Dat3
    gPack: null, // Receive D3 data structure
    gStats: null, // Receive graph global statistics
    nodes: null,  // List of D3 nodes
    nodesDict: null, // Nodes mapping
    app: null, // elm app
    uctx: null, // from localstorage

    /****************************************************/
    /*      Methods                                     */
    /****************************************************/

    //
    // Canvas drawing methods
    //

    //Clear canvas
    clearCanvas(ctx2d) {
        //var backgoundGrd = ctx2d.createLinearGradient(0, 0, this.width, 0);
        //backgoundGrd.addColorStop(0, this.colorDarker1);
        //backgoundGrd.addColorStop(1, this.colorDarker2);
        // fillRect: do not use rect()+fill(), it would accumulate subpaths on the persistent context.
        ctx2d.fillStyle = this.backgroundColor;
        ctx2d.fillRect(0, 0, this.width, this.height);
    },

    drawButtons() {
        var r = this.$canvas.getBoundingClientRect();
        var p = this.$canvasParent.getBoundingClientRect();
        var offsetLeft = r.left - p.left;
        var offsetTop = r.top - p.top;

        // Draw canvas buttons
        var buttonMargin = 13;
        this.$canvasButtons.style.height = this.height - 20 + "px";
        this.$canvasButtons.style.left = offsetLeft + r.width - this.$canvasButtons.offsetWidth - buttonMargin + "px";
        this.$canvasButtons.style.top = offsetTop + buttonMargin + "px";
        this.$canvasButtons.classList.remove("is-invisible");
        // Layout and size metric selector, top left
        this.$canvasMetric.dataset.metric = this.nodeMetric;
        this.$canvasMetric.style.left = offsetLeft + buttonMargin + "px";
        this.$canvasMetric.style.top = offsetTop + buttonMargin + "px";
        this.showCanvasMetric();

        this.placeCanvasCards();

        // The tooltip stays hidden until its current node has been positioned.
    },

    // The selector shows once placed with the buttons, except on a bare root: nothing to select.
    showCanvasMetric() {
        var hidden = !this.hasContent || this.$canvasButtons.classList.contains("is-invisible");
        this.$canvasMetric.classList.toggle("is-invisible", hidden);
        // The displayed layout, not the preference: it also drives the reverse toggle (_canvas.scss)
        this.$canvasMetric.dataset.layout = this.isTree ? "tree" : "pack";
    },

    // Fit the action cards box (Elm, empty focused circle only) on the focused circle; the cards draw themselves
    placeCanvasCards() {
        var $cards = document.getElementById('canvasCards');
        if (!$cards) return
        var node = this.focusedNode;
        if (!node || this.isZooming || !this.$canvas) return this.clearCanvasCards()
        this.addNodeCtx(node);
        // The cards form a disc: keep it inside the drawn shape (its inscribed circle)
        var side = 2 * node.ctx.rayon * (this.shapeInradius[this.nodeShape] || 1);
        if (side < this.minCardsSide) return this.clearCanvasCards()
        var r = this.$canvas.getBoundingClientRect();
        var p = this.$canvasParent.getBoundingClientRect();
        $cards.style.width = $cards.style.height = side + "px";
        $cards.style.left = (node.ctx.centerX + (r.left - p.left) - side / 2) + "px";
        $cards.style.top = (node.ctx.centerY + (r.top - p.top) - side / 2) + "px";
        $cards.classList.remove("is-invisible");
    },

    clearCanvasCards() {
        var $cards = document.getElementById('canvasCards');
        if ($cards) $cards.classList.add("is-invisible");
    },

    // Size the canvas
    computeGeometry() {
        this.computedWidth = this.$canvasParent.offsetWidth; //var computedWidth = parseInt(window.getComputedStyle($canvasParent).width, 10);
        this.computedHeight = this.userHeight || (window.innerHeight) / 2;

        // Canvas settings
        this.width = Math.max(this.computedWidth - 4, this.minWidth);
        this.height = Math.max(this.computedHeight, this.minHeight); //(computedHeight > computedWidth ?  computedWidth: computedHeight );
        this.mobileSize = (window.innerWidth < 768 ? true : false);
        // On mobile the packing is bounded by the width: taller than wide is wasted space
        if (this.mobileSize && !this.userHeight) this.height = Math.min(this.height, this.width);

        // Fit the drawn shape, not its packed circle (flat sides leave margins).
        var [ex, ey] = this.shapeExtent[this.nodeShape] || [1, 1];
        this.rayon = (Math.min(this.width * 0.97 / ex, this.height * 0.97 / ey)) / 2;
        this.centerX = this.width / 2;
        this.centerY = this.height / 2;
        if (this.viewport) this.setViewport(this.viewport);
        else this.zoomCtx = { centerX: this.centerX, centerY: this.centerY, scale: 1 };
    },

    // Resize Html Elements created here
    sizeDom() {
        // Size Canvas -- backing store in device pixels, drawing done in CSS pixels via the DPR transform
        var dpr = window.devicePixelRatio || 1;
        this.$canvas.width = Math.round(this.width * dpr);
        this.$canvas.height = Math.round(this.height * dpr);
        this.$canvas.style.width = this.width + "px";
        this.$canvas.style.height = this.height + "px";
        // Setting width/height resets the context state, so re-apply the transform
        this.$canvas.getContext("2d").setTransform(dpr, 0, 0, dpr, 0, 0);

        // Size Element next to the canvas
        this.$nextToChart.style.minHeight = 1.5 * this.height + "px";
    },

    //The draw function of the canvas that gets called on each frame
    drawCanvas() {
        if (!this.graph) return

        this.clearCanvas(this.ctx2d);

        //Select our dummy nodes and draw the data to canvas.
        this.drawCurrent()
    },

    // Every node is drawn with its own opacity (startMotion), in both layouts.
    drawCurrent() {
        // Radius ordering keeps travelling children and exits above overlapping parents.
        var motion = this.motion;
        if (motion?.changingRadii) motion.drawNodes.sort((a, b) => b.r - a.r || a.depth - b.depth);
        if (this.isTree) this.drawLinks();
        // At rest the nodes are breadth-first: nested circles paint over their parent.
        for (var n of motion ? motion.drawNodes : this.nodes) {
            if (n.opacity <= 0 || n.r <= 0) continue
            this.ctx2d.globalAlpha = n.opacity;
            this.drawNode(n);
            // Outline (drawNode's path, drawLinks' stroke): the lightest circles would melt into the background.
            if (this.isTree && n.data.type_ === NodeType.Circle) this.ctx2d.stroke();
        }
        this.ctx2d.globalAlpha = 1;
        this.drawFocusBorder(this.focusedNode);
        this.drawNodeNames(this.zoomedNode);
    },

    drawFocusBorder(b) {
        this.addNodeCtx(b);
        if (b.ctx.rayon <= 0) return
        var ctx = this.ctx2d;
        ctx.globalAlpha = b.opacity ?? 1;
        var w = this.focusCircleWidth;
        var color = this.focusCircleColor;
        ctx.beginPath();
        this.outlinePath(ctx, b, b.ctx.centerX, b.ctx.centerY, b.ctx.rayon, 0.1 + w * 0.5);
        ctx.lineWidth = w;
        ctx.strokeStyle = color;
        ctx.stroke();
        ctx.globalAlpha = 1;
    },

    // Tree layout: parent-child links, edge to edge so they don't show through the dimmed nodes.
    drawLinks() {
        var ctx = this.ctx2d;
        var edge = n => n.ctx.rayon * (n.data.type_ === NodeType.Role ? this.roleInradius : 1);
        this.nodes.forEach(n => this.addNodeCtx(n));
        ctx.lineWidth = this.treeLinkWidth;
        ctx.strokeStyle = this.hoverCircleColor;
        for (var n of this.nodes) {
            var p = n.parent;
            if (!p) continue
            var dx = n.ctx.centerX - p.ctx.centerX, dy = n.ctx.centerY - p.ctx.centerY, d = Math.hypot(dx, dy);
            var rp = edge(p), rn = edge(n);
            // Still overlapping (morphing from the packing): no link yet
            if (d <= rp + rn) continue
            ctx.globalAlpha = Math.min(n.opacity, p.opacity);
            ctx.beginPath();
            ctx.moveTo(p.ctx.centerX + dx / d * rp, p.ctx.centerY + dy / d * rp);
            ctx.lineTo(n.ctx.centerX - dx / d * rn, n.ctx.centerY - dy / d * rn);
            ctx.stroke();
        }
    },

    // Node outline: the packed circle, or the nodeShape inscribed in it.
    nodePath(ctx, x, y, r) {
        switch (this.nodeShape) {
            case "rounded-hexagon": return this.polygonPath(ctx, x, y, r, 6, r * 0.2)
            case "squircle":
                // Superellipse |x|^4 + |y|^4 = a^4 as 4 cubics, touching the circle on the diagonals.
                var a = r * 2 ** -0.25, k = 0.909 * a;
                ctx.moveTo(x + a, y);
                ctx.bezierCurveTo(x + a, y + k, x + k, y + a, x, y + a);
                ctx.bezierCurveTo(x - k, y + a, x - a, y + k, x - a, y);
                ctx.bezierCurveTo(x - a, y - k, x - k, y - a, x, y - a);
                ctx.bezierCurveTo(x + k, y - a, x + a, y - k, x + a, y);
                return ctx.closePath()
            default: return ctx.arc(x, y, r, 0, 2 * Math.PI, true)
        }
    },

    // Node outline grown by `off`: circles follow nodePath, roles are a rounded diamond (parallel offset).
    outlinePath(ctx, node, x, y, r, off = 0) {
        if (node.data.type_ !== NodeType.Role) return this.nodePath(ctx, x, y, r + off)
        var c = this.roleCorner * r + off, v = (this.roleInradius * r + off) * Math.SQRT2;
        ctx.moveTo(x - v / 2, y - v / 2);
        ctx.arcTo(x, y - v, x + v, y, c);
        ctx.arcTo(x + v, y, x, y + v, c);
        ctx.arcTo(x, y + v, x - v, y, c);
        ctx.arcTo(x - v, y, x, y - v, c);
        ctx.closePath();
    },

    // Flat-top regular n-gon inscribed in the circle, corners rounded with radius `round` (0: sharp).
    polygonPath(ctx, x, y, r, n, round) {
        var p = i => [x + r * Math.cos((2 * (i % n) + 1 - n / 2) * Math.PI / n), y + r * Math.sin((2 * (i % n) + 1 - n / 2) * Math.PI / n)];
        var [x0, y0] = p(0), [x1, y1] = p(n - 1);
        ctx.moveTo((x0 + x1) / 2, (y0 + y1) / 2);
        for (var i = 0; i < n; i++) ctx.arcTo(...p(i), ...p(i + 1), round);
        ctx.closePath();
    },

    drawNode(node) {
        var ctx = this.ctx2d;

        this.addNodeCtx(node);

        // Draw node
        ctx.beginPath();
        ctx.fillStyle = this.getNodeColor(node);
        this.outlinePath(ctx, node, node.ctx.centerX, node.ctx.centerY, node.ctx.rayon);
        ctx.fill();
    },

    drawNodeNames(node) {
        if (this.isTree) return this.drawTreeNames()
        var ctx = this.ctx2d;
        var n;

        if (node.data.children.length > 99) {
            // Do not print names in cercle too many child
            return
        }
        for (var i = 0; i < node.data.children.length; i++) {
            n = node.children[i];
            if (!n.ctx || node.depth !== n.depth - 1) continue
            if (this.motion && (!n.opacity || n.ctx.rayon < 8)) continue
            ctx.globalAlpha = n.opacity;

            // Draw names
            if (n.data.type_ === NodeType.Circle) {
                this.drawCircleName(n)
                // Unnamed roles one level below: avatar only (their siblings' subtrees aren't drawn when a role is focused)
                if (node === this.focusedNode && n.children) {
                    for (var g of n.children) {
                        if (g.ctx && g.data.type_ !== NodeType.Circle && g.data.first_link && !(this.motion && !g.opacity)) {
                            ctx.globalAlpha = g.opacity;
                            this.drawRoleAvatar(g);
                        }
                    }
                }
            } else {
                this.drawRoleName(n)
            }
        }
        ctx.globalAlpha = 1;
    },

    // Tree layout: names go next to the nodes (no room inside), wherever one fits. Greedy, most relevant first
    // (the focused node, the zoomed node's children, then its subtree, circles before roles, shallower first): a name takes
    // the first side of its node, starting away from its parent, where it stays in the canvas and overlaps neither
    // a node nor a name already placed. Failing that it is cut as at the whole tree view (long names are cut less
    // as the view zooms in), then abbreviated as in the packing (a hub is hemmed in by its children; not worth it
    // for the dimmed roles), else skipped. A halo keeps names readable over the links.
    // The nodes around the canvas are named too, after the others and drawn once fully in it: a pan, a resize of the
    // canvas and the re-layout following it keep the names of the last frame at rest (treeNames), on the same side of
    // their node, instead of placing them again on every frame (they would blink or switch sides).
    drawTreeNames() {
        var ctx = this.ctx2d;
        var z = this.zoomedNode, h = this.fontsizeTree, pad = 4, W = this.width, H = this.height;
        var isCircle = n => n.data.type_ === NodeType.Circle;
        var inCanvas = (n, m) => n.ctx.centerX > -m && n.ctx.centerX < W + m && n.ctx.centerY > -m && n.ctx.centerY < H + m;
        var shown = this.nodes.filter(n => n.ctx && n.opacity > 0);

        // Avatars of the linked roles large enough for one
        for (var n of shown) {
            if (isCircle(n) || !n.data.first_link || !inCanvas(n, this.avatarMaxRayon)) continue
            ctx.globalAlpha = n.opacity;
            this.drawRoleAvatar(n);
        }

        ctx.font = h + "px " + this.fontstyleCircle;
        ctx.textAlign = "center";
        ctx.textBaseline = "middle";
        ctx.lineJoin = "round";
        ctx.lineWidth = 4;
        ctx.strokeStyle = this.backgroundColor;
        ctx.fillStyle = this.nameColor;
        var widths = this.treeNameWidths;
        var measure = text => {
            var w = widths.get(text);
            if (w === undefined) widths.set(text, w = ctx.measureText(text).width);
            return w
        };
        // Center of the text on the given side of the node
        var at = (c, ux, uy, w) => [c.centerX + ux * (c.rayon + pad + w / 2), c.centerY + uy * (c.rayon + pad + h / 2)];
        var draw = (n, text, x, y) => {
            ctx.globalAlpha = n.opacity;
            ctx.strokeText(text, x, y);
            ctx.fillText(text, x, y);
        };
        var done = () => {
            ctx.textBaseline = "alphabetic";
            ctx.globalAlpha = 1;
        };

        if (this.pan?.moved || this.isResizing || this.motion?.keepNames) {
            for (var { nameid, text, ux, uy } of this.treeNames) {
                var n = this.nodesDict[nameid];
                if (n?.ctx && n.opacity > 0) draw(n, text, ...at(n.ctx, ux, uy, measure(text)));
            }
            return done()
        }

        // Around the canvas: one canvas size on every side
        var near = shown.filter(n => inCanvas(n, Math.max(W, H)));
        // Far roles are too many to name while small: a name may cover them when it fits nowhere else.
        var nameable = near.filter(n => n.parent === z || isCircle(n) || n.ctx.rayon >= this.treeNameMinRayon);
        // A motion would make the far names blink or switch sides: only the focused node and the zoomed node's
        // children then, which also keeps those frames cheap (the others come back at rest).
        var rank = n => n === this.focusedNode ? -1 : (n.parent === z ? 0 : 4) + (n.opacity < 1 ? 2 : 0) + (isCircle(n) ? 0 : 1)
            + (inCanvas(n, 0) ? 0 : 8);
        var named = nameable
            .filter(n => n === this.focusedNode || n.parent === z || !this.motion)
            .sort((a, b) => rank(a) - rank(b) || a.depth - b.depth);
        var boxes = [], placed = [];
        // Zooming in spreads the nodes: the cut follows, never tighter than at the whole tree view.
        var maxWidth = this.treeNameWidth * Math.max(1, this.rootNode.view.r * this.treeZoomFactor / this.viewport[2]);
        // Draw the text on the first side of the node where it fits, clear of the given nodes, in the canvas
        // (a node around it: drawn only once in it).
        var place = (n, text, sides, blockers) => {
            var w = measure(text), outside = !inCanvas(n, 0);
            for (var [ux, uy] of sides) {
                var [x, y] = at(n.ctx, ux, uy, w);
                var x0 = x - w / 2, x1 = x + w / 2, y0 = y - h / 2, y1 = y + h / 2;
                var fits = x0 >= 0 && y0 >= 0 && x1 <= W && y1 <= H;
                if (!fits && !outside) continue
                if (boxes.some(b => x0 < b.x1 && b.x0 < x1 && y0 < b.y1 && b.y0 < y1)) continue
                // Distance from a node center to the box
                if (blockers.some(m => m !== n && Math.hypot(m.ctx.centerX - Math.max(x0, Math.min(m.ctx.centerX, x1)), m.ctx.centerY - Math.max(y0, Math.min(m.ctx.centerY, y1))) < m.ctx.rayon)) continue
                boxes.push({ x0, x1, y0, y1 });
                placed.push({ nameid: n.data.nameid, text, ux, uy });
                if (fits) draw(n, text, x, y);
                return true
            }
        };
        var cut = (text, width) => {
            if (measure(text) <= width) return text
            while (text.length > 1 && measure(text + "…") > width) text = text.slice(0, -1);
            return text + "…"
        };
        for (var n of named) {
            var full = cut(n.data.name, maxWidth), base = maxWidth === this.treeNameWidth ? full : cut(n.data.name, this.treeNameWidth);
            var c = n.ctx, p = (n.parent || n).ctx;
            var dx = c.centerX - p.centerX, dy = c.centerY - p.centerY;
            var sx = Math.sign(dx) || 1, sy = Math.sign(dy) || 1;
            var sides = Math.abs(dx) > Math.abs(dy) ? [[sx, 0], [0, sy], [0, -sy], [-sx, 0]] : [[0, sy], [sx, 0], [-sx, 0], [0, -sy]];
            // The tooltip sits above the focused node: its name would be hidden there
            if (n === this.focusedNode) sides = sides.filter(([, uy]) => uy >= 0);
            var short = isCircle(n) || n.opacity === 1 ? n.data.name.split(" ").map(s => s.substring(0, 3)).join("·") : full;
            // The name as cut for the zoom, then for the whole tree view, then its abbreviation, each clear of
            // every node before covering the small roles
            [...new Set([full, base, short])].some(text => [near, nameable].some(blockers => place(n, text, sides, blockers)));
        }
        if (!this.motion) this.treeNames = placed;
        done();
    },

    drawCircleName(node) {
        // Draw circle names.
        var ctx2d = this.ctx2d
        var fontSize = this.fontsizeCircle_start;
        var text, textWidth;

        // Name
        text = node.data.name;
        textWidth = ctx2d.measureText(text).width;
        if (textWidth > node.ctx.rayon * 2.5) {
            text = text.split(" ").map(s => s.substring(0, 3)).join("·")
            textWidth = ctx2d.measureText(text).width;
            if (textWidth > node.ctx.rayon * 2.5) {
                text = text.split("·").map(s => s.substring(0, 1)).join("·")
            }
        }

        ctx2d.beginPath();
        ctx2d.font = "bold " + fontSize + "px " + this.fontstyleCircle;
        ctx2d.textAlign = "center";
        if (node.depth <= 1)
            ctx2d.lineWidth = 1;
        else
            ctx2d.lineWidth = 2;
        //ctx2d.strokeStyle = "#5e6d6f";
        ctx2d.fillStyle = this.nameColor;
        if (node.data.visibility !== this.getParent(node).data.visibility) {
            if (node.data.visibility == NodeVisibility.Public) {
                // icon-globe
                text = "\ue960\u2009" + text;
            } else if (node.data.visibility == NodeVisibility.Private) {
                // icon-lock
                text = "\ue930\u2009" + text;
            } else if (node.data.visibility == NodeVisibility.Secret) {
                // icon-key
                text = "\ue95f\u2009" + text;
            }
        }
        //ctx2d.strokeText(text, node.ctx.centerX, node.ctx.centerY - node.ctx.rayon * 0.4);
        ctx2d.fillText(text, node.ctx.centerX, node.ctx.centerY - node.ctx.rayon * 0.4);
        ctx2d.fill();
        //ctx2d.stroke();

        // Set some text around the circle
        //ctx2d.beginPath();
        //ctx2d.font = "12px " + this.fontstyleCircle;
        //var h = ctx2d.measureText('M').width;
        ////ctx2d.shadowColor = "#999"; //ctx2d.shadowBlur = 10; //ctx2d.shadowOffsetX = 1; //ctx2d.shadowOffsetY = 1;
        //ctx2d.fillStyle = "dark";
        //ctx2d.fillText("\ue960", node.ctx.centerX, node.ctx.centerY + node.ctx.rayon - h/3);
        //ctx2d.fill()
    },

    drawRoleName(node) {
        // Draw Role name, type icon and avatar, laid out in the diamond inradius
        var ctx2d = this.ctx2d
        var R = node.ctx.rayon * this.roleInradius;
        var fontSize = this.fontsizeRole_start;
        var text, textWidth, textHeight = ctx2d.measureText('M').width;
        // Small roles: the type icon would overlap the name, so skip it.
        var compact = R * 0.45 < fontSize;
        // The avatar keeps its size: on small roles it pushes the name up, between the upper sides of the diamond.
        var disc = node.data.first_link && this.avatarDisc(node);
        var nameY = disc ? Math.min(0, disc.y - disc.r - node.ctx.centerY - fontSize * 0.2) : 0;
        var maxWidth = nameY < 0 ? Math.min(R * 2, 2 * (R * Math.SQRT2 + nameY - fontSize * 0.7)) : R * 2;

        // Name
        text = node.data.name;
        var textWidth = ctx2d.measureText(text).width;
        if (textWidth + textHeight / 2 > maxWidth) {
            text = text.split(" ").map(s => s.substring(0, 3)).join("·")
            textWidth = ctx2d.measureText(text).width;
            if (textWidth + textHeight / 2 > maxWidth) {
                text = text.split("·").map(s => s.substring(0, 1)).join("·")
                // No room left above the avatar: it stands for the role
                if (nameY < 0 && ctx2d.measureText(text).width + textHeight / 2 > maxWidth) text = "";
            }
        }

        // final
        if (text) {
            // Upper case the first char
            text = text[0].toUpperCase() + text.slice(1);
            ctx2d.beginPath();
            ctx2d.font = fontSize + "px " + this.fontstyleCircle;
            ctx2d.textAlign = "center";
            // Color
            var roleTextColor = this.colorToTextColor(this.getNodeColor(node));
            ctx2d.fillStyle = roleTextColor;
            ctx2d.fillText(text, node.ctx.centerX, node.ctx.centerY + nameY);
            ctx2d.fill();
            // Icon Tips
            ctx2d.fillStyle = roleTextColor;
            if (compact) {
                // no room
            } else if (node.data.role_type == RoleType.Bot) {
                //ctx2d.fillText('🤖', node.ctx.centerX, node.ctx.centerY-node.ctx.rayon*0.5);
                ctx2d.fillText('\ue962', node.ctx.centerX, node.ctx.centerY - R * 0.45);
            } else if (node.data.type_ == NodeType.Role) {
                // Role type icon
                if (node.data.role_type == RoleType.Coordinator) {
                    ctx2d.fillText('\ue963', node.ctx.centerX, node.ctx.centerY - R * 0.45);
                } else if (node.data.role_type == RoleType.Owner) {
                    ctx2d.fillText('\ue964', node.ctx.centerX, node.ctx.centerY - R * 0.45);
                } else {
                    ctx2d.fillText('\uf06c', node.ctx.centerX, node.ctx.centerY - R * 0.45);
                }
            }
            ctx2d.fill();
        }
        if (disc) this.drawRoleAvatar(node, disc);
    },

    // Disc of a role's avatar, never smaller than avatarMinRayon: in the lower part of the diamond while it fits between
    // its sides, then moving up to its center, where it ends up overflowing. null once wider than the role's packed circle.
    avatarDisc(node) {
        var R = node.ctx.rayon * this.roleInradius;
        var r = Math.max(this.avatarMinRayon, Math.min(R * this.avatarRatio, this.avatarMaxRayon));
        if (r > node.ctx.rayon) return null
        return { x: node.ctx.centerX, y: node.ctx.centerY + Math.min(R * 0.5, Math.max(0, (R - r) * Math.SQRT2)), r }
    },

    // Round avatar of the role's first link. Keeps its disc on node.ctx.avatar for the user card hit test.
    drawRoleAvatar(node, disc = this.avatarDisc(node)) {
        if (!disc) return
        var { x, y, r } = disc;
        var fl = node.data.first_link;
        var av = fl.avatar?.id ? this.avatarImage(fl.avatar.id) : null;
        var ctx2d = this.ctx2d;
        ctx2d.save();
        ctx2d.beginPath();
        ctx2d.arc(x, y, r, 0, 2 * Math.PI, true);
        ctx2d.clip();
        if (av?.ok) {
            // Smallest copy at least the disc size in device pixels (the original when larger than all)
            var px = 2 * r * (window.devicePixelRatio || 1);
            ctx2d.imageSmoothingQuality = "high"; // sharper in Chrome/Safari, ignored by Firefox
            ctx2d.drawImage(av.mips.findLast(m => m.width >= px) || av.mips[0], x - r, y - r, 2 * r, 2 * r);
        } else {
            // Identicon (also while the image loads or when it fails), sized like the HTML ones (~0.95r)
            var ic = identicon(fl.username);
            var c = r * 0.95 / 5;
            ctx2d.fillStyle = this.userEmoticonBg;
            ctx2d.fillRect(x - r, y - r, 2 * r, 2 * r);
            ctx2d.fillStyle = ic.color;
            for (var [cx, cy] of ic.cells) ctx2d.fillRect(x - 2.5 * c + cx * c, y - 2.5 * c + cy * c, c, c);
        }
        ctx2d.restore();
        node.ctx.avatar = disc;
    },

    // One Image per file id, kept for the session (the browser cache does the rest).
    // No crossOrigin: the canvas gets tainted, harmless since pixels are never read back.
    avatarImage(id) {
        var av = this.avatarImages[id];
        if (!av) {
            av = this.avatarImages[id] = { img: new Image(), ok: false };
            av.img.onload = () => {
                // Half-size copies down to 16px: drawImage gets grainy beyond a 2x downscale.
                av.mips = [av.img];
                for (var w = av.img.naturalWidth >> 1; w >= 16; w >>= 1) {
                    var c = document.createElement("canvas");
                    c.width = c.height = w;
                    var g = c.getContext("2d");
                    if (!g) break
                    g.drawImage(av.mips[av.mips.length - 1], 0, 0, w, w);
                    av.mips.push(c);
                }
                av.ok = true;
                this.scheduleAvatarRedraw();
            };
            av.img.src = this.fileServerUrl + "/file/" + id;
        }
        return av
    },

    // Coalesce decoded avatars into one redraw; motion frames redraw anyway.
    // Skipped while drag/group-hover overlays are shown, a plain redraw would erase them.
    scheduleAvatarRedraw() {
        if (this.avatarFrame !== null) return
        this.avatarFrame = requestAnimationFrame(() => {
            this.avatarFrame = null;
            if (!this.isActive() || !this.graph || this.motion || this.isDragging || this.hoverGroup) return
            var hovered = this.hoveredNode;
            this.drawCanvas();
            this.hoveredNode = null;
            if (hovered) this.drawNodeHover(hovered, false);
        });
    },

    // Role whose avatar disc, drawn in the last frame, is under the pointer (ctx.avatar is set only by drawRoleAvatar, on a ctx rebuilt at each draw).
    getAvatarUnderPointer(p) {
        var z = this.zoomedNode;
        if (!z?.children || this.motion) return null
        var onDisc = m => {
            var a = m.ctx?.avatar;
            return a && (p.mouseX - a.x) ** 2 + (p.mouseY - a.y) ** 2 <= a.r ** 2
        };
        return this.nodes.find(onDisc) || null
    },

    // On the avatar disc the user card wins over the node tooltip. Returns true while on a disc.
    hoverAvatar(p) {
        var n = this.getAvatarUnderPointer(p);
        var username = n?.data.first_link.username || null;
        if (username === this.avatarHovered) return !!username
        if (username) {
            var a = n.ctx.avatar;
            var c = this.$canvas.getBoundingClientRect();
            this.clearNodeTooltip();
            showUserCard(username, { left: c.left + a.x - a.r, top: c.top + a.y - a.r, right: c.left + a.x + a.r, bottom: c.top + a.y + a.r });
        } else {
            hideUserCard();
            if (this.hoveredNode) this.drawNodeTooltip(this.hoveredNode);
        }
        this.avatarHovered = username;
        return !!username
    },

    // Draw node border + eventually tooltip
    drawNodeHover(node, doDrawTooltip) {
        if (this.hoverGroup) this.drawGroupHover(null);
        if (this.isFrozen) node = this.hoveredNode;
        if (this.isZooming || !node) return
        if (!node.ctx) {
            // Wait for the canvas to render before drawing border.
            // If not, focus border won be draw if another circle in hover before rendering.
            return false
        }

        // Clear Border
        var clearBorder = this.hoveredNode && (this.hoveredNode != this.focusedNode);
        if (clearBorder) this.clearNodeHover();

        // Draw Border (on hoover)
        if (node != this.hoveredNode && node != this.focusedNode) {
            var ctx2d = this.ctx2d;

            var color, w;
            if (node == this.focusedNode) {
                color = this.focusCircleColor;
                w = this.focusCircleWidth;
            } else {
                color = this.hoverCircleColor;
                w = this.hoverCircleWidth;
            }

            // Draw Circle border
            ctx2d.beginPath();
            ctx2d.lineWidth = w;
            ctx2d.strokeStyle = color;
            this.outlinePath(ctx2d, node, node.ctx.centerX, node.ctx.centerY, node.ctx.rayon, 0.1 + w / 2);
            ctx2d.stroke();
            // Canvas has no z-index: redraw names clipped to the (opaque) border ring,
            // so titles stay on top without double-drawing (and bolding) them elsewhere.
            ctx2d.save();
            ctx2d.beginPath();
            this.outlinePath(ctx2d, node, node.ctx.centerX, node.ctx.centerY, node.ctx.rayon, 0.1 + w);
            this.outlinePath(ctx2d, node, node.ctx.centerX, node.ctx.centerY, node.ctx.rayon, 0.1);
            ctx2d.clip("evenodd");
            this.drawNodeNames(this.zoomedNode);
            ctx2d.restore();
        }

        // Draw tooltip
        if (doDrawTooltip) {
            this.drawNodeTooltip(node);
        }

        // Update global context
        this.hoveredNode = node; //@debug: use globCtx
        return
    },

    // Draw a border around several nodes at once (roles collapsed behind a tree menu line).
    drawGroupHover(nodes) {
        if (this.isZooming) return
        this.hoveredNode = null;
        this.hoverGroup = (nodes && nodes.length) ? nodes : null;
        this.drawCanvas();
        if (!this.hoverGroup) return
        var ctx2d = this.ctx2d;
        var w = this.hoverCircleWidth;
        ctx2d.lineWidth = w;
        ctx2d.strokeStyle = this.hoverCircleColor;
        for (var n of this.hoverGroup) {
            if (!n.ctx || n.ctx.rayon <= 0) continue
            ctx2d.beginPath();
            this.outlinePath(ctx2d, n, n.ctx.centerX, n.ctx.centerY, n.ctx.rayon, 0.1 + w / 2);
            ctx2d.stroke();
        }
    },

    // Redraw the graph with the drag ghost and the highlighted drop target
    drawDragFeedback(p) {
        this.hoveredNode = null;
        this.drawCanvas();
        var ctx2d = this.ctx2d;
        var target = this.dragTarget;

        // Drop target border
        if (target && target.ctx) {
            var w = this.hoverCircleWidth;
            ctx2d.beginPath();
            ctx2d.setLineDash([6, 4]);
            ctx2d.lineWidth = w * 2;
            ctx2d.strokeStyle = this.hoverCircleColor;
            this.outlinePath(ctx2d, target, target.ctx.centerX, target.ctx.centerY, target.ctx.rayon, 0.1 + w);
            ctx2d.stroke();
            ctx2d.setLineDash([]);
        }

        // Ghost of the dragged node under the pointer
        var source = this.dragCandidate.node;
        var rayon = Math.min(source.ctx ? source.ctx.rayon : 20, 25);
        ctx2d.beginPath();
        ctx2d.globalAlpha = 0.6;
        ctx2d.fillStyle = this.getNodeColor(source);
        this.outlinePath(ctx2d, source, p.mouseX, p.mouseY, rayon);
        ctx2d.fill();
        ctx2d.globalAlpha = 1;
    },

    // Reset the drag state and repaint the graph
    endDrag() {
        var wasDragging = this.isDragging, wasPanning = this.pan?.moved;
        this.pressed = false;
        this.dragCandidate = null;
        this.dragTarget = null;
        this.pan = null;
        this.isDragging = false;
        if (this.$canvas) this.$canvas.style.cursor = "";
        if (wasDragging) {
            this.hoveredNode = null;
            this.drawCanvas();
            this.drawNodeHover(this.focusedNode, false);
        } else if (wasPanning) this.redrawView();
    },

    // Repaint after a manual pan or zoom (tree layout): the hover border and the tooltip follow their node.
    redrawView() {
        var node = this.hoveredNode;
        this.drawCanvas();
        if (!node) return
        this.hoveredNode = null;
        this.drawNodeHover(node, false);
        // Same node, the tooltip content is up to date: only re-place it
        this.drawNodeTooltip_(node);
    },

    // Clean node hovering
    clearNodeHover() {
        if (this.isZooming || !this.hoveredNode) return
        // The border lies over translucent fills, nothing to paint over it with: repaint.
        this.hoveredNode = null;
        this.drawCanvas();
    },

    // Draw the node tooltip
    drawNodeTooltip(node) {
        cancelAnimationFrame(this.tooltipFrame);
        this.$tooltip.inert = true;
        this.nodeHoveredFromJs(node);
        // Elm queues its render on the hover port; measure its options in the same frame, afterwards.
        this.tooltipFrame = requestAnimationFrame(() => {
            this.tooltipFrame = null;
            if (this.isActive() && !this.isZooming && !this.isDragging && this.hoveredNode === node)
                this.drawNodeTooltip_(node);
        });
    },
    drawNodeTooltip_(node) {
        var $tooltip = this.$tooltip
        var $subTooltip = document.getElementById(this.$tooltip.dataset.eventTension);
        if (!$subTooltip) return
        $subTooltip.childNodes[0].textContent = node.data.name;
        // Visibility-hidden elements remain measurable; reveal only after positioning.
        // -- Position relative to canvasParent (the positioned ancestor)
        var r = this.$canvas.getBoundingClientRect();
        var p = this.$canvasParent.getBoundingClientRect();
        var offsetLeft = r.left - p.left;
        var offsetTop = r.top - p.top;
        var tw = $tooltip.clientWidth;
        var l = (node.ctx.centerX + offsetLeft - (tw / 2 + 1));
        // Anchor on the drawn shape's top, not its packed circle's
        var R = node.ctx.rayon * (node.data.type_ === NodeType.Role ? 1 : (this.shapeExtent[this.nodeShape] || [1, 1])[1]);
        var isTop = !this.isTree && node === this.focusedNode && node === this.zoomedNode;
        if (isTop) {
            // below the circle top, raised to overlap the canvas top border
            var hw = (-$tooltip.clientHeight + 2 * R);
            var t = (node.ctx.centerY + offsetTop - (hw / 2 + 33));
        } else {
            // above the circle
            var hw = ($tooltip.clientHeight + 2 * R);
            var t = (node.ctx.centerY + offsetTop - (hw / 2 + 23));
        }

        if (l + tw / 2 - offsetLeft < 0 || offsetLeft + r.width - tw / 2 - l < 0 || node.ctx.centerY < 0 || node.ctx.centerY > this.height) {
            // the tooltip overflow "too much" outside the canvas (left/right), or its node is panned out of it
            this.clearNodeTooltip();
            return
        } else if (!isTop && t + $tooltip.clientHeight / 3 - offsetTop < 0) {
            // Overflow on top
            var hw = (-$tooltip.clientHeight / 2 + 2 * R);
            var t = (node.ctx.centerY + offsetTop - (hw / 2 + 23));
        }
        $tooltip.style.left = l + "px";
        $tooltip.style.top = t + "px";
        // Settle hidden placement before enabling transitions; visible replacements glide from the current frame.
        if ($tooltip.classList.contains("is-invisible")) $tooltip.getBoundingClientRect();
        $tooltip.classList.remove("is-invisible");
        $tooltip.style.pointerEvents = "";
        $tooltip.inert = false;

        return
    },

    // Clear node tooltip.
    clearNodeTooltip() {
        cancelAnimationFrame(this.tooltipFrame);
        this.tooltipFrame = null;
        if (this.$tooltip) {
            this.$tooltip.classList.add("is-invisible");
            this.$tooltip.style.pointerEvents = "none";
            this.$tooltip.inert = true;
        }
    },
    clearContextMenu() {
        this.isFrozen = false;
    },


    setViewport(vp) {
        this.viewport = vp;
        this.zoomCtx = { centerX: vp[0], centerY: vp[1], scale: this.rayon * 2 / vp[2] };
    },

    // Viewport fitting the zoomed node: its packed circle, or the circle enclosing its subtree in the tree layout
    fitViewport() {
        var z = this.isTree ? this.zoomedNode.view : this.zoomedNode.target;
        return [z.x, z.y, z.r * (this.isTree ? this.treeZoomFactor : this.getZoomFactor(this.zoomedNode))]
    },

    visibleNodes() {
        var b = this.focusedNode;
        if (!b) return []
        if (this.isTree) return this.nodes
        var outside = b.parent ? [...b.parent.ancestors().slice(0, 2), ...b.parent.children] : [];
        return [...new Set([...outside, ...b.descendants().filter(n => n.depth - b.depth < 4)])];
    },

    cancelMotion() {
        if (this.motionTimer) this.motionTimer.stop();
        this.motionTimer = null;
        this.motion = null;
        this.isZooming = false;
    },

    startMotion(layout = false, immediate = false) {
        this.cancelMotion();
        this.endDrag();
        this.hoveredNode = this.hoverGroup = null;
        this.clearContextMenu();
        this.clearNodeTooltip();
        this.clearCanvasCards();
        this.nodeHoveredFromJs(null);

        var visible = new Set(this.visibleNodes());
        var tracks = [];
        this.nodes.forEach(node => {
            if (!visible.has(node) && !(node.opacity > 0)) {
                Object.assign(node, node.target);
                node.opacity = 0;
                node.ctx = null;
                return
            }
            tracks.push({
                node,
                from: { x: node.x, y: node.y, r: node.r, opacity: node.opacity ?? 0 },
                to: { ...node.target, opacity: !visible.has(node) ? 0 : node.ancestors().includes(this.zoomedNode) ? 1 : this.dimOpacity },
            });
        });
        tracks.push(...this.exitingNodes.map(node => ({
            node,
            from: { x: node.x, y: node.y, r: node.r, opacity: node.opacity },
            to: { x: node.x, y: node.y, r: 0, opacity: 0 },
        })));
        var vp = this.fitViewport();
        var from = this.viewport || vp;
        var interpolate = layout ? t => from.map((v, i) => v + (vp[i] - v) * t) : d3.interpolateZoom(from, vp);
        // Compare displayed geometry, not the request type: zoom may interrupt a reflow.
        tracks.forEach(track => {
            var { from, to } = track;
            track.geometry = from.x !== to.x || from.y !== to.y || from.r !== to.r;
        });
        var changingRadii = tracks.some(({ from, to }) => from.r !== to.r);
        var drawNodes = tracks.map(t => t.node).sort((a, b) => b.r - a.r || a.depth - b.depth);
        // Nothing moves (a focus change within the zoomed node, only fading): the names stay where they are
        var still = tracks.every(t => !t.geometry) && vp.every((v, i) => v === from[i]);
        var motion = { tracks, drawNodes, changingRadii, interpolate, vp, keepNames: this.relayoutKeepsNames || still };
        this.motion = motion;
        this.isZooming = true;
        var reduced = window.matchMedia?.('(prefers-reduced-motion: reduce)');
        if (immediate || reduced?.matches) {
            this.stepMotion(1);
            return
        }
        this.stepMotion(0);
        this.motionTimer = d3.timer(elapsed => {
            if (this.motion !== motion) return
            if (!this.isActive()) { this.dispose(); return }
            this.stepMotion(reduced?.matches ? 1 : Math.min(1, elapsed / this.motionDuration));
        });
    },

    stepMotion(progress) {
        var motion = this.motion;
        if (!motion) return
        var t = this.ease(Math.max(0, Math.min(1, progress)));
        motion.tracks.forEach(({ node, from, to, geometry }) => {
            if (geometry) {
                node.x = t === 1 ? to.x : from.x + (to.x - from.x) * t;
                node.y = t === 1 ? to.y : from.y + (to.y - from.y) * t;
                node.r = t === 1 ? to.r : from.r + (to.r - from.r) * t;
            }
            if (from.opacity !== to.opacity)
                node.opacity = t === 1 ? to.opacity : from.opacity + (to.opacity - from.opacity) * t;
            node.ctx = null;
        });
        this.setViewport(t === 1 ? motion.vp : motion.interpolate(t));
        if (t === 1) {
            this.cancelMotion();
            this.exitingNodes = [];
        }
        this.drawCanvas();
        if (t === 1) {
            this.drawNodeHover(this.focusedNode, true);
            this.placeCanvasCards();
        }
    },

    normalizeFocusId(focusid) {
        if (typeof focusid !== 'string' || this.nodesDict?.[focusid]) return focusid;
        try { return decodeURIComponent(focusid); } catch (_) { return focusid; }
    },

    zoomToNode(focus) {
        if (!this.focusedNode || !this.isActive()) return
        focus = this.normalizeFocusId(focus);
        if (typeof focus === 'string' && !this.nodesDict[focus] && this.dataNodes.some(n => n.nameid === focus)) {
            this.resetGraphPack(this.dataNodes, focus);
            return
        }
        var previous = this.focusedNode;
        this.setFocus(focus);
        // Route reinitializations must not restart an in-flight layout for the same focus.
        if (previous !== this.focusedNode) this.startMotion();
        else if (!this.isZooming) this.drawNodeHover(this.focusedNode, true);
        this.nodeFocusedFromJs(this.focusedNode);
    },

    //
    // D3/GraphPack
    //

    // Leaf (role) weight in the circle packing for the current metric; its radius is sqrt(weight).
    // - children: by depth (nodeSize, see the reverse toggle), so a circle grows with what it contains.
    // - tensions: by open tensions, whatever the depth (see also packLayout for the circles' own ones).
    leafSize(n) {
        if (this.nodeMetric === "tensions") return this.tensionRoleWeight + (n.n_open_tensions || 0)
        return this.nodeSize(n, this.gStats)
    },

    nodeSizeTopDown(n, stats) {
        //var dvd = 1;
        //if (n.role_type == RoleType.Guest) {
        //    dvd = this.guestSizeDivider;
        //} else if (n.role_type == RoleType.Bot) {
        //     dvd = 1;
        //}

        var v = 2000;
        if (n.type_ == "Role" || n.type_ == "Hidden") {
            if (n.role_type == RoleType.Bot) {
                v = v / 12;
            } else {
                v = v / 4;
            }
        }

        return v / (n.depth + 1) ** 3
    },

    nodeSizeBottomUp(n, stats) {
        var dvd = (n.role_type == RoleType.Guest) ? this.guestSizeDivider : 1;
        var sizeDefault = 4;
        return 10000 / (stats.maxdepth) ** (Math.max(0, sizeDefault - n.depth)) / dvd
        //return v ** (n.depth+1)
    },

    computeCircleColorRange() {
        var styles = getComputedStyle(document.documentElement);
        // @DEBUG: CSS color maybe be changed to string by webpack minimizer (I suppose)
        // which breaks the opacity logics in getNodeColor().
        this.colorCircleRange = [
            styles.getPropertyValue('--gp-lvl-0-bg').trim(),
            styles.getPropertyValue('--gp-lvl-1-bg').trim(),
            styles.getPropertyValue('--gp-lvl-2-bg').trim(),
            styles.getPropertyValue('--gp-lvl-3-bg').trim(),
            styles.getPropertyValue('--gp-lvl-4-bg').trim(),
            styles.getPropertyValue('--gp-lvl-5-bg').trim(),
            styles.getPropertyValue('--gp-lvl-6-bg').trim(),
            styles.getPropertyValue('--gp-lvl-7-bg').trim(),
        ]
        // Create the roleColors map dynamically
        this.roleColors = Object.keys(RoleType).reduce((colors, role) => {
          // Convert role name to lowercase for CSS variable naming convention
          const cssVarName = `--${role.toLowerCase()}`;

          // Try to get the CSS variable value, fall back to default if not found
          const colorValue = styles.getPropertyValue(cssVarName).trim() || "#a2b9df";

          // Add to the colors object
          colors[RoleType[role]] = colorValue;
          return colors;
        }, {
          // Add the default color
          "_default_": "#a2b9df"
        });

        this.isDark = styles.colorScheme.includes("dark");
        this.backgroundColor = styles.getPropertyValue('--body-background-color').trim()
        this.focusCircleColor = styles.getPropertyValue('--link').trim()
        this.hoverCircleColor = styles.getPropertyValue('--text-weak').trim()
        this.nameColor = styles.getPropertyValue('--gp-name-color').trim()
        this.userEmoticonBg = styles.getPropertyValue('--user-emoticon-bg').trim() || this.userEmoticonBg
    },

    // Mapping function from a node depth to color.
    colorCircle(k) {
        //d3.scaleOrdinal()
        //.domain(Array.from({length:this.colorCircleRange.length},(v,k)=>k%this.colorCircleRange.length))
        //.range(this.colorCircleRange)
        //.unknown(this.backgroundColor);
        return this.colorCircleRange[k % this.colorCircleRange.length]
    },

    // Black or white text, whichever reads best on the given fill (any CSS color, toned or role-type ones included).
    // Unlike Utils.Color.colorToTextColor (elm), not an allow-list: the canvas fills are not limited to the palette.
    colorToTextColor(color) {
        // The canvas normalizes any CSS color to #rrggbb (or rgba() when translucent)
        this.ctx2d.fillStyle = color;
        var s = this.ctx2d.fillStyle;
        var [r, g, b] = s[0] === "#" ? [1, 3, 5].map(i => parseInt(s.slice(i, i + 2), 16)) : s.match(/[\d.]+/g).map(Number);
        return (r * 299 + g * 587 + b * 114) / 1000 > 155 ? "#000" : "#fff"; // YIQ brightness
    },

    getNodeColor(node) {
        var z = this.zoomedNode || this.focusedNode;
        var depth = Math.max(0, z.depth > 2 ? node.depth - z.depth + 2 : node.depth);
        var color;
        if (node.data.type_ === NodeType.Circle) {
            color = this.colorCircle(depth);
        } else if (node.data.type_ === NodeType.Role) {
            color = this.toneColor(node.data.color) || this.roleColors[node.data.role_type] || this.roleColors["_default_"];
        } else {
            console.warn("Node type unknonw", node.data.type_);
        }
        return color
    },

    // Custom (ColorPicker palette) colors retuned for the current theme, if listed in paletteTones.
    toneColor(c) {
        return c && (this.paletteTones[this.isDark ? "dark" : "light"][c.toUpperCase()] || c)
    },

    getZoomFactor(node) {
        var zoomFactor;
        if (node.data.type_ === NodeType.Role) {
            if (node.data.role_type == "Guest") {
                zoomFactor = this.zoomFactorGuest;
            } else {
                zoomFactor = this.zoomFactorRole;
            }
        } else if (node.data.parent == undefined) {
            zoomFactor = this.zoomFactorRoot;
        } else if (node.children && node.children.length >= 10) {
            zoomFactor = this.zoomFactorRoot;
        } else {
            zoomFactor = this.zoomFactorCircle;
        }
        return zoomFactor
    },

    // Init and create the GraphPack data structure
    resetGraphPack(dataNodes, focusid, nodeRenames = {}) {
        const ids = new Set(dataNodes.map(n => n.nameid));
        if (!ids.has(focusid)) focusid = this.normalizeFocusId(focusid);
        // Server metadata refreshes must not restart an unchanged layout or consume its exits.
        var byTensions = this.nodeMetric === "tensions" && !this.isTree; // the tree ignores the metric
        var layoutKey = nodes => JSON.stringify(nodes.map(n => [n.nameid, n.parent?.nameid, n.name, n.type_, n.role_type, byTensions && n.n_open_tensions]));
        if (this.graph && (!focusid || this.nodesDict[focusid]) && this.packedNodeSize === this.nodeSize && layoutKey(dataNodes) === layoutKey(this.dataNodes)) {
            this.dataNodes = dataNodes;
            dataNodes.forEach(data => {
                var node = this.nodesDict[data.nameid];
                if (node) Object.assign(node.data, data);
            });
            this.uctx = JSON.parse(localStorage.getItem("user_ctx"));
            this.drawCanvas();
            this.zoomToNode(focusid);
            return
        }
        var oldNodes = new Map([...this.exitingNodes, ...(this.nodes || [])]
            .map(n => [nodeRenames[n.data.nameid] || n.data.nameid, n]));
        var oldFocusPath = this.focusedNode ? this.focusedNode.ancestors().map(n => nodeRenames[n.data.nameid] || n.data.nameid) : [];
        this.computeCircleColorRange();
        if (!ids.has(focusid)) focusid = oldFocusPath.find(id => ids.has(id));
        var graph = formatGraph(dataNodes);
        if (graph.length > 1) {
            // Private parents may be absent: keep the connected tree containing the focus.
            var root = dataNodes.find(n => n.nameid === focusid);
            var i = 0;
            while (root && root.parent && ids.has(root.parent.nameid) && i++ < 1000)
                root = dataNodes.find(n => n.nameid === root.parent.nameid);
            graph = graph.find(n => root && n.nameid === root.nameid) || graph[0];
        } else {
            graph = graph[0];
        }
        if (!graph) {
            // An authoritative empty/unusable snapshot must not leave old authorized data visible.
            this.dispose();
            this.init_canvas();
            this.nodeHoveredFromJs(null);
            return
        }

        // Compute global statistics
        this.gStats = { maxdepth: computeDepth(graph) };

        // Compute the layout. A bare root has no selector to leave the tree: it stays packed (and keeps its action cards).
        // Membership roles don't count (Owner and Member are already dropped by formatGraph).
        var h = d3.hierarchy(graph);
        var memberships = [RoleType.Guest, RoleType.Retired, RoleType.Pending];
        this.hasContent = h.descendants().some(n => n.parent && !memberships.includes(n.data.role_type));
        this.isTree = this.nodeLayout === "tree" && this.hasContent;
        this.showCanvasMetric();
        this.gPack = this.isTree ? this.treeGraph(h) : this.packGraph(h);

        this.cancelMotion();
        this.nodesDict = Object.create(null);
        this.nodes = this.gPack.descendants();
        this.rootNode = this.nodes[0];
        this.nodes.forEach(n => {
            this.nodesDict[n.data.nameid] = n;
            n.target = { x: n.x, y: n.y, r: n.r };
            var old = oldNodes.get(n.data.nameid);
            n.opacity = old ? old.opacity : 0;
            if (old) {
                n.x = old.x;
                n.y = old.y;
                n.r = old.r;
                oldNodes.delete(n.data.nameid);
            } else if (this.viewport) n.r = 0;
        });
        this.exitingNodes = [...oldNodes.values()].filter(n => n.opacity > 0 && n.r > 0);
        this.graph = graph;
        this.dataNodes = dataNodes;
        this.packedNodeSize = this.nodeSize;
        this.setFocus(this.nodesDict[focusid] ? focusid : oldFocusPath.find(id => this.nodesDict[id]));
        this.uctx = JSON.parse(localStorage.getItem("user_ctx"));
        this.startMotion(true, !this.viewport);
        this.nodeFocusedFromJs(this.focusedNode);
    },

    // Switch the size metric (#canvasMetric selector), kept across sessions.
    // The packing depends on it, so re-layout (animated from the current frame).
    setNodeMetric(metric) {
        this.nodeMetric = metric;
        if (this.$canvasMetric) this.$canvasMetric.dataset.metric = metric;
        localStorage.setItem("graphpack_metric", metric);
        if (!this.isActive() || !this.graph) return
        this.packedNodeSize = null;
        this.resetGraphPack(this.dataNodes, this.focusedNode.data.nameid);
    },

    // Switch between the circle packing and the tree (#canvasMetric selector), kept across sessions.
    setNodeLayout(layout) {
        this.nodeLayout = layout;
        if (this.$canvasMetric) this.$canvasMetric.dataset.layout = layout;
        localStorage.setItem("graphpack_layout", layout);
        if (!this.isActive() || !this.graph) return
        this.packedNodeSize = null;
        this.resetGraphPack(this.dataNodes, this.focusedNode.data.nameid);
    },

    // Radial tidy tree (root at the center, one ring per depth), scaled to fill the canvas like the packed root.
    // The rings are ellipses of the canvas aspect, so a wide canvas is used in full. The most crowded ones set the
    // scale, the circles grow in the room left on the others. Each node gets the circle its subtree's box fits in
    // on the canvas (view): what the viewport fits when it is zoomed. The layout depends on the canvas aspect:
    // resizeMe re-lays it out when it changes.
    treeGraph(root) {
        root.each(n => n.r = n.data.type_ === NodeType.Circle ? 1 : this.treeRoleRayon);
        root.sort(this.nodeOrder).sum(() => 1);
        // Wanted growth of a circle, with the logarithm of its number of nodes: the root of a large org stays moderate
        var grow = new Map(root.descendants().map(n => [n, n.children ? Math.min(this.treeCircleGrowth * Math.log(n.value), this.treeCircleMax - 1) : 0]));
        // Siblings step aside for it, or a circle next to a leaf would have no room at all (cousins are already
        // further apart): it costs the other nodes a few % of their size.
        var aside = n => grow.get(n) / (2 * this.treeRoleRayon + this.treeGap);
        d3.tree().size([1, 1]).separation((a, b) => (a.parent === b.parent ? 1 + aside(a) + aside(b) : 2) / (a.depth || 1))(root);
        // Unit ellipse, starting at the top: d3.tree's x (a fraction of the turn) is spread by arc length,
        // or the nodes would crowd on the flat sides.
        this.treeAspect = this.width / this.height;
        var sx = Math.max(this.treeAspect, 1), sy = Math.max(this.height / this.width, 1);
        var N = 360, dt = 2 * Math.PI / N, arc = [0];
        for (var i = 1; i <= N; i++) {
            var t = (i - 0.5) * dt - Math.PI / 2;
            arc.push(arc[i - 1] + Math.hypot(sx * Math.sin(t), sy * Math.cos(t)) * dt);
        }
        var unit = new Map();
        root.each(n => {
            var s = n.x * arc[N], j = 1;
            while (j < N && arc[j] < s) j++;
            var t = (j - 1 + (s - arc[j - 1]) / (arc[j] - arc[j - 1])) * dt - Math.PI / 2;
            unit.set(n, [sx * Math.cos(t), sy * Math.sin(t)]);
        });
        // Smallest radius of each ring keeping the nodes apart: from the previous ring (the ellipses are at least
        // their radius difference apart), and on the ring (every pair: the ellipse ends are close across it).
        var gap = this.treeGap, rings = [], radius = [0];
        root.each(n => (rings[n.depth] = rings[n.depth] || []).push(n));
        rings.forEach((ring, depth) => {
            if (!depth) return
            var rho = radius[depth - 1] + 2 + gap;
            ring.forEach((a, i) => {
                var [ax, ay] = unit.get(a);
                for (var b of ring.slice(i + 1)) {
                    var [bx, by] = unit.get(b);
                    rho = Math.max(rho, (a.r + b.r + gap) / Math.hypot(ax - bx, ay - by));
                }
            });
            radius[depth] = rho;
        });
        // A ring with room to spare moves out, evenly spaced below the next one: the room goes around its nodes.
        for (var d = radius.length - 2; d > 0; d--) radius[d] = Math.max(radius[d], radius[d + 1] * d / (d + 1));
        root.each(n => {
            var [ux, uy] = unit.get(n);
            n.x = radius[n.depth] * ux;
            n.y = radius[n.depth] * uy;
        });
        // The circles grow as far as the room around them and their parent's size allow: the other nodes keep their
        // place and size. Two circles short of room between them share it evenly.
        var sized = new Map();
        // Parents first
        for (var n of root.descendants()) {
            var e = Math.min(grow.get(n), n.parent ? sized.get(n.parent) - n.r : Infinity);
            if (e > 0) for (var m of grow.keys()) {
                if (m === n) continue
                var room = Math.hypot(n.x - m.x, n.y - m.y) - n.r - m.r - gap;
                e = Math.min(e, Math.max(room / 2, room - grow.get(m)));
            }
            sized.set(n, n.r + Math.max(e, 0));
        }
        root.each(n => n.r = sized.get(n));
        var boxes = new Map();
        root.eachAfter(n => {
            var box = [n.x - n.r, n.y - n.r, n.x + n.r, n.y + n.r];
            for (var c of n.children || []) {
                var b = boxes.get(c);
                box = [Math.min(box[0], b[0]), Math.min(box[1], b[1]), Math.max(box[2], b[2]), Math.max(box[3], b[3])];
            }
            boxes.set(n, box);
            n.view = { x: (box[0] + box[2]) / 2, y: (box[1] + box[3]) / 2, r: Math.max((box[2] - box[0]) / sx, (box[3] - box[1]) / sy) / 2 };
        });
        var { x, y, r } = root.view, k = this.rayon / r;
        this.treeUnit = k;
        var fit = c => {
            c.x = this.rayon + (c.x - x) * k;
            c.y = this.rayon + (c.y - y) * k;
            c.r *= k;
        };
        root.each(n => { fit(n); fit(n.view); });
        return root
    },

    // Minimum radius of a circle: the footprint of two of its (would-be) roles.
    minCircleRayon(node, pad) {
        var u = Math.sqrt(this.leafSize({ type_: NodeType.Role, role_type: RoleType.Peer, depth: node.depth + 1 }));
        return 2 * (u + pad) + pad
    },

    // Bottom-up packing: a circle encloses its packed children but never shrinks below
    // minCircleRayon, so sparse circles (empty, one role, two roles) keep the same size.
    // Siblings are ordered by kind then drawn size, so a rename cannot reshape a circle.
    packLayout(node, pad) {
        // Inner padding in content units, from the previous pass scale, so gaps keep the same on-screen size.
        pad /= node.s || 1;
        node.s = 1; // scale applied to this node's content
        if (node.children) {
            node.children.forEach(c => this.packLayout(c, pad));
            node.children.sort(this.nodeOrder);
            var cs = node.children;
            cs.forEach(c => c.r += pad);
            // packSiblings centers the arrangement on its enclosing circle.
            d3.packSiblings(cs);
            var cos = Math.cos(this.siblingsRotation), sin = Math.sin(this.siblingsRotation);
            cs.forEach(c => [c.x, c.y] = [c.x * cos - c.y * sin, c.x * sin + c.y * cos]);
            // Squircle: bound the children in its own L4 norm (a circle of radius r fits in the L4 ball of radius r),
            // so they can use its corners. Others: the enclosing circle.
            var norm = this.nodeShape === "squircle" ? c => (c.x ** 4 + c.y ** 4) ** 0.25 : c => Math.hypot(c.x, c.y);
            node.r = cs.reduce((r, c) => Math.max(r, norm(c) + c.r), 0) + pad;
            // Grow the parent so its inscribed shape's flat sides still enclose the children.
            node.r /= this.shapeInradius[this.nodeShape] || 1;
            cs.forEach(c => c.r -= pad);
        } else {
            node.r = node.data.type_ === NodeType.Circle ? 0 : Math.sqrt(this.leafSize(node.data));
        }
        if (node.data.type_ === NodeType.Circle) {
            var u = this.minCircleRayon(node, pad);
            node.r = Math.max(node.r, u);
            // Tensions metric: a circle's own tensions add to the area of its content, so its size follows the
            // count accumulated over its subtree. Not the root: it fills the canvas, that would only shrink its content.
            if (this.nodeMetric === "tensions" && node.parent) node.r = Math.hypot(node.r, Math.sqrt(node.data.n_open_tensions || 0));
            // Keep legacy sizing in shallow sibling groups; damp only where siblings span deep subtrees.
            if (node.parent && node.parent.height > 3 && node.r > u) {
                var r = u * (node.r / u) ** this.circleDamping;
                node.s = r / node.r;
                node.r = r;
            }
        }
        return node.r
    },

    // Circles first (largest first), then roles; names and IDs break size ties.
    nodeOrder(n1, n2) {
        const typeOrder = { Circle: 0, Role: 1 };
        return typeOrder[n1.data.type_] - typeOrder[n2.data.type_]
            || n2.r - n1.r
            || n1.data.name.localeCompare(n2.data.name)
            || (n1.data.nameid < n2.data.nameid ? -1 : n1.data.nameid > n2.data.nameid ? 1 : 0)
    },

    // Lay out the hierarchy, then scale it to fill the canvas (padding stays ~circlesPadding px at root).
    packGraph(root) {
        this.packLayout(root, 0);
        this.packLayout(root, this.circlesPadding * root.r / (this.rayon * 2));
        root.x = root.y = this.rayon;
        root.k = this.rayon / root.r; // k: scale of a node's children coordinates
        root.r = this.rayon;
        root.eachBefore(n => {
            if (n.parent) {
                var k = n.parent.k;
                n.r *= k;
                n.x = n.parent.x + k * n.x;
                n.y = n.parent.y + k * n.y;
                n.k = k * n.s;
            }
        });
        return root
    },

    setFocus(n) {
        if (!n) {
            // focus on root node by default
            this.focusedNode = this.rootNode;
        } else if (typeof (n) === 'string') {
            this.focusedNode = this.nodesDict[n];
        } else {
            // Assume node
            this.focusedNode = n;
        }

        // Fallback on Root on fails (e.g. Owner role)
        if (!this.focusedNode)
            this.focusedNode = this.rootNode

        if (!this.focusedNode) return
        this.setZoomed();

        return this.focusedNode
    },

    setZoomed() {
        var zoomTo;
        var focus = this.focusedNode;
        if (focus.parent && !focus.children) {
            zoomTo = focus.parent;
        } else {
            zoomTo = focus;
        }
        this.zoomedNode = zoomTo;
        return this.zoomedNode
    },

    //
    // Utils Methods
    //

    // Get the mouse coordinate whithin the canvas reference.
    getPointerCtx(e) {
        var r = this.$canvas.getBoundingClientRect();
        return { mouseX: (e.clientX - r.left), mouseY: (e.clientY - r.top) }
    },

    // Drawn radius of a node in pack coordinates (roles are shrunk by type).
    nodeRayon(node) {
        if (node.data.type_ === NodeType.Role) {
            if (node.data.role_type === RoleType.Guest) return node.r * this.rayonFactorGuest
            if (node.data.role_type === RoleType.Bot) return node.r * this.rayonFactorBot
            return node.r * this.rayonFactorRole
        }
        return node.r
    },

    // Test if a point, in graph (pack) coordinates, falls within a node's drawn circle.
    // Intentionally circular for every nodeShape and the role diamond: the margin around flat sides is a hover/click comfort zone.
    // Not a bug, do not make it shape-aware.
    nodeContains(node, gx, gy) {
        var r = this.nodeRayon(node);
        return (gx - node.x) ** 2 + (gy - node.y) ** 2 <= r ** 2
    },

    // Get the node under cursor by geometric hit-testing.
    // Note: do not use pixel picking here (hidden canvas + getImageData), as browsers
    // with fingerprinting protection (e.g. Brave) add noise to canvas readbacks.
    getNodeUnderPointer(e, p) {
        if (!p) p = this.getPointerCtx(e);
        if (this.isZooming || !this.rootNode || !this.focusedNode || !this.zoomCtx) return undefined

        var [gx, gy] = this.graphPoint(p);
        // Hit what is drawn (opacity > 0, set by startMotion from visibleNodes); nodes are breadth-first, so the last match is the deepest.
        return this.nodes.findLast(n => n.opacity > 0 && this.nodeContains(n, gx, gy))
    },

    // Pointer position in graph (pack) coordinates -- inverse of addNodeCtx.
    graphPoint(p) {
        return [
            (p.mouseX - this.centerX) / this.zoomCtx.scale + this.zoomCtx.centerX,
            (p.mouseY - this.centerY - this.nodeOffsetY) / this.zoomCtx.scale + this.zoomCtx.centerY,
        ]
    },

    // Valid drop target: a circle that is neither the dragged node's parent nor part of its own subtree.
    getDropTarget(e, p) {
        var node = this.getNodeUnderPointer(e, p);
        var source = this.dragCandidate && this.dragCandidate.node;
        if (!node || !source) return null
        if (node.data.type_ !== NodeType.Circle) return null
        if (node === source.parent) return null
        for (var n = node; n; n = n.parent) {
            if (n === source) return null
        }
        return node
    },

    getParent(node) {
        return this.nodesDict[node.data.parent.nameid]
    },

    // Node to focus for a navigation key: undefined if the key is not handled,
    // null if handled but there is nowhere to go.
    keyTarget(key) {
        var f = this.focusedNode;
        switch (key) {
            case "ArrowLeft":
            case "ArrowRight":
                var siblings = f.parent ? f.parent.children : [];
                if (siblings.length < 2) return null
                var i = siblings.indexOf(f) + (key === "ArrowRight" ? 1 : -1);
                return siblings[(i + siblings.length) % siblings.length]
            case "ArrowDown":
            case "Enter":
                return (f.children || [])[0] || null
            case "ArrowUp":
            case "Escape":
            case "Backspace":
                return f.parent || null
            case "Home":
                return f === this.rootNode ? null : this.rootNode
            default:
                return undefined
        }
    },

    // Get node position and properties
    addNodeCtx(node) {
        var zoomCtx = this.zoomCtx;
        var centerX = ((node.x - zoomCtx.centerX) * zoomCtx.scale) + this.centerX;
        var centerY = ((node.y - zoomCtx.centerY) * zoomCtx.scale) + this.centerY + this.nodeOffsetY;
        var rayon = this.nodeRayon(node) * zoomCtx.scale;
        node.ctx = { centerX, centerY, rayon };
        return
    },

    // check geometrical condition
    // p: the mouse pointer
    // n: node pr element currently hovering
    // cond: what to test
    checkIf(p, cond, n) {
        var test = false;
        switch (cond) {
            case 'InCanvas':
                if (!this.$canvas) break
                var r = this.$canvas.getBoundingClientRect();
                var x2 = r.width;
                var y2 = r.height;
                test = (p.mouseX > 0) && (p.mouseY > 0) && (p.mouseX < x2) && (p.mouseY < y2);
                break
            case "InButtons":
                if (!n || !n.getBoundingClientRect || !this.$canvas) break
                var r = this.$canvas.getBoundingClientRect();
                var rBtn = n.getBoundingClientRect();
                var x1 = rBtn.left - r.left;
                var y1 = rBtn.top - r.top;
                var x2 = x1 + rBtn.width;
                var y2 = y1 + rBtn.height;
                test = (p.mouseX > x1) && (p.mouseY > y1) && (p.mouseX < x2) && (p.mouseY < y2);
                break
            case 'InTooltip':
                if (!n?.ctx || !this.$tooltip || this.$tooltip.inert || this.$tooltip.classList.contains("is-invisible")) break
                var r = this.$canvas.getBoundingClientRect();
                var rect = this.$tooltip.getBoundingClientRect();
                if (!rect.width || !rect.height) break
                var x1 = rect.left - r.left - 6;
                var x2 = x1 + rect.width + 12;
                var y1 = rect.top - r.top - 6;
                var y2 = y1 + rect.height + 12;
                var x = { x: p.mouseX, y: p.mouseY };
                var a = { x: n.ctx.centerX, y: n.ctx.centerY };
                var y = y2 < a.y ? y2 : y1 > a.y ? y1 : a.y;
                // Keep the visible tooltip and its connecting gap reachable, without masking child nodes.
                test = (x.x >= x1 && x.x <= x2 && x.y >= y1 && x.y <= y2)
                    || (y !== a.y && (x.x - a.x) ** 2 + (x.y - a.y) ** 2 >= n.ctx.rayon ** 2
                        && ptInTriangle(x, a, { x: x1, y }, { x: x2, y }));
                break
            case 'InFocus':
                var x = p.mouseX - this.focusedNode.ctx.centerX;
                var y = p.mouseY - this.focusedNode.ctx.centerY;
                test = x ** 2 + y ** 2 <= (this.focusedNode.ctx.rayon) ** 2;
                break
            case 'InZoomed':
                // Tree layout: every node is drawn and reachable
                if (this.isTree) { test = true; break }
                var x = p.mouseX - this.zoomedNode.ctx.centerX;
                var y = p.mouseY - this.zoomedNode.ctx.centerY;
                test = x ** 2 + y ** 2 <= (this.zoomedNode.ctx.rayon) ** 2;
                break
            case 'InVoid':
                // Tree layout: the hover stays on its node across the gaps
                if (!this.rootNode.ctx || this.isTree) break
                var x = p.mouseX - this.rootNode.ctx.centerX;
                var y = p.mouseY - this.rootNode.ctx.centerY;
                // Security margin when movin to a tooltip that is outside the anchor
                test = x ** 2 + y ** 2 > (this.rootNode.ctx.rayon + 10) ** 2;
                break
            default:
                console.error("Unknown condition: %s", cond)
        }
        //console.debug(cond, "?", test);
        return test
    },

    //
    // Elm Ports
    //

    nodeClickedFromJs(node) {
        if (this.isZooming || !node) return
        this.clearNodeTooltip();
        this.clearNodeHover();
        this.app.ports.nodeClickedFromJs.send(node.data.nameid);
    },

    nodeHoveredFromJs(node) {
        if (!this.app || this.isFrozen) return

        var nid;
        if (!node) {
            nid = ""
        } else {
            nid = node.data.nameid;
        }

        this.app.ports.nodeHoveredFromJs.send(nid);
    },

    nodeFocusedFromJs(node) {
        // @DEBUG: why / where would node be undefined ?
        if (!node || !this.app) return
        this.app.ports.nodeFocusedFromJs.send([node.data.nameid, this.gStats.maxdepth]);
    },

    sendNodeLeftClickFromJs(node) {
        if (this.isZooming || !node) return
        this.app.ports.nodeLeftClickedFromJs.send(node.data.nameid);
    },

    sendNodeRightClickFromJs(node) {
        if (this.isZooming || !node) return
        this.app.ports.nodeRightClickedFromJs.send(node.data.nameid);
    },

    sendNodeDraggedFromJs(source, target) {
        if (this.isZooming || !source || !target) return
        this.app.ports.nodeDraggedFromJs.send([source.data.nameid, target.data.nameid]);
    },

    //
    // Init
    //

    // Resize of the canvas by dragging the grips (bottom: height, right: column width, corner: both)
    initResizer() {
        this.bindResizer(document.getElementById('canvasResizer'), false, true);
        this.bindResizer(document.getElementById('canvasResizerV'), true, false);
        this.bindResizer(document.getElementById('canvasResizerC'), true, true);
        // The columns are re-created by Elm on page change, re-apply the user width
        if (this.userColWidth) {
            this.setColWidth(this.userColWidth);
            this.computeGeometry();
            this.sizeDom();
        }
    },

    // Split the row between the canvas column and its sibling, keeping their total width
    setColWidth(w) {
        var $col = this.$canvasParent.parentElement;
        var $colRight = this.$nextToChart.parentElement;
        var wTotal = $col.offsetWidth + $colRight.offsetWidth;
        this.userColWidth = Math.min(Math.max(w, this.minWidth), wTotal - this.minWidth);
        $col.style.flex = "none";
        $col.style.width = this.userColWidth + "px";
        $colRight.style.flex = "none";
        $colRight.style.width = (wTotal - this.userColWidth) + "px";
    },

    bindResizer($h, doX, doY) {
        if (!$h) return

        this.resizers = [...(this.resizers || []), $h];
        $h.onpointerdown = e => {
            if (e.button !== 0 || !this.isActive()) return
            e.preventDefault();
            var x0 = e.clientX, y0 = e.clientY;
            var w0 = this.$canvasParent.parentElement.offsetWidth, h0 = this.height;
            $h.setPointerCapture(e.pointerId);

            $h.onpointermove = ev => {
                if (doX) {
                    this.setColWidth(w0 + ev.clientX - x0);
                }
                if (doY) {
                    this.userHeight = Math.max(this.minHeight, h0 + ev.clientY - y0);
                }

                this.isResizing = true;
                this.computeGeometry();
                this.sizeDom();
                this.clearNodeTooltip();
                this.clearCanvasCards();
                this.drawCanvas();
            };

            $h.onpointerup = $h.onpointercancel = () => {
                $h.onpointermove = $h.onpointerup = $h.onpointercancel = null;
                this.isResizing = false;
                this.resizeMe();
            };
        };
    },

    resizeMe() {
        clearTimeout(this.resizeTimer);
        this.resizeTimer = null;
        if (!this.isActive() || !this.graph) return
        this.clearNodeTooltip();
        this.computeGeometry();
        this.sizeDom();
        this.drawButtons();
        if (this.isTree && this.width / this.height !== this.treeAspect) {
            // The rings take the canvas aspect (treeGraph): same shape, same layout, and the user keeps the view.
            // The names follow their node meanwhile, as during the resize, instead of vanishing until the end.
            this.packedNodeSize = null;
            this.relayoutKeepsNames = true;
            this.resetGraphPack(this.dataNodes, this.focusedNode.data.nameid);
            this.relayoutKeepsNames = false;
            return
        }
        this.drawCanvas();
        this.drawNodeHover(this.focusedNode, true);
    },

    isActive() {
        return this.$canvas && this.$canvas.isConnected && document.getElementById(this.canvasId) === this.$canvas;
    },

    dispose() {
        this.cancelMotion();
        clearTimeout(this.initTimer);
        clearTimeout(this.resizeTimer);
        clearTimeout(this.buttonsTimer);
        this.initTimer = this.resizeTimer = this.buttonsTimer = this.pendingInit = null;
        this.clearNodeTooltip();
        if (this.observer) this.observer.disconnect();
        this.observer = null;
        this.handlers.forEach(([element, event, handler]) => element.removeEventListener(event, handler));
        this.handlers = [];
        (this.resizers || []).forEach(el => {
            el.onpointerdown = el.onpointermove = el.onpointerup = el.onpointercancel = null;
        });
        this.resizers = [];
        this.pressed = this.isDragging = false;
        this.dragCandidate = this.dragTarget = this.pan = this.hoveredNode = null;
        this.clearContextMenu();
        this.nodes = this.nodesDict = this.graph = this.dataNodes = this.gPack = this.gStats = null;
        this.focusedNode = this.zoomedNode = this.rootNode = null;
        this.viewport = null;
        this.exitingNodes = [];
        this.treeNameWidths = new Map();
        this.treeNames = [];
        this.isResizing = false;
        this.$canvas = this.$canvasParent = this.$nextToChart = null;
        this.$tooltip = this.$canvasButtons = this.$canvasMetric = this.ctx2d = null;
    },

    init_canvas() {
        if (this.pendingInit || (this.isActive() && this.graph)) return
        this.dispose();
        this.computeCircleColorRange();
        this.$canvas = document.getElementById(this.canvasId);
        this.$canvasParent = document.getElementById(this.canvasParentId);
        this.$nextToChart = document.getElementById('nextToChart')
        if (!this.$canvas) return

        this.$canvas.classList.remove("is-invisible");
        this.$nextToChart.style.display = "flex";
        this.$nextToChart.style.flexDirection = "column";
        //this.$nextToChart.style.overflowY = "auto";

        this.computeGeometry();
        this.sizeDom();
        this.drawStargate(0, 1);
    },

    drawStargate(radius, down) {
        var canvas = this.$canvas;
        var ctx = canvas.getContext("2d");

        this.clearCanvas(ctx);
        if (radius > 33) {
            down = -1
        } else if (radius <= 0) {
            down = 1
        }


        // First
        var x = this.width / 2;
        var y = this.height / 2;
        var r = this.height / 2.1;

        ctx.lineWidth = 5;
        ctx.strokeStyle = this.hoverCircleColor;
        ctx.shadowOffsetX = 0;
        ctx.shadowOffsetY = 0;
        ctx.shadowBlur = 3;
        ctx.shadowColor = '#656565';
        //ctx.fillStyle = this.colorCircle(0);
        ctx.fillStyle = shadeColor(this.colorCircle(0), -radius) + "55";

        ctx.beginPath();
        ctx.arc(x, y, r, 0, 2 * Math.PI, false);
        //ctx.stroke();
        ctx.fill();
    },

    // Init the canvas and draw the graph
    init(app, data, isInit) {
        var dataNodes = data.data;
        this.app = app;
        if (this.isActive() && this.graph && dataNodes.some(n => n.nameid === this.rootNode.data.nameid)) {
            if (JSON.stringify(dataNodes) !== JSON.stringify(this.dataNodes))
                this.resetGraphPack(dataNodes, data.focusid, data.nodeRenames);
            else this.zoomToNode(data.focusid);
            return !!this.graph
        }
        this.dispose();

        // Set the parent element
        this.$canvasParent = document.getElementById(this.canvasParentId);
        if (!this.$canvasParent) {
            console.warn("Canvas object not found, aborting")
            return
        }

        this.computeGeometry();

        //
        // Create and Bind Canvas to the DOM
        //

        // Create the visible canvas and context
        this.$canvas = document.getElementById(this.canvasId);
        if (!this.$canvas) return
        this.$canvas.classList.remove("is-invisible");
        this.ctx2d = this.$canvas.getContext("2d");
        //this.ctx2d.clearRect(0, 0, this.width, this.height);

        //
        // Update Html Elemens
        //

        // Resize height of parent sibling
        this.$nextToChart = document.getElementById('nextToChart')
        this.$nextToChart.style.display = "flex";
        this.$nextToChart.style.flexDirection = "column";
        //this.$nextToChart.style.overflowY = "auto";

        // Setup Buttons
        this.$canvasButtons = document.getElementById('canvasButtons');
        this.$canvasMetric = document.getElementById('canvasMetric');

        // Setup nodeTooltip Tooltip
        this.$tooltip = document.getElementById('nodeTooltip');
        this.clearNodeTooltip()

        this.sizeDom();
        this.initResizer();

        //
        // Create Circle Packing - GraphPack
        //

        this.nodeSize = this.nodeSizeTopDown;
        this.resetGraphPack(dataNodes, data.focusid);

        // Canvas text doesn't wait for web fonts: redraw once they are loaded (skipped when already loaded)
        const fonts = ["1em Quicksand", "1em fractaleicon"];
        if (!fonts.every(f => document.fonts.check(f))) {
            Promise.all(fonts.map(f => document.fonts.load(f)))
                .then(() => {
                    // The widths cached so far are those of the fallback font
                    this.treeNameWidths = new Map();
                    if (this.isActive()) this.drawCanvas();
                });
        }

        /*////////////////////////////////////////////////////////////
        ////////////////// Events Handler callback ///////////////////
        ////////////////////////////////////////////////////////////*/

        // Listen for clicks on the main canvas
        var nodeClickEvent = e => {
            if (this.isZooming) return false

            if (e.button === 0) {
                // Left click
                var p = this.getPointerCtx(e);
                if (this.isTree) {
                    // Go straight to the clicked node; the focused one and the background go to the parent
                    var node = this.getNodeUnderPointer(e, p);
                    var target = !node || node === this.focusedNode ? this.focusedNode.parent : node;
                    // At the root, they fit the view back (after a pan or a wheel zoom)
                    if (target) this.nodeClickedFromJs(target);
                    else if (this.fitViewport().some((v, i) => v !== this.viewport[i])) this.startMotion();
                    return
                }
                if (!this.checkIf(p, "InZoomed")) {
                    // Go to parent
                    this.nodeClickedFromJs(this.focusedNode.parent);
                    return
                }

                var node = this.getNodeUnderPointer(e, p);
                var isUpdated = false;
                if (node) {
                    // A node has been clicked
                    isUpdated = true;
                    if (node === this.focusedNode && node === this.rootNode) {
                        // ignore click on the anchor node when focused on it
                        isUpdated = false;
                    }
                }

                if (isUpdated) {
                    if (node.depth > this.focusedNode.depth) {
                        // Goes down
                        // --
                        // Do not dive more that one level down.
                        while (node.parent && (node.parent !== this.focusedNode)) {
                            node = node.parent;
                        };
                    } else if (node.depth < this.focusedNode.depth || node.data.nameid === this.focusedNode.data.nameid) {
                        // Goes up
                        // --
                        // go to the parent node
                        node = this.focusedNode.parent;
                    } else if (node.depth === this.focusedNode.depth) {
                        // Equal depth outside
                        // go to the parent node
                        if (node.parent !== this.focusedNode.parent) {
                            // go to the parent node
                            node = this.focusedNode.parent;
                        } else {
                            // Navigate through same depth node
                        }
                    } else {
                        console.warn("click-node-event: this case should not happend, report this")
                    }

                    this.nodeClickedFromJs(node);
                }

            } else if (e.button === 2) {
                // Left click
                //this.sendNodeRightClickFromJs(this.hoveredNode);
            }

            return false;
        };

        // Start a potential node drag (nav/zoom happens on mouseup instead)
        var canvasMouseDownEvent = e => {
            this.avatarHovered = null; // the document pointerdown closed the card (avatars.js)
            if (e.button !== 0 || this.isZooming || this.isFrozen) return false
            this.pressed = true;
            // No drag on touch, the finger belongs to the page scroll (move is in the long-press menu)
            if (e.pointerType === "touch") return false
            var p = this.getPointerCtx(e);
            if (!this.checkIf(p, "InZoomed")) return false
            var node = this.getNodeUnderPointer(e, p);
            if (!node || node === this.rootNode || node === this.focusedNode) {
                // Tree layout: grabbing what is not draggable pans the view, like a map
                if (this.isTree) this.pan = { x: e.clientX, y: e.clientY, vp: this.viewport, moved: false };
                return false
            }
            this.dragCandidate = { node: node, x: e.clientX, y: e.clientY };
            return false
        };

        // Release: either a drop (move the node) or a plain click (navigate)
        var canvasMouseUpEvent = e => {
            // Ignore a release whose press did not start on the canvas (e.g. from the tooltip)
            if (this.isZooming || e.button !== 0 || !this.pressed) return false
            if (this.pan?.moved) {
                this.endDrag();
                return false
            }
            if (!this.isDragging) {
                this.endDrag();
                return nodeClickEvent(e)
            }
            var source = this.dragCandidate.node;
            var target = this.dragTarget;
            this.endDrag();
            if (target) this.sendNodeDraggedFromJs(source, target);
            return false
        };

        // Cancel a drag released outside the canvas
        var documentMouseUpEvent = e => {
            if (this.pressed) this.endDrag();
            return false
        };

        // Arm the drag past the threshold, then track the drop target
        var dragMoveEvent = e => {
            if (!this.isDragging) {
                var d = this.dragCandidate;
                if (Math.abs(e.clientX - d.x) < this.dragThreshold && Math.abs(e.clientY - d.y) < this.dragThreshold) return false
                this.isDragging = true;
                this.clearNodeTooltip();
                this.$canvas.style.cursor = "grabbing";
            }
            var p = this.getPointerCtx(e);
            this.dragTarget = this.getDropTarget(e, p);
            this.drawDragFeedback(p);
            return false
        };

        // Move the view with the pointer past the drag threshold
        var panMoveEvent = e => {
            var { x, y, vp } = this.pan, dx = e.clientX - x, dy = e.clientY - y;
            if (!this.pan.moved) {
                if (Math.abs(dx) < this.dragThreshold && Math.abs(dy) < this.dragThreshold) return false
                this.pan.moved = true;
                // Keep panning when the pointer leaves the canvas
                this.$canvas.setPointerCapture?.(e.pointerId);
                this.clearNodeTooltip();
                this.$canvas.style.cursor = "grabbing";
            }
            var s = this.zoomCtx.scale;
            this.setViewport([vp[0] - dx / s, vp[1] - dy / s, vp[2]]);
            this.drawCanvas();
            return false
        };

        // Tree layout: the wheel zooms around the pointer, like a map (the page does not scroll under it)
        var canvasWheelEvent = e => {
            if (!this.isTree) return
            e.preventDefault();
            if (this.isZooming || this.isFrozen || this.pressed) return
            var [x, y, r] = this.viewport;
            // Pixels, or lines (Firefox)
            var r2 = r * Math.exp(e.deltaY * (e.deltaMode ? 40 : 1) * this.treeWheelSpeed);
            // Bounds widened to the current view: a click may zoom beyond them, the wheel must not jump back
            var lo = Math.min(r, this.treeZoomMax * this.treeZoomFactor * this.treeUnit);
            var hi = Math.max(r, 2 * this.treeZoomFactor * this.rootNode.view.r);
            r2 = Math.min(Math.max(r2, lo), hi);
            // The graph point under the pointer stays under it
            var [gx, gy] = this.graphPoint(this.getPointerCtx(e)), k = r2 / r;
            this.setViewport([gx - (gx - x) * k, gy - (gy - y) * k, r2]);
            this.redrawView();
        };

        // Listen for mouse moves/hoovering on the main canvas
        var canvasMouseMoveEvent = e => {
            if (this.isZooming) return false
            if (this.pan) return panMoveEvent(e)
            if (this.dragCandidate) return dragMoveEvent(e)
            if (this.isFrozen) return false
            var p = this.getPointerCtx(e);
            if (this.hoverAvatar(p)) return false
            var node = this.getNodeUnderPointer(e, p);

            if (node === this.hoveredNode || this.checkIf(p, "InTooltip", this.hoveredNode)) return false
            if (node && this.checkIf(p, "InZoomed"))
                this.drawNodeHover(node, true);
            // Packing: back to the focused node anywhere inside the root disc, undrawn areas included
            else if (this.hoveredNode !== this.focusedNode && (node || !this.isTree && this.nodeContains(this.rootNode, ...this.graphPoint(p)) || this.checkIf(p, "InVoid")))
                this.drawNodeHover(this.focusedNode, true);

            return false
        };

        // Entry uses the same target and handoff rules as movement, without arming a drag.
        var canvasMouseEnterEvent = e => {
            if (this.dragCandidate || this.pan) return false
            return canvasMouseMoveEvent(e)
        };

        // Keep the target while crossing into the tooltip, including outside the canvas bounds.
        var canvasMouseLeaveEvent = e => {
            if (this.avatarHovered) {
                this.avatarHovered = null;
                hideUserCard();
            }
            if (this.isZooming || this.dragCandidate || this.pan || this.isFrozen) return false
            if (this.$tooltip.contains(e.relatedTarget)) return false
            var p = this.getPointerCtx(e);
            if (!this.checkIf(p, "InCanvas") && !this.checkIf(p, "InTooltip", this.hoveredNode) && this.hoveredNode !== this.focusedNode)
                this.drawNodeHover(this.focusedNode, true);
            return false
        };

        // Catch right click context menu (canvas and node tooltip)
        var contextMenuEvent = e => {
            if (this.isZooming || this.tooltipFrame !== null || (this.$tooltip.contains(e.target) && this.$tooltip.inert)) {
                e.preventDefault();
                return false
            }
            if (!this.isFrozen) {
                e.preventDefault();
                // Touch long-press: drop the pending press so the trailing pointerup is not a click
                this.endDrag();
                this.sendNodeRightClickFromJs(this.hoveredNode);
                this.isFrozen = true;
                return false
            } else {
                // does not work well
                e.preventDefault();
                this.isFrozen = false;
                // Simulate on click to close the action panel
                var $c = document.getElementById(this.$tooltip.dataset.eventAction).querySelector(".clickMe");
                if ($c) {
                    $c.click();
                }
                return true
            }
        };

        // Keyboard navigation (canvas is focusable through tabindex)
        var canvasKeyDownEvent = e => {
            if (e.altKey || e.ctrlKey || e.metaKey) return false
            if (this.isZooming) {
                if (this.keyTarget(e.key) !== undefined) e.preventDefault();
                return false
            }
            if (this.isFrozen) return false
            var node = this.keyTarget(e.key);
            if (node === undefined) return false
            e.preventDefault();
            if (node) this.nodeClickedFromJs(node);
            return false
        };

        // Mouse wheel To study
        //canvasMouseWheelEvent =  e => {
        //    if (this.isZooming || this.isFrozen) { return e.preventDefault() }
        //    if (e.deltaY < 0){
        //        // upscroll code
        //        var node = this.getNodeUnderPointer(e);
        //        if (node && node != this.focusedNode) {
        //            e.preventDefault()
        //            nodeClickEvent(e)
        //        }
        //	} else if (e.deltaY > 0) {
        //		// downscroll code
        //        if (this.focusedNode && this.focusedNode.parent) {
        //            e.preventDefault()
        //            var node = this.focusedNode.parent;
        //            this.nodeClickedFromJs(node);
        //        }
        //	}
        //}

        // Canvas button events redirection
        // Review -- Better implementation ?
        var isInCanvasButtons = e => {
            var p = this.getPointerCtx(e);
            var isInButtons = false;
            this.$canvasButtons.childNodes.forEach(o => {
                isInButtons |= this.checkIf(p, 'InButtons', o);
            });
            return isInButtons
        };
        var canvasButtonsDown = e => isInCanvasButtons(e) ? true : canvasMouseDownEvent(e);
        var canvasButtonsUp = e => isInCanvasButtons(e) ? true : canvasMouseUpEvent(e);
        var canvasButtonsMove = e => isInCanvasButtons(e) ? true : canvasMouseMoveEvent(e);

        // Tooltip Clicks
        var tooltipTensionClick = e => {
            if (this.isZooming || this.$tooltip.inert || e.button !== 0) return true
            // A click on the tooltip closes an open menu instead of opening a tension.
            if (this.isFrozen) {
                this.isFrozen = false;
                return false
            }
            this.sendNodeLeftClickFromJs(this.hoveredNode);
            return true
        };
        var tooltipActionClick = e => {
            if (this.isZooming || this.$tooltip.inert || e.button !== 0) return true
            if (e.target.closest(".clickMe")) this.isFrozen = true;
            return true
        };

        // On Resize handle
        var resizeEvent = () => {
            clearTimeout(this.resizeTimer);
            this.resizeTimer = setTimeout(() => this.resizeMe(), this.delta);
        };

        //////////////////////////////////////////////////////////////
        /////////////////////// Initiate /////////////////////////////
        //////////////////////////////////////////////////////////////

        if (!this.graph) return
        console.debug("Orga Canvas Initalization");
        this.isFrozen = false;
        this.endDrag();

        // Keyboard navigation ready on load, unless the user is already in a field
        if (!document.activeElement || document.activeElement === document.body)
            this.$canvas.focus({ preventScroll: true });

        //
        // Event listeners
        //

        var $subTooltipTension = document.getElementById(this.$tooltip.dataset.eventTension);
        var $subTooltipAction = document.getElementById(this.$tooltip.dataset.eventAction);

        // Cleanup old handlers to avoid dragons !
        for (var i = 0; i < this.handlers.length; i++) {
            this.handlers[i][0].removeEventListener(this.handlers[i][1], this.handlers[i][2]);
        }

        this.handlers = [
            // Canvas pointer events (mouse, touch and pen alike)
            [this.$canvas, "pointermove", canvasMouseMoveEvent],
            [this.$canvas, "pointerenter", canvasMouseEnterEvent],
            [this.$canvas, "pointerleave", canvasMouseLeaveEvent],
            [this.$canvas, "pointerdown", canvasMouseDownEvent],
            [this.$canvas, "pointerup", canvasMouseUpEvent],
            [this.$canvas, "pointercancel", documentMouseUpEvent],
            [this.$canvas, "contextmenu", contextMenuEvent],
            [this.$canvas, "keydown", canvasKeyDownEvent],
            [this.$canvas, "wheel", canvasWheelEvent],
            [document, "pointerup", documentMouseUpEvent],
            [window, "resize", resizeEvent],
            // Canvas buttons events
            [this.$canvasButtons, "pointerdown", canvasButtonsDown],
            [this.$canvasButtons, "pointerup", canvasButtonsUp],
            [this.$canvasButtons, "pointermove", canvasButtonsMove],
            // Layout or size metric dropdown item (open/close is done by the global dropdown driver, bulma_drivers.js)
            [this.$canvasMetric, "click", e => {
                var item = e.target.closest(".dropdown-item");
                if (item?.dataset.layout) this.setNodeLayout(item.dataset.layout);
                else if (item) this.setNodeMetric(item.dataset.metric);
            }],
            // Tooltip events
            [$subTooltipTension, "mousedown", tooltipTensionClick],
            [$subTooltipAction, "mousedown", tooltipActionClick],
            [this.$tooltip, "contextmenu", contextMenuEvent],
        ];

        // Setup handlers
        for (var i = 0; i < this.handlers.length; i++) {
            this.handlers[i][0].addEventListener(this.handlers[i][1], this.handlers[i][2]);
        }
        this.observer = new MutationObserver(() => {
            if (!this.isActive()) this.dispose();
        });
        this.observer.observe(document.body, { childList: true, subtree: true });

        //
        // ELM Subscriptions
        //

        if (isInit) {

            // ToggleGrahReverse button
            app.ports.sendToggleGraphReverse.subscribe(e => {
                if (!this.isActive() || !this.graph) return
                if (this.nodeSize === this.nodeSizeTopDown) {
                    this.nodeSize = this.nodeSizeBottomUp;
                } else {
                    this.nodeSize = this.nodeSizeTopDown;
                }

                this.resetGraphPack(this.dataNodes, this.focusedNode.data.nameid);
            });

        }

        //
        // FPS Stats box
        //

        //var stats = new Stats();
        //stats.setMode(0); // 0: fps, 1: ms, 2: mb

        //// align top-left
        //stats.domElement.style.position = 'absolute';
        //stats.domElement.style.left = '0px';
        //stats.domElement.style.top = '0px';
        //document.body.appendChild( stats.domElement );

        return true

    },

};
