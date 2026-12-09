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
import { hierarchy, packSiblings } from 'd3-hierarchy'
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
        hierarchy, packSiblings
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
    roleColors: {},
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
    userEmoticonBg: "#eeeeff",
    nameColor: "#474747",
    focusCircleColor: "#4a79ac", // blue>"#368ed3"
    focusCircleWidth: 4, // warning, can break stroke with canvas drawing.
    hoverCircleColor: "#555", //  grey-black>"#3f3f3f"
    hoverCircleWidth: 2,
    outsideZoomOpacity: "75",

    // Html element ID
    canvasParentId: "canvasParent",
    canvasId: "canvasOrga",

    // Geometry
    minWidth: 300,
    minHeight: 444,
    width: null,
    height: null,
    mobileSize: null,
    // Nodes/Circles geometry
    centerX: null,
    centerY: null,
    rayon: null,
    zoomCtx: null,
    circlesPadding: 4, // 1.8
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
    minCardsSide: 220, // below that, the in-circle action cards are not shown
    fontsizeCircle_start: 22,
    fontsizeRole_start: 19,
    fontstyleCircle: "Quicksand, Roboto, Ubuntu, Oxygen, sans-serif, fractaleicon", // defaultFontFace (_fonts.scss)

    // Graph fx settings
    motionDuration: 400,
    zoomFactorRoot: 2.02,
    zoomFactorCircle: 2.02,
    zoomFactorRole: 6,
    zoomFactorGuest: 6,
    // rayon size of the node in the canvas
    rayonFactorRole: 0.95,
    // Roles are drawn as rounded diamonds, corners on the packed circle: corner radius relative to it (0: sharp, 1: circle)
    roleCorner: 0.33,
    // Role content is laid out within the diamond inradius (half-side), from (h - c)√2 + c = r
    get roleInradius() { return (1 + this.roleCorner * (Math.SQRT2 - 1)) / Math.SQRT2 },
    rayonFactorGuest: 0.75,
    rayonFactorBot: 1,
    guestSizeDivider: 1,
    // y-axis offset for the top node
    nodeOffsetY: 0,

    // State
    rootNode: null, // The root node of the graph
    focusedNode: null, // The node that has the active focus
    zoomedNode: null, // The node that has is centered
    hoveredNode: null, // The node that is curently hoovered
    hoverGroup: null, // Several nodes highlighted at once (tree menu roles line)
    isFrozen: false, // Hover/tooltip locked on its node while its ActionPanel menu (or a modal from it) is open
    handlers: [],

    // Dragging (move a node by drag-and-drop)
    dragThreshold: 5, // px before a mousedown becomes a drag
    pressed: false, // left button pressed on the canvas
    dragCandidate: null, // {node, x, y} node pressed on, dragged once armed
    dragTarget: null,
    isDragging: false,

    // One motion owns both layout and viewport; node geometry is always the displayed frame.
    ease: d3.easePolyInOut.exponent(3),
    isZooming: false,
    motion: null,
    motionTimer: null,
    viewport: null,
    exitingNodes: [],
    initTimer: null,
    tooltipFrame: null,
    buttonsTimer: null,

    // Avatars (first links of the roles whose names are drawn)
    fileServerUrl: typeof FILE_SERVER_URL !== "undefined" ? FILE_SERVER_URL : "",
    avatarImages: {}, // file id -> {img, ok, mips}
    avatarFrame: null,
    avatarHovered: null, // username whose avatar disc is under the pointer
    // The avatar disc follows the role size, between:
    avatarMinRayon: 12, // kept on smaller roles, where it takes over the diamond
    avatarMaxRayon: 33, // cap on large roles (a focused one)
    avatarRatio: 0.45, // disc radius relative to the diamond inradius, between those bounds (up to ~0.5: the name line)
    observer: null,

    // Resizing
    resizeTimer: null,
    delta: 200,
    userHeight: null, // canvas height set by the user with the resizer grip
    userColWidth: null, // canvas column width set by the user with the resizer grip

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
        // Size metric selector, top left
        this.$canvasMetric.dataset.metric = this.nodeMetric;
        this.$canvasMetric.style.left = offsetLeft + buttonMargin + "px";
        this.$canvasMetric.style.top = offsetTop + buttonMargin + "px";
        this.$canvasMetric.classList.remove("is-invisible");

        this.placeCanvasCards();

        // The tooltip stays hidden until its current node has been positioned.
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

    drawCurrent() {
        if (this.motion) {
            // Radius ordering keeps travelling children and exits above overlapping parents.
            var motion = this.motion;
            if (motion.changingRadii) motion.drawNodes.sort((a, b) => b.r - a.r || a.depth - b.depth);
            for (var n of motion.drawNodes) {
                if (n.opacity <= 0 || n.r <= 0) continue
                this.ctx2d.globalAlpha = n.opacity;
                this.drawNode(n);
            }
            this.ctx2d.globalAlpha = 1;
            this.drawFocusBorder(this.focusedNode);
            this.drawNodeNames(this.zoomedNode);
            return
        }
        // Separator between the opaque nodes and the other.
        var boundary = this.focusedNode;

        // First draw the node above the zoomedNode and their children (opacity)
        this.drawOutside(boundary);

        // Then draw the zoomedNode/focusedNode and descendends
        this.drawInside(boundary);

        // Draw names when zooming in/out
        this.drawNodeNames(this.zoomedNode)
    },

    drawOutside(b) {
        // list of nodes to draw.
        var tree;
        if (b.parent) {
            // No more than X ancestors (more will cause deep node to be to dark...)
            tree = b.parent.ancestors().slice(0, 2).reverse();
            if (b.parent.children) {
                if (this.zoomedNode == this.focusedNode) {
                    tree.push(...b.parent.children.filter(x => x.data.nameid !== b.data.nameid));
                } else {
                    tree.push(...b.parent.children);
                }
            } else {
                tree.push(b.parent);
            }
            // It's slightly faster than .forEach()
            for (var i = 0; i < tree.length; i++) {
                this.drawNode(tree[i], this.outsideZoomOpacity);
            }
        }
    },

    drawInside(b) {
        // list of nodes to draw.
        var tree = b.descendants();
        for (var i = 0; i < tree.length; i++) {
            let d = tree[i].depth - this.focusedNode.depth
            if (d >= 0 && d < 4 || tree[i].depth == 0) {
                this.drawNode(tree[i]);
            }
        }

        this.drawFocusBorder(b);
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

    drawNode(node, opac) {
        var ctx = this.ctx2d;
        var circleColor;

        this.addNodeCtx(node);

        // Get the circle Color
        if (opac && (opac[0] == "#" || !opac.length)) {
            // Given color OR given colorGradient (ot length)
            circleColor = opac;
        } else {
            circleColor = this.getNodeColor(node);
        }

        // Draw node
        ctx.beginPath();
        ctx.fillStyle = circleColor;
        this.outlinePath(ctx, node, node.ctx.centerX, node.ctx.centerY, node.ctx.rayon);
        ctx.fill();
    },

    drawNodeNames(node) {
        var ctx = this.ctx2d;
        var n, opac;
        var defOpac = (node == this.focusedNode)

        if (node.data.children.length > 99) {
            // Do not print names in cercle too many child
            return
        }
        for (var i = 0; i < node.data.children.length; i++) {
            n = node.children[i];
            if (!n.ctx || node.depth !== n.depth - 1) continue
            if (this.motion && (!n.opacity || n.ctx.rayon < 8)) continue
            ctx.globalAlpha = this.motion ? n.opacity : 1;

            // Draw names
            if (defOpac) {
                opac = "ff";
            } else if (n == this.focusedNode) {
                opac = "ad";
            } else {
                opac = "80";
            }
            if (n.data.type_ === NodeType.Circle) {
                this.drawCircleName(n, opac)
                // Unnamed roles one level below: avatar only (their siblings' subtrees aren't drawn when a role is focused)
                if (node === this.focusedNode && n.children) {
                    for (var g of n.children) {
                        if (g.ctx && g.data.type_ !== NodeType.Circle && g.data.first_link && !(this.motion && !g.opacity)) {
                            ctx.globalAlpha = this.motion ? g.opacity : 1;
                            this.drawRoleAvatar(g);
                        }
                    }
                }
            } else {
                this.drawRoleName(n, opac)
            }
        }
        ctx.globalAlpha = 1;
    },

    drawCircleName(node, opac) {
        // Draw circle names.
        var ctx2d = this.ctx2d
        var fontSize = this.fontsizeCircle_start;
        var text, textWidth;

        // @debug ME
        opac = "";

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
        //ctx2d.strokeStyle = "#5e6d6f" + opac;
        ctx2d.fillStyle = this.nameColor + opac;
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

    drawRoleName(node, opac) {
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

        // @debug ME
        opac = "";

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

    // Role (child or grandchild of the zoomed node) whose avatar disc is under the pointer.
    getAvatarUnderPointer(p) {
        var z = this.zoomedNode;
        if (!z?.children || this.motion) return null
        for (var n of z.children) {
            // Grandchildren are only drawn (fresh ctx) when the zoomed node is focused
            for (var m of (z === this.focusedNode && n.children ? [n, ...n.children] : [n])) {
                var a = m.ctx?.avatar;
                if (a && (p.mouseX - a.x) ** 2 + (p.mouseY - a.y) ** 2 <= a.r ** 2) return m
            }
        }
        return null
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
    // Full repaint (instead of the incremental clearNodeHover) keeps the clearing trivial.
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
        var wasDragging = this.isDragging;
        this.pressed = false;
        this.dragCandidate = null;
        this.dragTarget = null;
        this.isDragging = false;
        if (this.$canvas) this.$canvas.style.cursor = "";
        if (wasDragging) {
            this.hoveredNode = null;
            this.drawCanvas();
            this.drawNodeHover(this.focusedNode, false);
        }
    },

    // Clean node hovering
    clearNodeHover() {
        if (this.isZooming || !this.hoveredNode) return

        // Remove the circle border
        var node = this.hoveredNode;
        var w;
        if (node == this.focusedNode) w = this.focusCircleWidth;
        else w = this.hoverCircleWidth;
        this.ctx2d.beginPath();
        this.ctx2d.lineWidth = w * 1.5;
        this.ctx2d.strokeStyle = this.getNodeColor(node.parent || this.rootNode);
        this.outlinePath(this.ctx2d, node, node.ctx.centerX, node.ctx.centerY, node.ctx.rayon, 0.1 + w / 2);
        this.ctx2d.stroke();

        // Fix canvas alteration (text cutted and opacity stacked)
        if (this.focusedNode == this.zoomedNode)
            this.drawInside(this.focusedNode);
        else {
            // Redraw zommed node with the color of its parent.
            //1) This allow opacity color to be consitent !
            var p = this.zoomedNode.parent;
            // First reset the node colors
            this.drawNode(this.zoomedNode, this.backgroundColor);
            //2) Then redraw the inner circle with its parents colors.
            for (var j = 0; j < this.zoomedNode.depth; j++) {
                var color = this.getNodeColor(p);
                this.drawNode(this.zoomedNode, color);
                p = p.parent;
            }

            // Redraw the zommed node before redrawing names
            var tree = [this.zoomedNode, ...this.zoomedNode.children]
            for (var i = 0; i < tree.length; i++) {
                this.drawNode(tree[i], this.outsideZoomOpacity);
            }

            this.drawInside(this.focusedNode);
        }
        this.drawNodeNames(this.zoomedNode);

        // Update context
        this.hoveredNode = null; //@debug: use globCtx
        return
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
        var isTop = node === this.focusedNode && node === this.zoomedNode;
        if (isTop) {
            // below the circle top, raised to overlap the canvas top border
            var hw = (-$tooltip.clientHeight + 2 * R);
            var t = (node.ctx.centerY + offsetTop - (hw / 2 + 33));
        } else {
            // above the circle
            var hw = ($tooltip.clientHeight + 2 * R);
            var t = (node.ctx.centerY + offsetTop - (hw / 2 + 23));
        }

        if (l + tw / 2 - offsetLeft < 0 || offsetLeft + r.width - tw / 2 - l < 0) {
            // the tooltip overflow "too much" outside the canvas. (left/right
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

    visibleNodes() {
        var b = this.focusedNode;
        if (!b) return []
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
                to: { ...node.target, opacity: visible.has(node) ? 1 : 0 },
            });
        });
        tracks.push(...this.exitingNodes.map(node => ({
            node,
            from: { x: node.x, y: node.y, r: node.r, opacity: node.opacity },
            to: { x: node.x, y: node.y, r: 0, opacity: 0 },
        })));
        var z = this.zoomedNode.target;
        var vp = [z.x, z.y, z.r * this.getZoomFactor(this.zoomedNode)];
        var from = this.viewport || vp;
        var interpolate = layout ? t => from.map((v, i) => v + (vp[i] - v) * t) : d3.interpolateZoom(from, vp);
        // Compare displayed geometry, not the request type: zoom may interrupt a reflow.
        tracks.forEach(track => {
            var { from, to } = track;
            track.geometry = from.x !== to.x || from.y !== to.y || from.r !== to.r;
        });
        var changingRadii = tracks.some(({ from, to }) => from.r !== to.r);
        var drawNodes = tracks.map(t => t.node).sort((a, b) => b.r - a.r || a.depth - b.depth);
        var motion = { tracks, drawNodes, changingRadii, interpolate, vp };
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
        var byTensions = this.nodeMetric === "tensions";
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

        // Compute circle packing
        this.gPack = this.packGraph(d3.hierarchy(graph));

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

        // Pointer position in graph (pack) coordinates -- inverse of addNodeCtx.
        var gx = (p.mouseX - this.centerX) / this.zoomCtx.scale + this.zoomCtx.centerX;
        var gy = (p.mouseY - this.centerY - this.nodeOffsetY) / this.zoomCtx.scale + this.zoomCtx.centerY;
        if (!this.nodeContains(this.rootNode, gx, gy)) return undefined

        // Walk down the hierarchy, mirroring what drawCurrent renders: circles are
        // drawn up to 3 levels below the focused node inside its subtree, and only
        // down to the focused node's siblings outside of it.
        var node = this.rootNode;
        var inFocusPath = (node === this.focusedNode);
        while (node.children && node.data.type_ === NodeType.Circle) {
            var next = null;
            for (var i = 0; i < node.children.length; i++) {
                var c = node.children[i];
                if (this.nodeContains(c, gx, gy)) { next = c; break }
            }
            var maxDepth = inFocusPath ? this.focusedNode.depth + 3 : this.focusedNode.depth;
            if (!next || next.depth > maxDepth) break
            node = next;
            if (node === this.focusedNode) inFocusPath = true;
        }
        return node;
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
                var x = p.mouseX - this.zoomedNode.ctx.centerX;
                var y = p.mouseY - this.zoomedNode.ctx.centerY;
                test = x ** 2 + y ** 2 <= (this.zoomedNode.ctx.rayon) ** 2;
                break
            case 'InVoid':
                if (!this.rootNode.ctx) break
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

                this.computeGeometry();
                this.sizeDom();
                this.clearNodeTooltip();
                this.clearCanvasCards();
                this.drawCanvas();
            };

            $h.onpointerup = $h.onpointercancel = () => {
                $h.onpointermove = $h.onpointerup = $h.onpointercancel = null;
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
        this.drawCanvas();
        this.drawButtons();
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
        this.dragCandidate = this.dragTarget = this.hoveredNode = null;
        this.clearContextMenu();
        this.nodes = this.nodesDict = this.graph = this.dataNodes = this.gPack = this.gStats = null;
        this.focusedNode = this.zoomedNode = this.rootNode = null;
        this.viewport = null;
        this.exitingNodes = [];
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
                .then(() => this.isActive() && this.drawCanvas());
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
            if (!node || node === this.rootNode || node === this.focusedNode) return false
            this.dragCandidate = { node: node, x: e.clientX, y: e.clientY };
            return false
        };

        // Release: either a drop (move the node) or a plain click (navigate)
        var canvasMouseUpEvent = e => {
            // Ignore a release whose press did not start on the canvas (e.g. from the tooltip)
            if (this.isZooming || e.button !== 0 || !this.pressed) return false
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

        // Listen for mouse moves/hoovering on the main canvas
        var canvasMouseMoveEvent = e => {
            if (this.isZooming) return false
            if (this.dragCandidate) return dragMoveEvent(e)
            if (this.isFrozen) return false
            var p = this.getPointerCtx(e);
            if (this.hoverAvatar(p)) return false
            var node = this.getNodeUnderPointer(e, p);

            if (node === this.hoveredNode || this.checkIf(p, "InTooltip", this.hoveredNode)) return false
            if (node && this.checkIf(p, "InZoomed"))
                this.drawNodeHover(node, true);
            else if (this.hoveredNode !== this.focusedNode && (node || this.checkIf(p, "InVoid")))
                this.drawNodeHover(this.focusedNode, true);

            return false
        };

        // Entry uses the same target and handoff rules as movement, without arming a drag.
        var canvasMouseEnterEvent = e => {
            if (this.dragCandidate) return false
            return canvasMouseMoveEvent(e)
        };

        // Keep the target while crossing into the tooltip, including outside the canvas bounds.
        var canvasMouseLeaveEvent = e => {
            if (this.avatarHovered) {
                this.avatarHovered = null;
                hideUserCard();
            }
            if (this.isZooming || this.dragCandidate || this.isFrozen) return false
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

        // Prime node.ctx (canvas positions) so hover/focus drawing works before the first zoom.
        this.nodes.forEach(n => this.addNodeCtx(n));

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
            //[this.$canvas, "wheel", contextMenuEvent], // or "scroll" ?
            [document, "pointerup", documentMouseUpEvent],
            [window, "resize", resizeEvent],
            // Canvas buttons events
            [this.$canvasButtons, "pointerdown", canvasButtonsDown],
            [this.$canvasButtons, "pointerup", canvasButtonsUp],
            [this.$canvasButtons, "pointermove", canvasButtonsMove],
            // Size metric dropdown item (open/close is done by the global dropdown driver, bulma_drivers.js)
            [this.$canvasMetric, "click", e => {
                var item = e.target.closest(".dropdown-item");
                if (item) this.setNodeMetric(item.dataset.metric);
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
