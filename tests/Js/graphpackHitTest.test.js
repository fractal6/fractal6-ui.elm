/*
 * Geometric hit-testing of the graphpack canvas (getNodeUnderPointer).
 * Replaces the former hidden-canvas pixel picking, which broke in browsers
 * with canvas fingerprinting protection (e.g. Brave farbling getImageData).
 */

import { GraphPack } from '../../assets/js/graphpack_d3.js';

// Build a d3-hierarchy-like node (only the fields and methods hit-testing reads).
function mkNode(data, x, y, r, depth, children) {
    const n = {
        data, x, y, r, depth,
        ancestors() { const a = []; for (let p = this; p; p = p.parent) a.push(p); return a },
        // Breadth-first, as d3
        descendants() { const q = [this]; for (let i = 0; i < q.length; i++) q.push(...(q[i].children || [])); return q },
    };
    if (children && children.length) {
        n.children = children;
        children.forEach(c => { c.parent = n });
    }
    return n;
}
const circle = (x, y, r, depth, children) => mkNode({ type_: 'Circle' }, x, y, r, depth, children);
const role = (x, y, r, depth, role_type) => mkNode({ type_: 'Role', role_type }, x, y, r, depth);

/*
 * Fixture tree (graph/pack coordinates):
 *
 *   root (100,100 r100 d0)
 *   ├── circleA (60,100 r40 d1)
 *   │   ├── circleC (50,100 r15 d2)
 *   │   │   └── circleD (50,100 r7 d3)
 *   │   │       └── circleE (50,100 r3 d4)
 *   │   └── circleF (85,100 r10 d2)
 *   │       └── circleG (85,100 r4 d3)
 *   └── roleB (150,100 r20 d1, Peer)
 */
function mkGraph() {
    const circleE = circle(50, 100, 3, 4);
    const circleD = circle(50, 100, 7, 3, [circleE]);
    const circleC = circle(50, 100, 15, 2, [circleD]);
    const circleG = circle(85, 100, 4, 3);
    const circleF = circle(85, 100, 10, 2, [circleG]);
    const circleA = circle(60, 100, 40, 1, [circleC, circleF]);
    const roleB = role(150, 100, 20, 1, 'Peer');
    const root = circle(100, 100, 100, 0, [circleA, roleB]);
    return { root, circleA, circleC, circleD, circleE, circleF, circleG, roleB };
}

// GraphPack instance with an identity canvas->graph transform (mouseX == gx),
// at rest: drawn nodes have a positive opacity (1 here, dimming does not matter), the others 0, as startMotion sets them.
function mkGp(g, focus) {
    const gp = Object.create(GraphPack);
    gp.rootNode = g.root;
    gp.focusedNode = focus;
    gp.isTree = false;
    gp.nodes = g.root.descendants();
    const visible = new Set(gp.visibleNodes());
    gp.nodes.forEach(n => { n.opacity = visible.has(n) ? 1 : 0 });
    gp.centerX = 0;
    gp.centerY = 0;
    gp.nodeOffsetY = 0;
    gp.zoomCtx = { centerX: 0, centerY: 0, scale: 1 };
    return gp;
}
const at = (x, y) => ({ mouseX: x, mouseY: y });

describe('getNodeUnderPointer (geometric hit-testing)', () => {
    test('returns undefined outside the root circle', () => {
        const g = mkGraph();
        const gp = mkGp(g, g.root);
        expect(gp.getNodeUnderPointer(null, at(300, 300))).toBeUndefined();
    });

    test('returns the root in a dead zone (no child under pointer)', () => {
        const g = mkGraph();
        const gp = mkGp(g, g.root);
        expect(gp.getNodeUnderPointer(null, at(100, 30))).toBe(g.root);
    });

    test('descends to the deepest drawn circle, capped at focus depth + 3', () => {
        const g = mkGraph();
        const gp = mkGp(g, g.root);
        // circleE (d4) contains the point but is beyond root cap (0 + 3) -> circleD
        expect(gp.getNodeUnderPointer(null, at(50, 100))).toBe(g.circleD);
    });

    test('descends deeper once inside the focused subtree', () => {
        const g = mkGraph();
        const gp = mkGp(g, g.circleC);
        // focus circleC (d2): cap = 5 -> circleE (d4) is reachable
        expect(gp.getNodeUnderPointer(null, at(50, 100))).toBe(g.circleE);
    });

    test('outside the focused subtree, stops at the siblings level (drawn nodes only)', () => {
        const g = mkGraph();
        const gp = mkGp(g, g.circleC);
        // pointer in circleG (d3), child of sibling circleF: only circleF is drawn
        expect(gp.getNodeUnderPointer(null, at(85, 100))).toBe(g.circleF);
    });

    test('never returns a node that is not drawn, even deeper: its drawn ancestor instead', () => {
        const g = mkGraph();
        const gp = mkGp(g, g.circleC);
        g.circleE.opacity = 0;
        expect(gp.getNodeUnderPointer(null, at(50, 100))).toBe(g.circleD);
    });

    test('applies the role rayon factor', () => {
        const g = mkGraph();
        const gp = mkGp(g, g.root);
        const rEff = 20 * GraphPack.rayonFactorRole; // drawn radius of roleB
        expect(gp.getNodeUnderPointer(null, at(150 + rEff - 0.5, 100))).toBe(g.roleB);
        expect(gp.getNodeUnderPointer(null, at(150 + rEff + 0.5, 100))).toBe(g.root);
    });

    test('inverts the zoom transform (pan + scale)', () => {
        const g = mkGraph();
        const gp = mkGp(g, g.root);
        gp.centerX = 500;
        gp.centerY = 300;
        gp.zoomCtx = { centerX: 100, centerY: 100, scale: 2 };
        // graph point (50,100) -> canvas ((50-100)*2+500, (100-100)*2+300)
        expect(gp.getNodeUnderPointer(null, at(400, 300))).toBe(g.circleD);
    });

    test('tree layout: picks any node whatever the focus, dimmed ones included, and nothing in the gaps', () => {
        const deep = role(30, 100, 5, 2, 'Peer');
        const a = circle(60, 100, 10, 1, [deep]);
        const b = role(150, 100, 10, 1, 'Peer');
        const root = circle(100, 100, 10, 0, [a, b]);
        const gp = mkGp({ root }, b);
        gp.isTree = true;
        // Every node is drawn in the tree, those outside the zoomed subtree dimmed
        [root, b].forEach(n => { n.opacity = 1 });
        [a, deep].forEach(n => { n.opacity = GraphPack.dimOpacity });
        expect(gp.getNodeUnderPointer(null, at(31, 101))).toBe(deep);
        expect(gp.getNodeUnderPointer(null, at(100, 100))).toBe(root);
        expect(gp.getNodeUnderPointer(null, at(80, 100))).toBeUndefined();
        expect(gp.getNodeUnderPointer(null, at(159.8, 100))).toBeUndefined(); // role rayon factor
    });

    test('returns undefined when the graph is not initialized', () => {
        const gp = Object.create(GraphPack);
        gp.rootNode = null;
        expect(gp.getNodeUnderPointer(null, at(0, 0))).toBeUndefined();
    });
});

describe('getDropTarget (drag-and-drop move)', () => {
    // Drag circleF (85,100 r10 d2), focused on circleA so its subtree is reachable.
    function mkDrag(g, source) {
        const gp = mkGp(g, g.circleA);
        gp.dragCandidate = { node: source };
        return gp;
    }

    test('accepts another circle', () => {
        const g = mkGraph();
        expect(mkDrag(g, g.circleF).getDropTarget(null, at(50, 100))).toBe(g.circleE);
    });

    test('rejects the current parent', () => {
        const g = mkGraph();
        // pointer in circleA, the parent of circleF
        expect(mkDrag(g, g.circleF).getDropTarget(null, at(30, 100))).toBeNull();
    });

    test('rejects the dragged node itself and its subtree', () => {
        const g = mkGraph();
        expect(mkDrag(g, g.circleC).getDropTarget(null, at(50, 100))).toBeNull();
    });

    test('rejects a role target', () => {
        const g = mkGraph();
        const gp = mkGp(g, g.root);
        gp.dragCandidate = { node: g.circleF };
        expect(gp.getDropTarget(null, at(150, 100))).toBeNull();
    });

    test('rejects a circle that is not drawn (uncle subtree, outside the zoomed circle)', () => {
        const g = mkGraph();
        // focus circleG: drawn are circleA, circleF and circleG. Pointer in the uncle circleC (and
        // its descendants), outside circleF: the drawn circleA is the target, not a hidden circle.
        const gp = mkGp(g, g.circleG);
        gp.dragCandidate = { node: g.circleG };
        expect(gp.getDropTarget(null, at(50, 100))).toBe(g.circleA);
    });

    test('returns null outside the graph', () => {
        const g = mkGraph();
        expect(mkDrag(g, g.circleF).getDropTarget(null, at(300, 300))).toBeNull();
    });
});

describe('keyTarget (keyboard navigation)', () => {
    test('arrows cycle through siblings', () => {
        const g = mkGraph();
        const gp = mkGp(g, g.circleA);
        expect(gp.keyTarget('ArrowRight')).toBe(g.roleB);
        expect(gp.keyTarget('ArrowLeft')).toBe(g.roleB); // wraps around
        gp.focusedNode = g.roleB;
        expect(gp.keyTarget('ArrowRight')).toBe(g.circleA);
    });

    test('down/enter dive into the first child, up/escape/backspace go to the parent', () => {
        const g = mkGraph();
        const gp = mkGp(g, g.circleA);
        expect(gp.keyTarget('ArrowDown')).toBe(g.circleC);
        expect(gp.keyTarget('Enter')).toBe(g.circleC);
        expect(gp.keyTarget('ArrowUp')).toBe(g.root);
        expect(gp.keyTarget('Escape')).toBe(g.root);
        expect(gp.keyTarget('Backspace')).toBe(g.root);
        expect(gp.keyTarget('Home')).toBe(g.root);
    });

    test('nowhere to go yields null, unhandled keys undefined', () => {
        const g = mkGraph();
        const gp = mkGp(g, g.root);
        expect(gp.keyTarget('ArrowUp')).toBeNull();
        expect(gp.keyTarget('ArrowLeft')).toBeNull();
        expect(gp.keyTarget('Home')).toBeNull();
        gp.focusedNode = g.roleB; // leaf
        expect(gp.keyTarget('ArrowDown')).toBeNull();
        expect(gp.keyTarget('a')).toBeUndefined();
    });
});

describe('avatars', () => {
    test('avatar disc hit test on the zoomed node children', () => {
        const g = mkGraph();
        const gp = mkGp(g, g.root);
        gp.zoomedNode = g.root;
        g.roleB.data.first_link = { username: 'bob', avatar: { id: '0x2a' } };
        g.roleB.ctx = { centerX: 150, centerY: 100, rayon: 19, avatar: { x: 150, y: 110, r: 5 } };
        expect(gp.getAvatarUnderPointer(at(153, 113))).toBe(g.roleB);
        expect(gp.getAvatarUnderPointer(at(150, 100))).toBeNull(); // role, off the disc
        gp.motion = {};
        expect(gp.getAvatarUnderPointer(at(150, 110))).toBeNull(); // paused during motion
    });

    test('one redraw for N decoded avatars', () => {
        jest.useFakeTimers();
        const gp = Object.create(GraphPack);
        gp.avatarImages = {};
        gp.avatarFrame = null;
        gp.graph = {};
        gp.isActive = () => true;
        gp.drawCanvas = jest.fn();
        ['a', 'b', 'c'].map(id => gp.avatarImage(id)).forEach(av => av.img.onload());
        expect(gp.avatarImage('a').ok).toBe(true);
        jest.runAllTimers();
        expect(gp.drawCanvas).toHaveBeenCalledTimes(1);
        jest.useRealTimers();
    });
});
