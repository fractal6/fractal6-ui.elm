import { timer } from 'd3-timer';
import { GraphPack } from '../../assets/js/graphpack_d3.js';
import { actions, UCTX_KEY } from '../../assets/js/ports.js';

jest.mock('d3-timer', () => ({
    timer: jest.fn(tick => ({ tick, stop: jest.fn() })),
}));

const circle = (nameid, parent) => ({ nameid, name: nameid, type_: 'Circle', parent });
const role = (nameid, parent) => ({ nameid, name: 'Role', type_: 'Role', role_type: 'Peer', parent });
const parent = nameid => ({ nameid });
const tree = nameid => [
    circle('org', null),
    circle('org#a', parent('org')),
    circle('org#b', parent('org')),
    role(nameid, parent(nameid.split('#').slice(0, 2).join('#'))),
];
const geometry = ({ x, y, r }) => ({ x, y, r });
const payload = (data, focusid = 'org', nodeRenames = {}) => ({ data, focusid, nodeRenames });
let graphs, reduced;

function canvasDom() {
    document.body.innerHTML = `
        <div><div id="canvasParent"><canvas id="canvasOrga"></canvas>
            <div id="canvasButtons"></div><div id="canvasResizer"></div>
            <div id="canvasMetric"><button></button><div class="dropdown-menu">
                <button class="dropdown-item" data-layout="pack"></button><button class="dropdown-item" data-layout="tree"></button>
                <button class="dropdown-item" data-metric="children"></button><button class="dropdown-item" data-metric="tensions"></button>
            </div></div>
            <div id="nodeTooltip" data-event-tension="doTension" data-event-action="doAction">
                <span id="doTension"><span></span></span><span id="doAction"></span>
            </div>
        </div></div><div><div id="nextToChart"></div></div>`;
    Object.defineProperty(document.getElementById('canvasParent'), 'offsetWidth', { value: 600 });
    const ctx = Object.fromEntries(['setTransform', 'fillRect', 'beginPath', 'fill', 'stroke', 'setLineDash', 'fillText', 'save', 'restore', 'clip', 'drawImage', 'moveTo', 'lineTo', 'arcTo', 'bezierCurveTo', 'closePath', 'strokeText']
        .map(name => [name, jest.fn()]));
    ctx.measureText = jest.fn(text => ({ width: text.length * 10 }));
    ctx.arc = jest.fn((x, y, r) => {
        if (![x, y, r].every(Number.isFinite) || r < 0) throw new Error('Invalid circle geometry');
    });
    document.getElementById('canvasOrga').getContext = () => ctx;
    document.getElementById('canvasOrga').getBoundingClientRect = () => ({ left: 0, top: 0, width: 600, height: 444 });
    return ctx;
}

function graph(data = tree('org#a#role'), focusid = 'org#a#role') {
    const ctx = canvasDom();
    const gp = Object.create(GraphPack);
    gp.computeCircleColorRange = jest.fn();
    gp.colorCircleRange = Array(8).fill('#cccccc');
    gp.roleColors = { _default_: '#a2b9df' };
    const app = { ports: Object.fromEntries([
        'nodeHoveredFromJs', 'nodeFocusedFromJs', 'nodeClickedFromJs', 'nodeLeftClickedFromJs',
        'nodeRightClickedFromJs', 'nodeDraggedFromJs', 'sendToggleGraphReverse',
    ].map(name => [name, { send: jest.fn(), subscribe: jest.fn() }])) };
    gp.init(app, payload(data, focusid), true);
    graphs.push(gp);
    const session = { gp, isInit: false, qsn: { removeAll: jest.fn(), addAll: jest.fn() } };
    return { gp, ctx, app, session };
}

beforeEach(() => {
    jest.useFakeTimers();
    timer.mockClear();
    graphs = [];
    reduced = false;
    window.matchMedia = jest.fn(() => ({ get matches() { return reduced; } }));
});
afterEach(() => {
    graphs.forEach(gp => gp.dispose());
    localStorage.clear();
    jest.useRealTimers();
});

test.each(['nodeSizeTopDown', 'nodeSizeBottomUp'])('packing order and geometry survive shuffled snapshots with %s', nodeSize => {
    const data = [
        circle('org', null),
        ...['org#a', 'org#b'].map(id => ({ ...circle(id, parent('org')), name: 'Circle' })),
        circle('org#large', parent('org')),
        circle('org#small', parent('org#large')),
        role('org#small#role', parent('org#small')),
        role('org##a', parent('org')),
        role('org##b', parent('org')),
        { ...role('org##c', parent('org')), name: 'Alpha' },
    ];
    const { gp } = graph(data, 'org');
    reduced = true;
    gp.nodeSize = gp[nodeSize];
    gp.resetGraphPack(data, 'org');
    const expected = Object.fromEntries(Object.entries(gp.nodesDict).map(([id, node]) => [id, geometry(node)]));
    const kids = gp.rootNode.children;
    // Circles first, largest first; then roles, ordered by name then nameid.
    expect(kids.map(n => n.data.type_)).toEqual(['Circle', 'Circle', 'Circle', 'Role', 'Role', 'Role']);
    expect(kids.slice(0, 3).map(n => n.r)).toEqual([...kids.slice(0, 3).map(n => n.r)].sort((x, y) => y - x));
    expect(kids.slice(3).map(n => n.data.nameid)).toEqual(['org##c', 'org##a', 'org##b']);
    expect(gp.nodesDict['org#small'].children.map(n => n.data.type_)).toEqual(['Role']);
    for (const snapshot of [[...data].reverse(), [...data.slice(3), ...data.slice(0, 3)]]) {
        gp.resetGraphPack(snapshot, 'org');
        expect(Object.fromEntries(Object.entries(gp.nodesDict).map(([id, node]) => [id, geometry(node)]))).toEqual(expected);
    }
});

test.each([
    ['rounded-hexagon', (dx, dy) => Math.hypot(dx, dy), Math.cos(Math.PI / 6)],
    ['squircle', (dx, dy) => (dx ** 4 + dy ** 4) ** 0.25, 2 ** -0.25],
])('the %s shape packs children inside the drawn shape and fits it to the canvas', (shape, norm, inradius) => {
    const roles = (id, n) => Array.from({ length: n }, (_, i) => role(`${id}#r${i}`, parent(id)));
    const data = [circle('org', null), ...['org#a', 'org#b'].map(id => circle(id, parent('org'))), ...roles('org#a', 5), ...roles('org', 4)];
    const { gp, ctx } = graph(data, 'org');
    const rayon = gp.rayon;
    // Code-level setting (no selector): re-fit and re-pack
    gp.nodeShape = shape;
    gp.computeGeometry();
    gp.packedNodeSize = null;
    gp.resetGraphPack(data, 'org');
    expect(gp.rayon).toBeGreaterThan(rayon); // flat sides no longer waste the canvas margin
    expect(ctx.moveTo).toHaveBeenCalled();
    // Every child circle (hence its inscribed shape) lies within its parent's drawn shape.
    gp.nodes.filter(n => n.parent).forEach(n => {
        const p = n.parent.target, c = n.target;
        expect(norm(c.x - p.x, c.y - p.y) + c.r).toBeLessThanOrEqual(p.r * inradius + 1e-9);
    });
});

test('the tensions metric selector persists and sizes nodes by their accumulated open tensions', () => {
    const roles = (id, n) => Array.from({ length: n }, (_, i) => role(`${id}#r${i}`, parent(id)));
    const open = (node, n) => ({ ...node, n_open_tensions: n });
    const data = [
        open(circle('org', null), 50),
        // Same structure (two roles), tensions on: nothing, the circle itself, one of its roles
        ...['org#none', 'org#own', 'org#role'].flatMap(id => [circle(id, parent('org')), ...roles(id, 2)]),
        // ... and on a sub-circle
        circle('org#deep', parent('org')), ...roles('org#deep', 2), circle('org#sub', parent('org#deep')),
    ].map(n => open(n, n.n_open_tensions || { 'org#own': 6, 'org#role#r0': 6, 'org#sub': 6 }[n.nameid] || 0));
    const { gp, app, session } = graph(data, 'org');
    reduced = true;
    const r = id => gp.nodesDict[id].target.r;
    const geometries = () => Object.fromEntries(Object.entries(gp.nodesDict).map(([id, node]) => [id, geometry(node.target)]));
    const byChildren = geometries();
    expect(r('org#own')).toBeCloseTo(r('org#none'));
    expect(r('org#role#r0')).toBeCloseTo(r('org#role#r1'));

    const menu = document.getElementById('canvasMetric');
    menu.querySelector('[data-metric="tensions"]').click();
    expect(menu.dataset.metric).toBe('tensions');
    expect(localStorage.getItem('graphpack_metric')).toBe('tensions');
    // Tensions grow their receiver and every circle above it, whatever the depth.
    expect(r('org#role#r0')).toBeCloseTo(r('org#role#r1') * Math.sqrt(7));
    expect(r('org#sub') / r('org#none')).toBeCloseTo(r('org#own') / r('org#none'));
    ['org#own', 'org#role', 'org#sub', 'org#deep'].forEach(id => expect(r(id)).toBeGreaterThan(r('org#none') * 1.2));
    expect(r('org#deep')).toBeGreaterThan(r('org#sub'));
    // The root fills the canvas whatever its own count, and children stay inside their parent.
    expect(r('org')).toBe(gp.rayon);
    gp.nodes.filter(n => n.parent).forEach(n => {
        const p = n.parent.target, c = n.target;
        expect(Math.hypot(c.x - p.x, c.y - p.y) + c.r).toBeLessThanOrEqual(p.r + 1e-9);
    });

    // A counter refresh re-packs (it is ignored by the children metric, see the metadata refresh tests)
    const before = r('org#none');
    actions.DRAW_GRAPHPACK(app, session, payload(data.map(n => n.nameid === 'org#none' ? open(n, 20) : n)));
    expect(r('org#none')).toBeGreaterThan(before);
    // ... but not the tree, which ignores the metric: it keeps its nodes and the view the user reached
    const packed = r('org#none');
    menu.querySelector('[data-layout="tree"]').click();
    gp.$canvas.dispatchEvent(new WheelEvent('wheel', { clientX: 100, clientY: 100, deltaY: -100, cancelable: true }));
    const nodes = gp.nodes, places = geometries(), viewport = gp.viewport;
    actions.DRAW_GRAPHPACK(app, session, payload(data.map(n => n.nameid === 'org#none' ? open(n, 40) : n)));
    expect(gp.nodes).toBe(nodes);
    expect(geometries()).toEqual(places);
    expect(gp.viewport).toBe(viewport);
    // The packing is back with the fresh counts
    menu.querySelector('[data-layout="pack"]').click();
    expect(r('org#none')).toBeGreaterThan(packed);

    actions.DRAW_GRAPHPACK(app, session, payload(data));
    menu.querySelector('[data-metric="children"]').click();
    expect(localStorage.getItem('graphpack_metric')).toBe('children');
    expect(geometries()).toEqual(byChildren);
});

test('the tree layout selector persists, spreads the nodes on rings and navigates the focused subtree', () => {
    const roles = (id, n) => Array.from({ length: n }, (_, i) => role(`${id}#r${i}`, parent(id)));
    const data = [
        circle('org', null), ...roles('org', 2),
        ...['org#a', 'org#b', 'org#c'].flatMap(id => [circle(id, parent('org')), ...roles(id, 6)]),
        circle('org#sub', parent('org#a')), ...roles('org#sub', 3),
    ];
    const { gp, app, ctx } = graph(data, 'org');
    reduced = true;
    const menu = document.getElementById('canvasMetric');
    const dist = (a, b) => Math.hypot(a.x - b.x, a.y - b.y);
    // Canvas box of the drawn nodes, which must fit in the canvas
    const drawnBox = nodes => {
        gp.drawCanvas();
        const box = [
            Math.min(...nodes.map(n => n.ctx.centerX - n.ctx.rayon)), Math.min(...nodes.map(n => n.ctx.centerY - n.ctx.rayon)),
            Math.max(...nodes.map(n => n.ctx.centerX + n.ctx.rayon)), Math.max(...nodes.map(n => n.ctx.centerY + n.ctx.rayon)),
        ];
        expect(Math.min(...box.slice(0, 2))).toBeGreaterThanOrEqual(0);
        expect(box[2]).toBeLessThanOrEqual(gp.width);
        expect(box[3]).toBeLessThanOrEqual(gp.height);
        return box
    };
    const pointer = (type, { x, y }) => {
        const s = gp.zoomCtx.scale;
        gp.$canvas.dispatchEvent(new MouseEvent(type, { clientX: (x - gp.zoomCtx.centerX) * s + gp.centerX, clientY: (y - gp.zoomCtx.centerY) * s + gp.centerY, button: 0 }));
    };

    menu.querySelector('[data-layout="tree"]').click();
    expect(menu.dataset.layout).toBe('tree');
    expect(localStorage.getItem('graphpack_layout')).toBe('tree');
    // Nodes never overlap, each one a ring (an ellipse of the canvas aspect) further than its parent.
    const root = gp.rootNode, a = gp.nodesDict['org#a'], b = gp.nodesDict['org#b'];
    const [sx, sy] = [Math.max(gp.width / gp.height, 1), Math.max(gp.height / gp.width, 1)];
    const ring = n => Math.hypot((n.x - root.x) / sx, (n.y - root.y) / sy);
    gp.nodes.forEach((n, i) => gp.nodes.slice(i + 1).forEach(m => expect(dist(n, m)).toBeGreaterThan(n.r + m.r)));
    gp.nodes.forEach(n => {
        if (n.parent) expect(ring(n)).toBeGreaterThan(ring(n.parent));
        gp.nodes.filter(m => m.depth === n.depth).forEach(m => expect(ring(m)).toBeCloseTo(ring(n)));
        expect(n.opacity).toBe(1);
    });
    // The whole tree fits the canvas and fills its height.
    const [, y0, , y1] = drawnBox(gp.nodes);
    expect(y1 - y0).toBeGreaterThan(0.85 * gp.height);
    const scale = gp.zoomCtx.scale;

    // Names go where they fit: the circles first, never over another name nor over a node (small far roles aside).
    ctx.fillText.mockClear();
    ctx.measureText.mockClear();
    gp.drawCanvas();
    // Their widths are measured once, not on every frame
    expect(ctx.measureText).not.toHaveBeenCalled();
    const names = ctx.fillText.mock.calls.map(([text, x, y]) =>
        ({ text, x0: x - text.length * 5, x1: x + text.length * 5, y0: y - gp.fontsizeTree / 2, y1: y + gp.fontsizeTree / 2 }));
    expect(names.map(n => n.text)).toEqual(expect.arrayContaining(['org', 'org#a', 'org#b', 'org#c', 'org#sub']));
    names.forEach((n, i) => {
        names.slice(i + 1).forEach(m => expect(n.x0 >= m.x1 || m.x0 >= n.x1 || n.y0 >= m.y1 || m.y0 >= n.y1).toBe(true));
        gp.nodes.filter(m => m.data.type_ === 'Circle' || m.ctx.rayon >= gp.treeNameMinRayon).forEach(({ ctx: c }) => expect(Math.hypot(c.centerX - Math.max(n.x0, Math.min(c.centerX, n.x1)), c.centerY - Math.max(n.y0, Math.min(c.centerY, n.y1))))
            .toBeGreaterThanOrEqual(c.rayon));
    });

    // The focused node is named too, before the others, on any side but the top one, its tooltip's ('org#sub' lies above its parent).
    for (const id of ['org', 'org#a', 'org#b', 'org#c', 'org#sub']) {
        gp.zoomToNode(id);
        ctx.fillText.mockClear();
        gp.drawCanvas();
        const [text, , y] = ctx.fillText.mock.calls[0];
        expect(text).toBe(id);
        expect(y).toBeGreaterThanOrEqual(gp.focusedNode.ctx.centerY);
    }

    // Focus: the viewport fits the subtree, the rest of the tree stays drawn but dimmed.
    gp.zoomToNode('org#a');
    expect(gp.zoomCtx.scale).toBeGreaterThan(scale);
    drawnBox(a.descendants());
    a.descendants().forEach(n => expect(n.opacity).toBe(1));
    [root, b, ...b.children].forEach(n => expect(n.opacity).toBe(gp.dimOpacity));

    // The hover stays on its node across the gaps.
    const gap = { x: (a.x + a.children[0].x) / 2, y: (a.y + a.children[0].y) / 2 };
    pointer('pointermove', b);
    pointer('pointermove', gap);
    expect(gp.hoveredNode).toBe(b);
    // Any node is one click away; the focused one and the background lead to the parent.
    for (const [point, target] of [[b, 'org#b'], [gap, 'org'], [gp.nodesDict['org#sub'], 'org#sub'], [a, 'org']]) {
        pointer('pointerdown', point);
        pointer('pointerup', point);
        expect(app.ports.nodeClickedFromJs.send).toHaveBeenLastCalledWith(target);
    }

    // Back to the packing: children are enclosed in their parent again.
    menu.querySelector('[data-layout="pack"]').click();
    expect(gp.isTree).toBe(false);
    gp.nodes.filter(n => n.parent).forEach(n => expect(dist(n, n.parent) + n.r).toBeLessThanOrEqual(n.parent.r + 1e-9));
});

test('the tree layout zooms with the wheel around the pointer, pans by its background and follows the canvas aspect', () => {
    const roles = (id, n) => Array.from({ length: n }, (_, i) => role(`${id}#r${i}`, parent(id)));
    const data = [circle('org', null), ...['org#a', 'org#b'].flatMap(id => [circle(id, parent('org')), ...roles(id, 4)])];
    const { gp, app, ctx } = graph(data, 'org');
    reduced = true;
    document.querySelector('#canvasMetric [data-layout="tree"]').click();
    const canvas = gp.$canvas, root = gp.rootNode, a = gp.nodesDict['org#a'];
    const texts = () => ctx.fillText.mock.calls.map(([text]) => text);
    const screen = n => (gp.drawCanvas(), [n.ctx.centerX, n.ctx.centerY]);
    const ptr = (type, x, y) => canvas.dispatchEvent(new MouseEvent(type, { clientX: x, clientY: y, button: 0 }));
    const wheel = (x, y, deltaY) => {
        const e = new WheelEvent('wheel', { clientX: x, clientY: y, deltaY, cancelable: true });
        canvas.dispatchEvent(e);
        return e
    };
    const fitted = [...gp.viewport];

    // Grabbing the background pans the view, without navigating
    const [rx, ry] = screen(root);
    expect(gp.getNodeUnderPointer(null, { mouseX: 2, mouseY: 2 })).toBeUndefined();
    ctx.fillText.mockClear();
    gp.drawCanvas();
    const atRest = ctx.fillText.mock.calls.map(([text, x, y]) => [text, x + 30, y + 20]);
    expect(texts()).toContain('Role');
    ptr('pointerdown', 2, 2);
    ctx.fillText.mockClear();
    ptr('pointermove', 32, 22);
    // ... the names, the far ones too, keep their side and follow their node meanwhile
    expect(ctx.fillText.mock.calls.map(([text, x, y]) => [text, x, y])).toEqual(atRest.map(([text, x, y]) => [text, expect.closeTo(x), expect.closeTo(y)]));
    ptr('pointerup', 32, 22);
    expect(screen(root)[0]).toBeCloseTo(rx + 30);
    expect(screen(root)[1]).toBeCloseTo(ry + 20);
    expect(app.ports.nodeClickedFromJs.send).not.toHaveBeenCalled();
    // At the root, a background click fits the view back
    ptr('pointerdown', 2, 2);
    ptr('pointerup', 2, 2);
    expect(gp.viewport).toEqual(fitted);
    // ... and starts no motion when it already is
    app.ports.nodeHoveredFromJs.send.mockClear();
    ptr('pointerdown', 2, 2);
    ptr('pointerup', 2, 2);
    expect(app.ports.nodeHoveredFromJs.send).not.toHaveBeenCalled();

    // The wheel zooms around the pointer and does not scroll the page
    const [ax, ay] = screen(a), ar = a.ctx.rayon, unit = () => a.ctx.rayon * gp.treeUnit / a.r;
    expect(wheel(ax, ay, -100).defaultPrevented).toBe(true);
    expect(screen(a)[0]).toBeCloseTo(ax);
    expect(screen(a)[1]).toBeCloseTo(ay);
    expect(a.ctx.rayon).toBeGreaterThan(ar);
    // ... within bounds: a circle node, the whole tree at half its fitted size
    for (let i = 0; i < 50; i++) wheel(ax, ay, -100);
    expect(unit()).toBeCloseTo(2 * gp.rayon / (gp.treeZoomMax * gp.treeZoomFactor));
    for (let i = 0; i < 100; i++) wheel(ax, ay, 100);
    expect(gp.viewport[2]).toBeCloseTo(2 * fitted[2]);

    // A resize leaving the canvas shape as is keeps the layout and the view
    const view = [...gp.viewport], places = gp.nodes.map(geometry);
    gp.resizeMe();
    expect(gp.viewport).toEqual(view);
    expect(gp.nodes.map(geometry)).toEqual(places);
    // A taller canvas re-lays the rings out to its aspect
    const span = () => [Math.max(...gp.nodes.map(n => n.x)) - Math.min(...gp.nodes.map(n => n.x)), Math.max(...gp.nodes.map(n => n.y)) - Math.min(...gp.nodes.map(n => n.y))];
    expect(span()[0]).toBeGreaterThan(span()[1]);
    gp.userHeight = 1200;
    // ... the names following their node meanwhile, instead of blinking
    reduced = false;
    ctx.fillText.mockClear();
    gp.drawCanvas();
    const named = texts().length;
    ctx.fillText.mockClear();
    gp.resizeMe();
    expect(gp.motion.keepNames).toBe(true);
    expect(texts().length).toBe(named);
    gp.stepMotion(1);
    expect(gp.motion).toBeNull();
    expect(span()[1]).toBeGreaterThan(span()[0]);
});

test('the tree layout keeps the names of a focus change that neither moves nor zooms the view', () => {
    const roles = (id, n) => Array.from({ length: n }, (_, i) => role(`${id}#r${i}`, parent(id)));
    const data = [circle('org', null), ...roles('org', 2), ...['org#a', 'org#b'].flatMap(id => [circle(id, parent('org')), ...roles(id, 4)])];
    const { gp, ctx } = graph(data, 'org');
    reduced = true;
    document.querySelector('#canvasMetric [data-layout="tree"]').click();
    reduced = false;
    const texts = () => ctx.fillText.mock.calls.map(([text]) => text).sort();
    ctx.fillText.mockClear();
    gp.drawCanvas();
    const atRest = texts();
    expect(atRest).toContain('Role');
    // A role of the zoomed node: same view, same nodes
    ctx.fillText.mockClear();
    gp.zoomToNode('org#r0');
    expect(gp.motion.keepNames).toBe(true);
    expect(texts()).toEqual(atRest);
    gp.stepMotion(1);
    // A circle: the view zooms on it, only its children and itself are named meanwhile
    gp.zoomToNode('org#a');
    expect(gp.motion.keepNames).toBe(false);
    gp.stepMotion(1);
});

test('the tree layout cuts the long names at the whole tree view, less as the view zooms in', () => {
    const name = 'Infrastructure and ops';
    const data = [
        circle('org', null), circle('org#a', parent('org')), circle('org#b', parent('org')),
        circle('org#sub', parent('org#a')), { ...circle('org#long', parent('org#sub')), name },
    ];
    const { gp, ctx } = graph(data, 'org');
    reduced = true;
    gp.setNodeLayout('tree');
    const drawn = () => {
        ctx.fillText.mockClear();
        gp.drawCanvas();
        return ctx.fillText.mock.calls.map(([text]) => text).find(text => text.startsWith('Infra'))
    };
    const zoom = () => gp.rootNode.view.r * gp.treeZoomFactor / gp.viewport[2];

    expect(zoom()).toBeCloseTo(1);
    expect(drawn()).toBe('Infrastruct…');
    // The longer cut does not fit yet (canvas edge): the whole tree one stands in, before the abbreviation
    gp.zoomToNode('org#a');
    expect(zoom()).toBeGreaterThan(1);
    expect(drawn()).toBe('Infrastruct…');
    gp.zoomToNode('org#sub');
    expect(drawn()).toBe(name);
});

test('the tree layout grows the circles with their content into the room around them, the other nodes keep their type size', () => {
    const roles = (id, n) => Array.from({ length: n }, (_, i) => role(`${id}#r${i}`, parent(id)));
    const subs = id => [`${id}s0`, `${id}s1`].flatMap(s => [circle(s, parent(id)), ...roles(s, 4)]);
    const big = [circle('org', null), circle('org#empty', parent('org')),
        ...Array.from({ length: 8 }, (_, i) => `org#c${i}`).flatMap(id => [circle(id, parent('org')), ...subs(id), ...roles(id, 8)])];
    const small = [circle('org', null), ...roles('org', 2), ...['org#a', 'org#b'].flatMap(id => [circle(id, parent('org')), ...roles(id, 3)])];
    const tree = data => {
        const { gp } = graph(data, 'org');
        reduced = true;
        gp.setNodeLayout('tree');
        return gp
    };
    // Wanted radius: logarithmic in the number of nodes, capped
    const log = n => 1 + gp.treeCircleGrowth * Math.log(n.descendants().length);
    const wanted = n => Math.min(log(n), gp.treeCircleMax);

    let gp = tree(big);
    const unit = gp.treeUnit, gap = gp.treeGap * unit;
    gp.nodes.forEach((n, i) => gp.nodes.slice(i + 1).forEach(m => expect(Math.hypot(n.x - m.x, n.y - m.y)).toBeGreaterThanOrEqual(n.r + m.r + gap - 1e-9)));
    gp.nodes.forEach(n => {
        if (n.children) {
            // None is left without room (the last circle of the root is next to a leaf), never beyond its content nor its parent
            expect(n.r).toBeGreaterThan(1.2 * unit);
            expect(n.r).toBeLessThanOrEqual(Math.min(wanted(n) * unit, n.parent?.r ?? Infinity) + 1e-9);
        } else expect(n.r).toBeCloseTo(n.data.type_ === 'Circle' ? unit : gp.treeRoleRayon * unit);
    });
    // The root has all the room it wants, which is the cap (3.5 units for 154 nodes otherwise); so do its
    // circles, the one next to a leaf nearly.
    expect(log(gp.rootNode)).toBeGreaterThan(gp.treeCircleMax);
    expect(gp.rootNode.r).toBeCloseTo(gp.treeCircleMax * unit);
    gp.rootNode.children.filter(n => n.children).forEach(n => expect(n.r).toBeGreaterThan(0.75 * wanted(n) * unit));
    // ... and the whole tree still fits the canvas
    gp.drawCanvas();
    gp.nodes.forEach(({ ctx: c }) => {
        expect(Math.min(c.centerX, c.centerY) - c.rayon).toBeGreaterThanOrEqual(0);
        expect(c.centerX + c.rayon).toBeLessThanOrEqual(gp.width);
        expect(c.centerY + c.rayon).toBeLessThanOrEqual(gp.height);
    });

    // A small org has no room to spare: its circles stay close to the others
    gp = tree(small);
    gp.nodes.filter(n => n.children).forEach(n => expect(n.r).toBeLessThan(1.5 * gp.treeUnit));
});

test('a bare root stays packed without the display selector, until it gets a role or a circle', () => {
    const bare = [circle('org', null), ...['Guest', 'Pending', 'Retired'].map(t => ({ ...role(`org#${t}`, parent('org')), role_type: t }))];
    const { gp } = graph([circle('org', null)], 'org');
    reduced = true;
    const menu = document.getElementById('canvasMetric');
    const hidden = () => menu.classList.contains('is-invisible');
    gp.setNodeLayout('tree'); // as kept from another org
    expect(gp.isTree).toBe(false);
    expect(gp.rootNode.r).toBe(gp.rayon);
    expect(hidden()).toBe(true);
    // Membership roles do not count, and placing the buttons does not reveal it
    gp.resetGraphPack(bare, 'org');
    gp.drawButtons();
    expect(gp.isTree).toBe(false);
    expect(hidden()).toBe(true);
    // A circle counts
    gp.resetGraphPack([...bare, circle('org#a', parent('org'))], 'org');
    expect(gp.isTree).toBe(true);
    expect(hidden()).toBe(false);
    gp.resetGraphPack(bare, 'org');
    expect(hidden()).toBe(true);
    // A role brings the kept layout and the selector as well, once the buttons are placed
    gp.$canvasButtons.classList.add('is-invisible');
    gp.resetGraphPack([...bare, role('org#role', parent('org'))], 'org');
    expect(gp.isTree).toBe(true);
    expect(hidden()).toBe(true);
    gp.drawButtons();
    expect(hidden()).toBe(false);
    gp.resetGraphPack(bare, 'org');
    expect(gp.isTree).toBe(false);
    expect(hidden()).toBe(true);
    expect(gp.nodeLayout).toBe('tree');
});

test('sparse circles share a minimum footprint, and sizing ignores names', () => {
    const bot = (nameid, p) => ({ ...role(nameid, p), role_type: 'Bot' });
    const roles = (id, n) => Array.from({ length: n }, (_, i) => role(`${id}#r${i}`, parent(id)));
    const data = [
        circle('org', null),
        ...['org#e', 'org#1', 'org#2', 'org#3', 'org#m'].map(id => circle(id, parent('org'))),
        ...roles('org#1', 1), ...roles('org#2', 2), ...roles('org#3', 3),
        ...roles('org#m', 3), ...[1, 2, 3].map(i => bot(`org#m#b${i}`, parent('org#m'))),
    ];
    const { gp } = graph(data, 'org');
    const r = id => gp.nodesDict[id].target.r;
    // Empty, one role and two roles all get the two-role footprint; a third role grows it.
    expect(r('org#1')).toBeCloseTo(r('org#e'));
    expect(r('org#2')).toBeCloseTo(r('org#e'));
    expect(r('org#3')).toBeGreaterThan(r('org#e'));
    const mixed = r('org#m');
    // Siblings pack by size, so renaming a role cannot reorder or reshape its circle.
    gp.resetGraphPack(data.map(n => n.nameid === 'org#m#r0' ? { ...n, name: 'Zzz' } : n), 'org');
    expect(gp.nodesDict['org#m'].children.map(n => n.data.role_type))
        .toEqual(['Peer', 'Peer', 'Peer', 'Bot', 'Bot', 'Bot']);
    expect(r('org#m')).toBeCloseTo(mixed);
});

test('redraw maps renamed focus and starts at displayed geometry, without leaking the map', () => {
    const { gp, app, session } = graph();
    const old = geometry(gp.focusedNode);
    const viewport = [...gp.viewport];
    const moved = tree('org#b#role');
    actions.DRAW_GRAPHPACK(app, session, payload(moved, '', { 'org#a#role': 'org#b#role' }));
    expect(gp.focusedNode.data.nameid).toBe('org#b#role');
    expect(gp.nodesDict['org#a#role']).toBeUndefined();
    expect(geometry(gp.focusedNode)).toEqual(old);
    expect(gp.viewport).toEqual(viewport);
    expect(gp.exitingNodes).toEqual([]);
    const tracks = gp.motion.tracks;
    const targetViewport = gp.motion.vp;
    const motionTimer = gp.motionTimer;
    motionTimer.tick(200);
    tracks.forEach(({ node, from, to }) => {
        for (const key of ['x', 'y', 'r']) expect(node[key]).toBeCloseTo((from[key] + to[key]) / 2);
    });
    gp.viewport.forEach((v, i) => expect(v).toBeCloseTo((viewport[i] + targetViewport[i]) / 2));
    motionTimer.tick(400);
    expect(gp.motion).toBeNull();
    expect(gp.motionTimer).toBeNull();
    expect(motionTimer.stop).toHaveBeenCalled();
    tracks.forEach(({ node, to }) => expect(geometry(node)).toEqual(geometry(to)));
    expect(gp.viewport).toEqual(targetViewport);

    actions.DRAW_GRAPHPACK(app, session, payload([...moved, role('org#a#role', parent('org#a'))]));
    expect(gp.focusedNode.data.nameid).toBe('org#b#role');
    const hidden = gp.nodesDict['org#a#role'];
    expect(hidden.opacity).toBe(0);
    expect(geometry(hidden)).toEqual(hidden.target);
    expect(gp.motion.tracks.some(t => t.node === hidden)).toBe(false);
    expect(session.qsn.addAll).toHaveBeenCalledWith(gp.dataNodes);
});

test('a moved circle and descendants retain geometry while both parents reflow', () => {
    const data = [
        ...tree('org#a#role'),
        circle('org#moving', parent('org#a')),
        role('org#moving#child', parent('org#moving')),
    ];
    const { gp, app, session } = graph(data, 'org');
    const before = Object.fromEntries(Object.entries(gp.nodesDict).map(([id, node]) => [id, geometry(node)]));
    const moved = data.map(n => n.nameid === 'org#moving' ? { ...n, parent: parent('org#b') } : n);
    actions.DRAW_GRAPHPACK(app, session, payload(moved, '', {
        'org#moving': 'org#moving', 'org#moving#child': 'org#moving#child',
    }));
    for (const id of ['org#a', 'org#b', 'org#moving', 'org#moving#child']) {
        expect(geometry(gp.nodesDict[id])).toEqual(before[id]);
        expect(gp.nodesDict[id].target).not.toEqual(before[id]);
    }
    expect(gp.exitingNodes).toEqual([]);
    gp.motionTimer.tick(400);
    for (const node of Object.values(gp.nodesDict)) expect(geometry(node)).toEqual(node.target);
});

test('entries grow and exits shrink/fade outside the live hierarchy, including interruptions', () => {
    const { gp, app, session } = graph(tree('org#a#role'), 'org');
    const removed = gp.nodesDict['org#a#role'];
    const radius = removed.r;
    const data = tree('org#b#new');
    actions.DRAW_GRAPHPACK(app, session, payload(data));
    expect(gp.nodesDict['org#a#role']).toBeUndefined();
    expect(gp.exitingNodes).toEqual([removed]);
    expect(gp.nodesDict['org#b#new'].r).toBe(0);
    gp.motionTimer.tick(200);
    expect(removed.r).toBeCloseTo(radius / 2);
    expect(removed.opacity).toBe(0.5);
    const displayed = geometry(gp.nodesDict['org#b#new']);
    const oldTimer = gp.motionTimer;
    actions.DRAW_GRAPHPACK(app, session, payload([...data, circle('org#extra', parent('org'))]));
    expect(oldTimer.stop).toHaveBeenCalled();
    expect(gp.exitingNodes).toEqual([removed]);
    expect(removed.r).toBeCloseTo(radius / 2);
    expect(removed.opacity).toBe(0.5);
    expect(geometry(gp.nodesDict['org#b#new'])).toEqual(displayed);
    oldTimer.tick(400); // Even a stale queued callback cannot advance the replacement motion.
    expect(geometry(gp.nodesDict['org#b#new'])).toEqual(displayed);
    gp.motionTimer.tick(400);
    expect(gp.exitingNodes).toEqual([]);
    expect(removed.r).toBe(0);
    expect(removed.opacity).toBe(0);
});

test('zoom interrupts layout and exits from the displayed frame; resize does not reset either', () => {
    const { gp, app, session } = graph(tree('org#a#role'), 'org');
    const removed = gp.nodesDict['org#a#role'];
    actions.DRAW_GRAPHPACK(app, session, payload([
        ...gp.dataNodes.filter(n => n.type_ !== 'Role'), circle('org#extra', parent('org')),
    ]));
    gp.motionTimer.tick(150);
    const viewport = [...gp.viewport];
    const oldTimer = gp.motionTimer;
    const nodes = [...Object.values(gp.nodesDict), removed].map(node => [node, geometry(node)]);
    const opacity = removed.opacity;
    gp.zoomToNode('org#a');
    expect(oldTimer.stop).toHaveBeenCalled();
    expect(gp.viewport).toEqual(viewport);
    nodes.forEach(([node, before]) => expect(geometry(node)).toEqual(before));
    expect(gp.motion.changingRadii).toBe(true);
    expect(gp.motion.tracks.find(t => t.node === removed).geometry).toBe(true);
    const newTimer = gp.motionTimer;
    gp.resizeMe();
    expect(gp.motionTimer).toBe(newTimer);
    expect(gp.viewport).toEqual(viewport);
    newTimer.tick(200);
    gp.motion.tracks.forEach(({ node, from, to }) => {
        for (const key of ['x', 'y', 'r']) expect(node[key]).toBeCloseTo((from[key] + to[key]) / 2);
    });
    expect(removed.opacity).toBeCloseTo(opacity / 2);
    newTimer.tick(400);
    Object.values(gp.nodesDict).forEach(node => expect(geometry(node)).toEqual(node.target));
    expect(removed.r).toBe(0);
    expect(removed.opacity).toBe(0);
    expect(gp.exitingNodes).toEqual([]);
    expect(gp.zoomCtx.centerX).toBe(gp.zoomedNode.x);
    expect(gp.zoomCtx.centerY).toBe(gp.zoomedNode.y);
});

test('motion caches the old/new visible union and immediately settles nodes outside it', () => {
    const data = [circle('org', null)];
    for (let i = 1; i < 127; i++)
        data.push(circle(`org#n${i}`, parent(i < 3 ? 'org' : `org#n${Math.floor((i - 1) / 2)}`)));
    const { gp, app, session } = graph(data, 'org#n7');
    const before = gp.visibleNodes().map(n => n.data.nameid);
    actions.DRAW_GRAPHPACK(app, session, payload([...data, role('org#n126#new', parent('org#n126'))]));
    gp.zoomToNode('org#n15');
    const visible = new Set([...before, ...gp.visibleNodes().map(n => n.data.nameid)]);
    const { tracks, drawNodes } = gp.motion;
    expect(new Set(tracks.map(t => t.node.data.nameid))).toEqual(visible);
    expect(new Set(drawNodes)).toEqual(new Set(tracks.map(t => t.node)));
    expect(tracks.length).toBeLessThan(gp.nodes.length / 2);
    const hidden = Object.values(gp.nodesDict).filter(n => !visible.has(n.data.nameid));
    expect(hidden).toContain(gp.nodesDict['org#n126#new']);
    hidden.forEach(n => {
        expect(geometry(n)).toEqual(n.target);
        expect(n.opacity).toBe(0);
        expect(n.ctx).toBeNull();
        Object.freeze(n); // Frame updates must not touch nodes outside the cached visible set.
    });
    gp.motionTimer.tick(200);
    expect(gp.motion.drawNodes).toBe(drawNodes);
    gp.motionTimer.tick(400);
});

test('static zoom keeps geometry untouched, fades only outside the zoomed subtree and reuses its sorted draw list', () => {
    const { gp } = graph(tree('org#a#role'), 'org');
    gp.zoomToNode('org#a');
    const { tracks, drawNodes, changingRadii } = gp.motion;
    expect(changingRadii).toBe(false);
    expect(tracks.every(t => !t.geometry)).toBe(true);
    expect(drawNodes.map(n => n.r)).toEqual(drawNodes.map(n => n.r).sort((a, b) => b - a));
    const sort = jest.spyOn(drawNodes, 'sort');
    const a = gp.nodesDict['org#a'];
    tracks.forEach(({ node }) => {
        const keys = node.ancestors().includes(a) ? ['x', 'y', 'r', 'opacity'] : ['x', 'y', 'r'];
        for (const key of keys) Object.defineProperty(node, key, { writable: false });
    });
    const roleNode = gp.nodesDict['org#a#role'];
    const ctx = roleNode.ctx;
    gp.motionTimer.tick(200);
    expect(gp.motion.drawNodes).toBe(drawNodes);
    expect(roleNode.ctx).not.toEqual(ctx);
    expect(roleNode.ctx.rayon).toBeCloseTo(gp.nodeRayon(roleNode) * gp.zoomCtx.scale);
    gp.motionTimer.tick(400);
    expect(sort).not.toHaveBeenCalled();
    expect(gp.getNodeUnderPointer(null, {
        mouseX: roleNode.ctx.centerX, mouseY: roleNode.ctx.centerY,
    })).toBe(roleNode);
});

test('changing radii remain sorted each frame when their ordering crosses', () => {
    const crowded = [...tree('org#a#role'), ...[1, 2, 3].map(i => role(`org#b#r${i}`, parent('org#b')))];
    const { gp } = graph(crowded, 'org');
    const a = gp.nodesDict['org#b'], b = gp.nodesDict['org#a'];
    expect(a.r).toBeGreaterThan(b.r);
    a.target = { ...a.target, r: b.r / 2 };
    b.target = { ...b.target, r: a.r * 2 };
    gp.startMotion(true);
    expect(gp.motion.changingRadii).toBe(true);
    const draw = jest.spyOn(gp, 'drawNode');
    for (const elapsed of [100, 300]) {
        draw.mockClear();
        gp.motionTimer.tick(elapsed);
        const drawn = draw.mock.calls.map(([node]) => node);
        expect(drawn.indexOf(a) < drawn.indexOf(b)).toBe(a.r > b.r);
    }
    expect(a.r).toBeLessThan(b.r);
});

test('moving a visible subtree beyond the new depth cap fades it rather than dropping it mid-flight', () => {
    const data = [
        ...tree('org#a#role'),
        circle('org#deep', parent('org#b')),
        circle('org#deeper', parent('org#deep')),
    ];
    const { gp, app, session } = graph(data, 'org');
    const moved = data.map(n => n.nameid === 'org#a' ? { ...n, parent: parent('org#deeper') } : n);
    actions.DRAW_GRAPHPACK(app, session, payload(moved, '', { 'org#a': 'org#a', 'org#a#role': 'org#a#role' }));
    const child = gp.nodesDict['org#a#role'];
    expect(gp.visibleNodes()).not.toContain(child);
    expect(child.opacity).toBe(1);
    gp.motionTimer.tick(200);
    expect(child.opacity).toBe(0.5);
    const draw = jest.spyOn(gp, 'drawNode');
    gp.drawCanvas();
    const drawn = draw.mock.calls.map(([node]) => node);
    expect(drawn).toContain(child);
    expect(drawn.indexOf(gp.rootNode)).toBeLessThan(drawn.indexOf(child));
    gp.motionTimer.tick(400);
    expect(child.opacity).toBe(0);
});

test.each([
    // A circle: its subtree is opaque down to 3 levels; its parent, grandparent and siblings are dimmed
    ['org#b', ['org#b', 'org#b#role', 'org#c', 'org#d', 'org#e'], ['org', 'org#a', 'org#a#role', 'org#s']],
    // A leaf: the view zooms on its parent, opaque with its children; only the grandparent is dimmed
    ['org#b#role', ['org#b', 'org#b#role', 'org#c'], ['org#a']],
])('packing at rest, %s focused: the nodes outside the zoomed subtree are dimmed, the others painted with their opacity', (focusid, opaque, dimmed) => {
    const data = [
        circle('org', null), circle('org#z', parent('org')),
        circle('org#a', parent('org')), role('org#a#role', parent('org#a')),
        circle('org#s', parent('org#a')), role('org#s#role', parent('org#s')),
        circle('org#b', parent('org#a')), role('org#b#role', parent('org#b')),
        circle('org#c', parent('org#b')), circle('org#d', parent('org#c')), circle('org#e', parent('org#d')), circle('org#f', parent('org#e')),
    ];
    const { gp, ctx } = graph(data, 'org');
    reduced = true;
    gp.zoomToNode(focusid);
    const opacity = id => opaque.includes(id) ? 1 : dimmed.includes(id) ? gp.dimOpacity : 0;
    const ids = gp.nodes.map(n => n.data.nameid);
    expect(gp.nodes.map(n => [n.data.nameid, n.opacity])).toEqual(ids.map(id => [id, opacity(id)]));
    // Each drawn node is filled with its opacity, parents first; the hidden ones are not drawn
    const fills = [], drawNode = gp.drawNode;
    gp.drawNode = function (n) {
        fills.push([n.data.nameid, ctx.globalAlpha]);
        drawNode.call(this, n);
    };
    gp.drawCanvas();
    expect(fills).toEqual(ids.filter(id => opacity(id) > 0).map(id => [id, opacity(id)]));
});

test('reduced motion applies exact layout and zoom endpoints synchronously, also when changed mid-flight', () => {
    const { gp, app, session } = graph(tree('org#a#role'), 'org');
    reduced = true;
    actions.DRAW_GRAPHPACK(app, session, payload([...gp.dataNodes, circle('org#extra', parent('org'))]));
    gp.zoomToNode('org#a');
    expect(timer).not.toHaveBeenCalled();
    expect(gp.isZooming).toBe(false);
    expect(gp.viewport[0]).toBe(gp.zoomedNode.x);
    Object.values(gp.nodesDict).forEach(n => expect(geometry(n)).toEqual(n.target));
    reduced = false;
    gp.zoomToNode('org');
    const active = gp.motionTimer;
    reduced = true;
    active.tick(1);
    expect(active.stop).toHaveBeenCalled();
    expect(gp.motion).toBeNull();
});

test('small owned roles never draw a negative dashed-border radius', () => {
    localStorage.setItem(UCTX_KEY, JSON.stringify({ username: 'alice' }));
    const data = tree('org#a#role').map(n => n.type_ === 'Role' ? { ...n, first_link: { username: 'alice' } } : n);
    const { gp, app, session, ctx } = graph(data, 'org');
    actions.DRAW_GRAPHPACK(app, session, payload(data.filter(n => n.type_ !== 'Role')));
    gp.motionTimer.tick(390);
    expect(gp.exitingNodes[0].r * gp.zoomCtx.scale).toBeLessThan(1);
    expect(() => gp.drawCanvas()).not.toThrow();
    expect(ctx.arc).toHaveBeenCalled();
});

test('reflow clears delayed tooltip/drag state and blocks pointer, menu, tooltip and keyboard actions', () => {
    const { gp, app, session } = graph(tree('org#a#role'), 'org');
    gp.drawNodeHover(gp.nodesDict['org#a#role'], true);
    gp.pressed = true;
    gp.dragCandidate = { node: gp.nodesDict['org#a#role'], x: 10, y: 10 };
    actions.DRAW_GRAPHPACK(app, session, payload([...gp.dataNodes, circle('org#extra', parent('org'))]));
    expect(gp.dragCandidate).toBeNull();
    expect(gp.pressed).toBe(false);
    jest.advanceTimersByTime(30);
    expect(gp.$tooltip.classList.contains('is-invisible')).toBe(true);
    expect(gp.$tooltip.inert).toBe(true);
    expect(gp.getNodeUnderPointer(null, { mouseX: 100, mouseY: 100 })).toBeUndefined();
    ['pointerdown', 'pointermove', 'pointerup', 'pointerleave', 'contextmenu'].forEach(type =>
        gp.$canvas.dispatchEvent(new MouseEvent(type, { bubbles: true, button: 0 })));
    gp.$canvas.dispatchEvent(new KeyboardEvent('keydown', { key: 'ArrowDown', cancelable: true }));
    document.getElementById('doTension').dispatchEvent(new MouseEvent('mousedown', { button: 0 }));
    for (const name of ['nodeClickedFromJs', 'nodeDraggedFromJs', 'nodeLeftClickedFromJs', 'nodeRightClickedFromJs'])
        expect(app.ports[name].send).not.toHaveBeenCalled();
});

test('a newer redraw cancels delayed INIT, while identical same-canvas INIT does not restart its motion', () => {
    const { gp, app, session } = graph();
    actions.INIT_GRAPHPACK(app, session, payload(gp.dataNodes, 'org#a#role'));
    const moved = payload(tree('org#b#role'), 'org#b#role', { 'org#a#role': 'org#b#role' });
    actions.DRAW_GRAPHPACK(app, session, moved);
    const active = gp.motionTimer;
    jest.advanceTimersByTime(150);
    expect(gp.motionTimer).toBe(active);
    expect(gp.focusedNode.data.nameid).toBe('org#b#role');
    actions.INIT_GRAPHPACK(app, session, payload([], ''));
    actions.INIT_GRAPHPACK(app, session, { ...moved, nodeRenames: {} });
    jest.advanceTimersByTime(150);
    expect(gp.motionTimer).toBe(active);
    expect(active.stop).not.toHaveBeenCalled();
});

test('canvas replacement cancels old timers/listeners without canceling initialization of the new canvas', async () => {
    const { gp, app, session } = graph(tree('org#a#role'), 'org');
    gp.zoomToNode('org#a');
    const oldTimer = gp.motionTimer;
    const oldCanvas = gp.$canvas;
    const removeListener = jest.spyOn(oldCanvas, 'removeEventListener');
    window.dispatchEvent(new Event('resize'));
    actions.DRAW_BUTTONS_GRAPHPACK(app, session);
    canvasDom();
    actions.INIT_GRAPHPACK(app, session, payload(tree('org#b#role')));
    await Promise.resolve(); // Deliver the old canvas's removal observer.
    expect(oldTimer.stop).toHaveBeenCalled();
    expect(removeListener).toHaveBeenCalled();
    jest.advanceTimersByTime(150);
    expect(gp.$canvas).not.toBe(oldCanvas);
    expect(gp.nodesDict['org#b#role']).toBeDefined();
    expect(gp.nodesDict['org#a#role']).toBeUndefined();
    expect(gp.motionTimer).toBeNull();
    gp.$canvas.remove();
    await Promise.resolve();
    expect(gp.handlers).toEqual([]);
    expect(gp.observer).toBeNull();
    expect(gp.resizeTimer).toBeNull();
    expect(gp.buttonsTimer).toBeNull();
});

test('reverse interrupts through the same timer, preserving focus and not accumulating hidden fillers', () => {
    const { gp, app } = graph();
    const reverse = app.ports.sendToggleGraphReverse.subscribe.mock.calls[0][0];
    const count = gp.nodes.length;
    reverse();
    const active = gp.motionTimer;
    const viewport = [...gp.viewport];
    reverse();
    expect(active.stop).toHaveBeenCalled();
    expect(gp.viewport).toEqual(viewport);
    expect(gp.focusedNode.data.nameid).toBe('org#a#role');
    expect(gp.nodes).toHaveLength(count);
    gp.motionTimer.tick(400);
    expect(gp.isZooming).toBe(false);
});

test('disconnected private roots are selected without mutating the snapshot used by same-canvas INIT', () => {
    const data = [circle('org#a', parent('org#private')), circle('org#other', null), role('org#a#role', parent('org#a'))];
    const before = JSON.stringify(data);
    const { gp, app } = graph(data, 'org#a#role');
    expect(gp.rootNode.data.nameid).toBe('org#a');
    expect(JSON.stringify(data)).toBe(before);
    const nodes = gp.nodes;
    gp.init(app, payload(data, 'org#a#role'), false);
    expect(gp.nodes).toBe(nodes);
    expect(gp.motion).toBeNull();
    gp.zoomToNode('org#other');
    expect(gp.rootNode.data.nameid).toBe('org#other');
    gp.motionTimer.tick(400);
    expect(gp.exitingNodes).toEqual([]);
});

test('initial percent-encoded focus is decoded and deleted focus falls back to its surviving parent', () => {
    const { gp, app, session } = graph(tree('org#a#role'), 'org%23a%23role');
    expect(gp.focusedNode.data.nameid).toBe('org#a#role');
    const viewport = [...gp.viewport];
    actions.DRAW_GRAPHPACK(app, session, payload(gp.dataNodes.filter(n => n.type_ !== 'Role')));
    expect(gp.focusedNode.data.nameid).toBe('org#a');
    expect(gp.viewport).toEqual(viewport);
    gp.motionTimer.tick(400);
    expect(gp.exitingNodes).toEqual([]);
});

test.each(['org#a#role', 'org%23a%23role'])('redraw before initialization remaps pending focus %s', focusid => {
    const { gp, app, session } = graph();
    gp.dispose();
    actions.INIT_GRAPHPACK(app, session, payload(tree('org#a#role'), focusid));
    actions.DRAW_GRAPHPACK(app, session, payload(tree('org#b#role'), '', { 'org#a#role': 'org#b#role' }));
    actions.INIT_GRAPHPACK(app, session, payload([], ''));
    jest.advanceTimersByTime(150);
    expect(gp.focusedNode.data.nameid).toBe('org#b#role');
    expect(gp.nodesDict['org#a#role']).toBeUndefined();
});

test('a token refresh updates ownership styling without repacking or canceling motion', () => {
    const { gp, app, session } = graph();
    gp.zoomToNode('org');
    const active = gp.motionTimer;
    const nodes = gp.nodes;
    localStorage.setItem(UCTX_KEY, JSON.stringify({ username: 'alice' }));
    actions.FLUSH_GRAPHPACK(app, session, '');
    expect(gp.uctx.username).toBe('alice');
    expect(gp.nodes).toBe(nodes);
    expect(gp.motionTimer).toBe(active);
});

test('the in-circle cards box matches the focused circle, including canvas offsets', () => {
    const { gp } = graph([circle('org', null)], 'org');
    const cards = document.createElement('div');
    cards.id = 'canvasCards';
    cards.className = 'is-invisible';
    gp.$canvasParent.appendChild(cards);
    gp.$canvas.getBoundingClientRect = () => ({ left: 80, top: 70, width: 600, height: 444 });
    gp.$canvasParent.getBoundingClientRect = () => ({ left: 20, top: 40 });

    gp.drawButtons();

    const { centerX, centerY, rayon } = gp.focusedNode.ctx;
    expect(parseFloat(cards.style.width)).toBeCloseTo(2 * rayon);
    expect(parseFloat(cards.style.height)).toBeCloseTo(2 * rayon);
    expect(parseFloat(cards.style.left) + rayon).toBeCloseTo(centerX + 60);
    expect(parseFloat(cards.style.top) + rayon).toBeCloseTo(centerY + 30);
    expect(cards.classList.contains('is-invisible')).toBe(false);

    // Flat-sided shapes: the cards disc shrinks to the shape's inscribed circle, still centered
    gp.nodeShape = 'squircle';
    gp.drawButtons();
    const side = 2 * rayon * gp.shapeInradius.squircle;
    expect(parseFloat(cards.style.width)).toBeCloseTo(side);
    expect(parseFloat(cards.style.left) + side / 2).toBeCloseTo(centerX + 60);
});

test('the role avatar has a minimum size: small roles drop their icon, then their name, then the avatar', () => {
    const { gp, ctx } = graph();
    const node = gp.nodesDict['org#a#role'];
    node.data.first_link = { username: 'alice' };
    [gp.avatarMinRayon, gp.avatarMaxRayon, gp.avatarRatio] = [12, 19, 0.4];
    const draw = rayon => {
        ctx.fillText.mockClear();
        node.ctx = { centerX: 100, centerY: 100, rayon };
        gp.drawRoleName(node);
        const R = rayon * gp.roleInradius, { y, r } = node.ctx.avatar || {};
        return { texts: ctx.fillText.mock.calls.map(c => c[0]), nameY: ctx.fillText.mock.calls[0]?.[2], y, r, inside: (y - 100) / Math.SQRT2 + r <= R + 1e-9 };
    };
    const large = draw(80), full = draw(56), named = draw(30), alone = draw(20), over = draw(13), none = draw(11);
    // The disc follows the role size between its bounds
    expect(large.r).toBe(19);
    expect(full.r).toBeCloseTo(56 * gp.roleInradius * gp.avatarRatio);
    [named, alone, over].forEach(d => expect(d.r).toBe(12));
    expect(full.texts).toEqual(['Role', '\uf06c']);
    // No icon, the (abbreviated) name right above the disc
    expect(named.texts).toEqual(['R']);
    expect(named.nameY).toBeLessThan(named.y - named.r);
    // No room for the name: the disc alone, moving up to the center to stay between the sides
    expect(alone.texts).toEqual([]);
    expect(alone.y).toBeLessThan(100 + 20 * gp.roleInradius * 0.5);
    expect([large, full, named, alone].every(d => d.inside)).toBe(true);
    // Centered and overflowing, until wider than the role's packed circle: back to the name
    expect([over.texts, over.y, over.inside]).toEqual([[], 100, false]);
    expect([none.texts, none.r, none.nameY]).toEqual([['R'], undefined, 100]);
});

test('the avatar hit test only finds the discs drawn in the last frame, in both layouts', () => {
    const linked = n => ({ ...n, first_link: { username: 'alice' } });
    const data = [circle('org', null), circle('org#a', parent('org')), linked(role('org#a#role', parent('org#a'))), role('org##s', parent('org'))];
    const { gp } = graph(data, 'org');
    reduced = true;
    const node = gp.nodesDict['org#a#role'];
    const at = ({ x, y }) => ({ mouseX: x, mouseY: y });
    // Packing, root focused: the avatar of a role nested in a child circle is drawn, from the first frame
    const disc = node.ctx.avatar;
    expect(disc).toBeDefined();
    expect(gp.getAvatarUnderPointer(at(disc))).toBe(node);
    // A sibling role focused: nested subtrees are no longer drawn, also after a hover repaint
    gp.zoomToNode('org##s');
    expect(gp.zoomedNode).not.toBe(gp.focusedNode);
    expect(gp.getAvatarUnderPointer(at(disc))).toBeNull();
    gp.drawNodeHover(gp.nodesDict['org#a'], false);
    gp.drawNodeHover(gp.rootNode, false);
    expect(gp.getAvatarUnderPointer(at(disc))).toBeNull();

    // Tree layout: a pan moving the role off the canvas leaves no disc at its old place
    gp.zoomToNode('org');
    document.querySelector('#canvasMetric [data-layout="tree"]').click();
    const treeNode = gp.nodesDict['org#a#role'], treeDisc = treeNode.ctx.avatar;
    expect(gp.getAvatarUnderPointer(at(treeDisc))).toBe(treeNode);
    const ptr = (type, x, y) => gp.$canvas.dispatchEvent(new MouseEvent(type, { clientX: x, clientY: y, button: 0 }));
    ptr('pointerdown', 2, 2);
    ptr('pointermove', 2 + gp.width, 2);
    ptr('pointerup', 2 + gp.width, 2);
    expect(treeNode.ctx.centerX).toBeGreaterThan(gp.width);
    expect(gp.getAvatarUnderPointer(at(treeDisc))).toBeNull();
});

test('role text is black or white from the fill brightness, toned and role-type fills included', () => {
    const { gp } = graph();
    // Bot (light theme), toned #FFDC00 and #7FDBFF (light theme), toned #DDDDDD (dark theme, mid grey): light fills
    ['#c1cdd9', '#f7d000', '#6dd1f8', '#969da7'].forEach(c => expect(gp.colorToTextColor(c)).toBe('#000'));
    // Member/Peer, Bot (dark theme), custom #154b84: dark fills
    ['#7070ee', '#424a5c', '#154b84'].forEach(c => expect(gp.colorToTextColor(c)).toBe('#fff'));
});

test.each([
    ['org#a', 'org#a', 157], // raised 10px to overlap the canvas top border
    ['org#a', 'org', 127],
    ['org', 'org#a', 127],
])('tooltip placement requires matching focus %s and zoom %s', (focusid, zoomid, top) => {
    const { gp } = graph();
    const node = gp.nodesDict['org#a'];
    node.ctx = { centerX: 200, centerY: 200, rayon: 30 };
    gp.focusedNode = gp.nodesDict[focusid];
    gp.zoomedNode = gp.nodesDict[zoomid];
    Object.defineProperties(gp.$tooltip, {
        clientWidth: { value: 120 },
        clientHeight: { value: 40 },
    });
    gp.drawNodeTooltip_(node);
    expect(gp.$tooltip.style.top).toBe(`${top}px`);
    expect(gp.$tooltip.style.left).toBe('139px');
    expect(gp.$tooltip.inert).toBe(false);
});

test('hidden tooltip placement settles before revealing, without forcing visible replacements to settle', () => {
    const { gp } = graph(tree('org#a#role'), 'org');
    const settle = jest.fn(() => {
        expect(gp.$tooltip.classList.contains('is-invisible')).toBe(true);
        expect(gp.$tooltip.style.left).not.toBe('');
        expect(gp.$tooltip.style.top).not.toBe('');
    });
    gp.$tooltip.getBoundingClientRect = settle;
    gp.drawNodeHover(gp.nodesDict['org#a'], true);
    jest.advanceTimersToNextFrame();
    expect(settle).toHaveBeenCalledTimes(1);
    gp.drawNodeHover(gp.nodesDict['org#b'], true);
    jest.advanceTimersToNextFrame();
    expect(settle).toHaveBeenCalledTimes(1);
});

test('hover replacements stay visible and commit the latest title, options and position after rendering', () => {
    const { gp, app } = graph(tree('org#a#role'), 'org');
    const title = document.querySelector('#doTension > span');
    const options = document.getElementById('doAction');
    Object.defineProperties(gp.$tooltip, {
        clientWidth: { get: () => 100 + options.textContent.length * 10 },
        clientHeight: { value: 40 },
    });
    // Model the port's Elm render, queued before JS measures the conditional options.
    app.ports.nodeHoveredFromJs.send.mockImplementation(id => {
        requestAnimationFrame(() => { options.textContent = id; });
    });
    const draw = jest.spyOn(gp, 'drawNodeTooltip_');
    const a = gp.nodesDict['org#a'], b = gp.nodesDict['org#b'], roleNode = gp.nodesDict['org#a#role'];
    gp.drawNodeHover(a, true);
    jest.advanceTimersToNextFrame();
    expect(gp.$tooltip.classList.contains('is-invisible')).toBe(false);
    expect(title.textContent).toBe(a.data.name);

    gp.drawNodeHover(b, true);
    expect(gp.$tooltip.classList.contains('is-invisible')).toBe(false);
    expect(gp.$tooltip.inert).toBe(true);
    expect(title.textContent).toBe(a.data.name);
    document.getElementById('doTension').dispatchEvent(new MouseEvent('mousedown', { button: 0 }));
    gp.$tooltip.dispatchEvent(new MouseEvent('contextmenu', { bubbles: true, cancelable: true }));
    gp.$canvas.dispatchEvent(new MouseEvent('contextmenu', { cancelable: true }));
    expect(app.ports.nodeLeftClickedFromJs.send).not.toHaveBeenCalled();
    expect(app.ports.nodeRightClickedFromJs.send).not.toHaveBeenCalled();

    gp.drawNodeHover(roleNode, true);
    jest.advanceTimersToNextFrame();
    expect(draw.mock.calls.map(([node]) => node.data.nameid)).toEqual([a.data.nameid, roleNode.data.nameid]);
    expect(options.textContent).toBe(roleNode.data.nameid);
    expect(title.textContent).toBe(roleNode.data.name);
    expect(gp.$tooltip.style.left).toBe(`${roleNode.ctx.centerX - (gp.$tooltip.clientWidth / 2 + 1)}px`);
    expect(gp.$tooltip.inert).toBe(false);
    expect(gp.tooltipFrame).toBeNull();
    document.getElementById('doTension').dispatchEvent(new MouseEvent('mousedown', { button: 0 }));
    expect(app.ports.nodeLeftClickedFromJs.send).toHaveBeenLastCalledWith(roleNode.data.nameid);
});

test('entry and rapid node-gap-node movement use the picked target without hiding the tooltip', () => {
    const { gp } = graph(tree('org#a#role').filter(n => n.type_ === 'Circle'), 'org');
    jest.advanceTimersToNextFrame();
    const a = gp.nodesDict['org#a'], b = gp.nodesDict['org#b'];
    const gap = { centerX: (a.ctx.centerX + b.ctx.centerX) / 2, centerY: (a.ctx.centerY + b.ctx.centerY) / 2 };
    for (const [type, point, expected] of [
        ['pointerenter', a.ctx, a],
        ['pointermove', b.ctx, b],
        ['pointermove', gap, gp.rootNode],
        ['pointermove', a.ctx, a],
    ]) {
        gp.$canvas.dispatchEvent(new MouseEvent(type, { clientX: point.centerX, clientY: point.centerY }));
        expect(gp.hoveredNode).toBe(expected);
        expect(gp.$tooltip.classList.contains('is-invisible')).toBe(false);
    }
    jest.advanceTimersToNextFrame();
    expect(document.querySelector('#doTension > span').textContent).toBe(a.data.name);
});

test('packing: a hover change repaints the whole canvas, leaving no border behind', () => {
    const { gp, ctx } = graph(tree('org#a#role').filter(n => n.type_ === 'Circle'), 'org');
    const a = gp.nodesDict['org#a'], b = gp.nodesDict['org#b'];
    const gap = { centerX: (a.ctx.centerX + b.ctx.centerX) / 2, centerY: (a.ctx.centerY + b.ctx.centerY) / 2 };
    const move = point => {
        ctx.fillRect.mockClear();
        ctx.stroke.mockClear();
        gp.$canvas.dispatchEvent(new MouseEvent('pointermove', { clientX: point.centerX, clientY: point.centerY }));
    };
    move(a.ctx);
    expect(gp.hoveredNode).toBe(a);
    move(b.ctx);
    expect(gp.hoveredNode).toBe(b);
    expect(ctx.fillRect).toHaveBeenCalledWith(0, 0, gp.width, gp.height);
    // The focus border and the hovered one
    expect(ctx.stroke).toHaveBeenCalledTimes(2);
    // Back on the focused node: only its border is left
    move(gap);
    expect(gp.hoveredNode).toBe(gp.focusedNode);
    expect(ctx.fillRect).toHaveBeenCalledWith(0, 0, gp.width, gp.height);
    expect(ctx.stroke).toHaveBeenCalledTimes(1);
});

test.each([[100, 160], [260, 240]])('tooltip handoff follows its actual rectangle at y=%s, including canvas offsets', (top, gapY) => {
    const { gp } = graph(tree('org#a#role'), 'org');
    const node = gp.nodesDict['org#a'];
    gp.drawNodeHover(node, true);
    jest.advanceTimersToNextFrame();
    node.ctx = { centerX: 200, centerY: 200, rayon: 30 };
    gp.$canvas.getBoundingClientRect = () => ({ left: 80, top: 50, width: 600, height: 444 });
    gp.$tooltip.getBoundingClientRect = () => ({ left: 220, top: top + 50, width: 120, height: 40 });
    const gap = { mouseX: 200, mouseY: gapY };
    expect(gp.checkIf({ mouseX: 200, mouseY: top + 20 }, 'InTooltip', node)).toBe(true);
    expect(gp.checkIf(gap, 'InTooltip', node)).toBe(true);
    expect(gp.checkIf({ mouseX: 80, mouseY: gapY }, 'InTooltip', node)).toBe(false);
    expect(gp.checkIf({ mouseX: 200, mouseY: 200 }, 'InTooltip', node)).toBe(false);
    gp.$tooltip.inert = true;
    expect(gp.checkIf(gap, 'InTooltip', node)).toBe(false);
    gp.clearNodeTooltip();
    gp.$tooltip.inert = false;
    expect(gp.checkIf(gap, 'InTooltip', node)).toBe(false);
});

test('canvas-to-tooltip handoff and menu interaction retain their target until the menu closes', () => {
    const { gp, app, session } = graph(tree('org#a#role').filter(n => n.type_ === 'Circle'), 'org');
    const a = gp.nodesDict['org#a'], b = gp.nodesDict['org#b'];
    gp.drawNodeHover(a, true);
    jest.advanceTimersToNextFrame();
    document.getElementById('doAction').innerHTML = '<span class="clickMe"><i></i></span><div class="menu-item"></div>';
    const trigger = document.querySelector('#doAction i');
    gp.$canvas.dispatchEvent(new MouseEvent('pointerleave', { clientX: 620, clientY: 200, relatedTarget: trigger }));
    expect(gp.hoveredNode).toBe(a);
    trigger.dispatchEvent(new MouseEvent('mousedown', { bubbles: true, button: 0 }));
    document.querySelector('.menu-item').dispatchEvent(new MouseEvent('mousedown', { bubbles: true, button: 0 }));
    expect(gp.isFrozen).toBe(true);
    gp.$canvas.dispatchEvent(new MouseEvent('pointerleave', { clientX: 620, clientY: 200, relatedTarget: document.body }));
    expect(gp.hoveredNode).toBe(a);
    gp.resizeMe();
    jest.advanceTimersToNextFrame();
    expect(gp.hoveredNode).toBe(a);
    actions.CLEAR_CONTEXT_MENU(app, session);
    gp.$canvas.dispatchEvent(new MouseEvent('pointermove', { clientX: b.ctx.centerX, clientY: b.ctx.centerY }));
    expect(gp.hoveredNode).toBe(b);
});

test('packing: an undrawn area inside the root brings the hover back to the focused node', () => {
    const data = [
        circle('org', null), circle('org#a', parent('org')), circle('org#z', parent('org')),
        circle('org#b', parent('org#a')), circle('org#c', parent('org#b')), role('org#c#role', parent('org#c')),
    ];
    const { gp } = graph(data, 'org#c');
    jest.advanceTimersToNextFrame();
    const pointer = ({ x, y }) => {
        const s = gp.zoomCtx.scale;
        gp.$canvas.dispatchEvent(new MouseEvent('pointermove', { clientX: (x - gp.zoomCtx.centerX) * s + gp.centerX, clientY: (y - gp.zoomCtx.centerY) * s + gp.centerY + gp.nodeOffsetY }));
    };
    const z = gp.nodesDict['org#z'];
    // Focus at depth 3: neither the root nor org#z (a sibling of the grandparent) is drawn
    expect([gp.rootNode.opacity, z.opacity]).toEqual([0, 0]);
    pointer(gp.nodesDict['org#c#role']);
    expect(gp.hoveredNode).toBe(gp.nodesDict['org#c#role']);
    pointer(z);
    expect(gp.hoveredNode).toBe(gp.focusedNode);
});

test('the connecting gap outside the canvas does not reset hover to focus', () => {
    const { gp } = graph(tree('org#a#role'), 'org');
    const node = gp.nodesDict['org#a'];
    gp.drawNodeHover(node, true);
    jest.advanceTimersToNextFrame();
    node.ctx = { centerX: gp.centerX, centerY: 40, rayon: 20 };
    gp.$tooltip.getBoundingClientRect = () => ({ left: gp.centerX - 60, top: -70, width: 120, height: 40 });
    gp.$canvas.dispatchEvent(new MouseEvent('pointerleave', { clientX: gp.centerX, clientY: -1, relatedTarget: document.body }));
    expect(gp.hoveredNode).toBe(node);
    gp.$canvas.dispatchEvent(new MouseEvent('pointerleave', { clientX: 620, clientY: 200, relatedTarget: document.body }));
    expect(gp.hoveredNode).toBe(gp.focusedNode);
});

test.each(['dismiss', 'navigate', 'drag', 'dispose'])('%s cancels pending tooltip rendering', action => {
    const { gp } = graph(tree('org#a#role').filter(n => n.type_ === 'Circle'), 'org');
    const node = gp.nodesDict['org#a'];
    const tooltip = gp.$tooltip;
    const draw = jest.spyOn(gp, 'drawNodeTooltip_');
    gp.drawNodeHover(node, true);
    if (action === 'dismiss') gp.clearNodeTooltip();
    else if (action === 'navigate') gp.nodeClickedFromJs(node);
    else if (action === 'dispose') gp.dispose();
    else {
        gp.$canvas.dispatchEvent(new MouseEvent('pointerdown', { clientX: node.ctx.centerX, clientY: node.ctx.centerY, button: 0 }));
        gp.$canvas.dispatchEvent(new MouseEvent('pointermove', { clientX: node.ctx.centerX + 10, clientY: node.ctx.centerY + 10 }));
        expect(gp.isDragging).toBe(true);
    }
    expect(gp.tooltipFrame).toBeNull();
    jest.advanceTimersToNextFrame();
    expect(draw).not.toHaveBeenCalled();
    expect(tooltip.classList.contains('is-invisible')).toBe(true);
    expect(tooltip.inert).toBe(true);
});

test('focus tooltip and its actions resume after layout, keyboard zoom, reduced motion and resize', () => {
    const { gp, app, session } = graph();
    actions.DRAW_GRAPHPACK(app, session, payload(tree('org#b#role'), '', { 'org#a#role': 'org#b#role' }));
    gp.motionTimer.tick(400);
    gp.$canvas.dispatchEvent(new KeyboardEvent('keydown', { key: 'ArrowUp', cancelable: true }));
    expect(app.ports.nodeClickedFromJs.send).toHaveBeenLastCalledWith('org#b');
    actions.FOCUS_GRAPHPACK(app, session, 'org#b');
    gp.motionTimer.tick(400);
    reduced = true;
    gp.zoomToNode('org#b#role');
    gp.resizeMe();
    jest.advanceTimersByTime(25);
    expect(gp.hoveredNode).toBe(gp.focusedNode);
    expect(app.ports.nodeHoveredFromJs.send).toHaveBeenLastCalledWith('org#b#role');
    expect(gp.$tooltip.inert).toBe(false);
    document.getElementById('doTension').dispatchEvent(new MouseEvent('mousedown', { button: 0 }));
    expect(app.ports.nodeLeftClickedFromJs.send).toHaveBeenLastCalledWith('org#b#role');
});

test('authoritative metadata refresh preserves the running layout and updates live node data', () => {
    const { gp, app, session } = graph();
    const data = tree('org#b#role');
    actions.DRAW_GRAPHPACK(app, session, payload(data, '', { 'org#a#role': 'org#b#role' }));
    gp.motionTimer.tick(200);
    const active = gp.motionTimer;
    const focused = gp.focusedNode;
    const viewport = gp.viewport;
    const fresh = data.map(n => ({ ...n, visibility: 'Secret', mode: 'Agile', n_open_tensions: 7 }));
    actions.DRAW_GRAPHPACK(app, session, payload(fresh));
    expect(gp.motionTimer).toBe(active);
    expect(gp.focusedNode).toBe(focused);
    expect(gp.viewport).toBe(viewport);
    expect(focused.data.n_open_tensions).toBe(7);
    expect(focused.data.visibility).toBe('Secret');
    active.tick(400);
    expect(geometry(focused)).toEqual(focused.target);
});

test('encoded focus preserves active layout during same-canvas metadata initialization and focus commands', () => {
    const { gp, app, session } = graph();
    const data = [...gp.dataNodes, circle('org#extra', parent('org'))];
    actions.DRAW_GRAPHPACK(app, session, payload(data));
    gp.motionTimer.tick(200);
    const active = gp.motionTimer;
    const nodes = gp.nodes;
    const viewport = gp.viewport;
    const focused = gp.focusedNode;
    const fresh = data.map(n => ({ ...n, n_open_tensions: 7 }));
    actions.INIT_GRAPHPACK(app, session, payload(fresh, 'org%23a%23role'));
    jest.advanceTimersByTime(150);
    actions.FOCUS_GRAPHPACK(app, session, 'org%23a%23role');
    expect(gp.motionTimer).toBe(active);
    expect(active.stop).not.toHaveBeenCalled();
    expect(gp.nodes).toBe(nodes);
    expect(gp.viewport).toBe(viewport);
    expect(gp.focusedNode).toBe(focused);
    expect(focused.data.n_open_tensions).toBe(7);
});

test('malformed percent-encoded focus safely falls back to the root', () => {
    const { gp, app, session } = graph(tree('org#a#role'), 'org%ZZ');
    expect(gp.focusedNode).toBe(gp.rootNode);
    reduced = true;
    gp.zoomToNode(gp.nodesDict['org#a#role']);
    expect(gp.focusedNode.data.nameid).toBe('org#a#role');
    actions.FOCUS_GRAPHPACK(app, session, 'org%ZZ');
    expect(gp.focusedNode).toBe(gp.rootNode);
});

test.each([{ data: [] }, { data: [circle('cycle', parent('cycle'))] }])('unusable redraw $data clears old data and cancels every canvas timer', ({ data }) => {
    const { gp, app, session, ctx } = graph();
    gp.zoomToNode('org');
    const stale = gp.motionTimer;
    actions.DRAW_BUTTONS_GRAPHPACK(app, session);
    actions.SAVE_SESSION_ITEM({ ports: { updateMenuTreeFromJs: { send: jest.fn() } } }, session, { key: 'tree_menu', val: { isActive: true } });
    actions.DRAW_GRAPHPACK(app, session, payload(data));
    expect(gp.graph).toBeNull();
    expect(gp.nodesDict).toBeNull();
    expect(gp.exitingNodes).toEqual([]);
    expect(gp.handlers).toEqual([]);
    expect(gp.motionTimer).toBeNull();
    expect(gp.resizeTimer).toBeNull();
    expect(gp.buttonsTimer).toBeNull();
    ctx.arc.mockClear();
    stale.tick(400);
    jest.advanceTimersByTime(500);
    expect(ctx.arc).not.toHaveBeenCalled();
});

test('only opening or closing the tree menu reflows the canvas, not folding its lines', () => {
    const { gp, session } = graph();
    const app = { ports: { updateMenuTreeFromJs: { send: jest.fn() } } };
    const save = val => actions.SAVE_SESSION_ITEM(app, session, { key: 'tree_menu', val });

    localStorage.removeItem('tree_menu');
    save({ isActive: true, expanded_lines: {} });
    expect(gp.resizeTimer).not.toBeNull();
    jest.advanceTimersByTime(400);

    // Folding/unfolding lines keeps the same width: no reflow scheduled
    save({ isActive: true, expanded_lines: { 'org#a': false } });
    expect(gp.resizeTimer).toBeNull();

    save({ isActive: false, expanded_lines: { 'org#a': false } });
    expect(gp.resizeTimer).not.toBeNull();
    expect(app.ports.updateMenuTreeFromJs.send).toHaveBeenCalledTimes(3);
});

test('a disconnected snapshot without the old focus selects a current root rather than retaining old nodes', () => {
    const { gp, app, session } = graph();
    actions.DRAW_GRAPHPACK(app, session, payload([circle('org#public', parent('org#secret')), circle('org#other', null)]));
    expect(gp.focusedNode.data.nameid).toBe('org#public');
    gp.motionTimer.tick(400);
    expect(Object.keys(gp.nodesDict)).toEqual(['org#public']);
    expect(gp.exitingNodes).toEqual([]);
});

test('pending focus takes precedence over the old canvas when a newer redraw cancels initialization', () => {
    const { gp, app, session } = graph(tree('org#a#role'), 'org');
    actions.INIT_GRAPHPACK(app, session, payload(tree('org#b#role'), 'org'));
    actions.FOCUS_GRAPHPACK(app, session, 'org#b#role');
    expect(gp.focusedNode.data.nameid).toBe('org');
    actions.DRAW_GRAPHPACK(app, session, payload(tree('org#b#role'), '', { 'org#a#role': 'org#b#role' }));
    const active = gp.motionTimer;
    jest.advanceTimersByTime(150);
    expect(gp.focusedNode.data.nameid).toBe('org#b#role');
    expect(gp.motionTimer).toBe(active);
});

test('a different-org loading placeholder clears the retained canvas even if loading subsequently fails', () => {
    const { gp, app, session } = graph();
    gp.zoomToNode('org');
    const active = gp.motionTimer;
    actions.INIT_GRAPHPACK(app, session, payload([], 'other#circle'));
    expect(active.stop).toHaveBeenCalled();
    expect(gp.graph).toBeNull();
    expect(gp.handlers).toEqual([]);
});

test('saving user context recolors after storage is updated, independent of Elm batch ordering', () => {
    const { gp, app, session } = graph();
    app.ports.loadUserCtxFromJs = app.ports.reloadNotifFromJs = { send: jest.fn() };
    actions.FLUSH_GRAPHPACK(app, session);
    actions.SAVE_USERCTX(app, session, { data: { username: 'alice' } });
    expect(gp.uctx.username).toBe('alice');
});

test('hovering the tree menu roles line highlights every role of the circle, and unhovering clears them', () => {
    const { gp, app, session } = graph([...tree('org#a#role'), role('org#a#role2', parent('org#a'))], 'org');
    const roles = [gp.nodesDict['org#a#role'], gp.nodesDict['org#a#role2']];
    // Role diamonds start on a side midpoint, at the inradius: borders start beyond the drawn one's
    const borders = () => gp.ctx2d.moveTo.mock.calls.filter(([x, y]) => roles.some(n => {
        const d = Math.hypot(x - n.ctx.centerX, y - n.ctx.centerY);
        return d > n.ctx.rayon * gp.roleInradius + 1e-9 && d < n.ctx.rayon;
    })).length;
    gp.ctx2d.moveTo.mockClear();

    actions.HOVER_GRAPHPACK(app, session, roles.map(n => n.data.nameid));
    expect(gp.hoverGroup).toEqual(roles);
    expect(borders()).toBe(2);

    gp.ctx2d.moveTo.mockClear();
    actions.HOVER_GRAPHPACK(app, session, []);
    expect(gp.hoverGroup).toBeNull();
    expect(borders()).toBe(0);
    expect(gp.hoveredNode).toBe(gp.focusedNode);
});
