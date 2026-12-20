// Installability invariants for the PWA (see docs/desktop-app.md).
// Chromium requires a manifest with name/short_name, start_url, display,
// and 192px + 512px icons; the declared icon sizes must match the actual
// PNG dimensions or the browser may reject the icon.
import fs from 'fs';
import path from 'path';

const root = path.join(__dirname, '..', '..');

const read = (rel) => fs.readFileSync(path.join(root, rel));

const manifest = JSON.parse(read('public/site.webmanifest').toString());

// PNG IHDR width/height are big-endian uint32 at bytes 16..24.
const pngSize = (buf) => {
    expect(buf.subarray(0, 8)).toEqual(Buffer.from([137, 80, 78, 71, 13, 10, 26, 10]));
    return [buf.readUInt32BE(16), buf.readUInt32BE(20)];
};

describe('web app manifest (public/site.webmanifest)', () => {
    test('has the fields Chromium requires for installability', () => {
        expect(manifest.name || manifest.short_name).toBeTruthy();
        expect(manifest.start_url).toBeTruthy();
        expect(['fullscreen', 'standalone', 'minimal-ui', 'window-controls-overlay'])
            .toContain(manifest.display);
        expect(manifest.prefer_related_applications).toBeFalsy();
    });

    test('declares 192 and 512 icons whose files exist at the declared size', () => {
        const sizes = manifest.icons.map((i) => i.sizes);
        expect(sizes).toContain('192x192');
        expect(sizes).toContain('512x512');
        for (const icon of manifest.icons) {
            // "/static/images/logo/x.png" is served from assets/images/ (see
            // the CopyPlugin patterns in webpack.config.js).
            expect(icon.src.startsWith('/static/images/')).toBe(true);
            const onDisk = path.join(root, 'assets/images', icon.src.replace('/static/images/', ''));
            expect(fs.existsSync(onDisk)).toBe(true);
            const [w, h] = icon.sizes.split('x').map(Number);
            expect(pngSize(fs.readFileSync(onDisk))).toEqual([w, h]);
        }
    });
});

describe('PWA wiring', () => {
    test('index.html links the manifest and the apple touch icon', () => {
        const html = read('public/index.html').toString();
        expect(html).toContain('<link rel="manifest" href="/site.webmanifest">');
        expect(html).toContain('/static/images/logo/apple-touch-icon.png');
    });

    test('service worker precaches the shell and has a version placeholder', () => {
        const sw = read('public/service-worker.js').toString();
        // Replaced with the commit hash by webpack at build time.
        expect(sw).toContain('VERSION_PLACEHOLDER');
        expect(sw).toContain("cache.add('/')");
        expect(sw).toContain('skipWaiting');
        expect(sw).toContain("addEventListener('fetch'");
    });

    test('service worker is registered in production builds only', () => {
        const entry = read('public/index.js').toString();
        expect(entry).toContain("process.env.NODE_ENV === 'production'");
        expect(entry).toContain("navigator.serviceWorker.register('/service-worker.js')");
    });

    test('webpack copies the manifest and stamps the service worker cache name', () => {
        const config = read('webpack.config.js').toString();
        expect(config).toContain("'public/site.webmanifest'");
        expect(config).toContain("'public/service-worker.js'");
        expect(config).toContain("'VERSION_PLACEHOLDER'");
    });
});
