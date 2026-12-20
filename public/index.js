// pull in desired CSS/SASS files
require( '../assets/sass/main.scss' );

// JS entry point
var Ports = require( '../assets/js/ports.js' )
import { getThemePref } from '../assets/js/bulma_drivers'

// Inject bundled Elm app into div#main
var App = require( '../src/Main' );


window.addEventListener('load', _ => {

    // API configuration - read from window.FRACTALE_API if available,
    // otherwise fall back to webpack-defined constants (AUTH_API, GRAPHQL_API, etc.)
    var fractaleApi = window.FRACTALE_API || {
        auth: typeof AUTH_API !== 'undefined' ? AUTH_API : '',
        gql: typeof GRAPHQL_API !== 'undefined' ? GRAPHQL_API : '',
        rest: typeof REST_API !== 'undefined' ? REST_API : '',
        file: typeof FILE_API !== 'undefined' ? FILE_API : '',
        file_server_url: typeof FILE_SERVER_URL !== 'undefined' ? FILE_SERVER_URL : '',
        assets: typeof ASSETS_API !== 'undefined' ? ASSETS_API : ''
    };

    // Local session
    // --
    // User session
    var uctx = JSON.parse(localStorage.getItem("user_ctx"));
    // UX contexts
    var window_pos = JSON.parse(localStorage.getItem("window_pos"));
    var welcome_cards = JSON.parse(localStorage.getItem("welcome_cards"));
    var recent_activity_tab = JSON.parse(localStorage.getItem("recent_activity_tab"));
    // Menu data
    var orga_menu = JSON.parse(localStorage.getItem("orga_menu"));
    var tree_menu = JSON.parse(localStorage.getItem("tree_menu"));
    // Draft persistence
    var drafts = JSON.parse(localStorage.getItem("drafts"));
    // Already applied on <html> by the boot script in index.html; passed to Elm as a flag.
    var theme = getThemePref();
    // Lang
    var lang = localStorage.getItem("lang");
    if (uctx && uctx.lang) {
       lang = uctx.lang;
    } else if (!lang) {
        var browserLang = (navigator.language || navigator.userLanguage || '').split('-')[0].toUpperCase();
        var supportedLangs = ['EN', 'FR', 'IT', 'ES'];
        lang = supportedLangs.includes(browserLang) ? browserLang : DEFAULT_LANG;
    }
    // Lexicon
    var lexicon = JSON.parse(localStorage.getItem("lexicon"));
    // Referer saved before a lang reload (see updateLang)
    var referer = sessionStorage.getItem("referer");
    sessionStorage.removeItem("referer");

    // Init Elm
    // --
    window.ports.init(
        App.Elm.Main.init({
            node: document.getElementById('main'),
            flags: {
                uctx: uctx,
                lang: lang,
                window_pos: window_pos,
                welcome_cards: welcome_cards,
                recent_activity_tab: recent_activity_tab,
                orga_menu: orga_menu,
                tree_menu: tree_menu,
                drafts: drafts,
                apis: {
                    auth: fractaleApi.auth,
                    gql: fractaleApi.gql,
                    rest: fractaleApi.rest,
                    file: fractaleApi.file,
                    file_server_url: fractaleApi.file_server_url,
                    assets: fractaleApi.assets,
                    client_version: VERSION,
                },
                screen: { w: window.innerWidth, h: window.innerHeight },
                theme: theme,
                lexicon: lexicon,
                referer: referer,
            }
        })
    );


    // Setup Actions
    // --

    // Setup the layout
    if (orga_menu == true) {
        setTimeout(Ports.actions["OPEN_ORGA_MENU"], 333);
    }
    if (tree_menu && tree_menu.isActive) {
        setTimeout(Ports.actions["OPEN_TREE_MENU"], 333);
    }

    // Track the visual viewport (mobile keyboard, pinch-zoom) in --vvh/--vvt, consumed by the modal css.
    var vv = window.visualViewport;
    if (vv) {
        var pending = false;
        var lastH = -1;
        var lastT = -1;
        var updateViewport = function() {
            if (pending) return;
            pending = true;
            requestAnimationFrame(function() {
                pending = false;
                // Skip the write when unchanged, a root custom property invalidates the whole document style
                var h = Math.round(vv.height);
                var t = Math.round(vv.offsetTop);
                if (h === lastH && t === lastT) return;
                lastH = h;
                lastT = t;
                var s = document.documentElement.style;
                s.setProperty("--vvh", h + "px");
                s.setProperty("--vvt", t + "px");
            });
        };
        updateViewport();
        vv.addEventListener("resize", updateViewport);
        vv.addEventListener("scroll", updateViewport);
    }

    // Register the service worker. Prod only: dev bundles are unhashed,
    // the SW cache-first strategy would serve stale code.
    if (process.env.NODE_ENV === 'production' && 'serviceWorker' in navigator) {
        navigator.serviceWorker.register('/service-worker.js');
    }

});
