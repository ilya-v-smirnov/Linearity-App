// The panel of the parameters (left) is folded on all the steps at once, so
// that the tables, the plate maps and the figures get the whole width. The
// choice is kept in the browser. The button of the panel (made by bslib) gets
// a title and, while the panel is folded, a label (see linapp.css). On a
// phone the panel lies over the content, and every step keeps its own state.
(function () {
    var KEY = 'linapp-sidebar';
    var texts = document.currentScript.dataset;

    function layouts() {
        return Array.prototype.filter.call(document.querySelectorAll('.bslib-sidebar-layout'), function (l) {
            return l.querySelector(':scope > .step-sidebar');
        });
    }

    function isClosed(layout) {
        return layout.classList.contains('sidebar-collapsed');
    }

    function wide() {
        return window.matchMedia('(min-width: 576px)').matches;
    }

    // Storage may be unavailable (private window): the state is then kept until the page is reloaded
    var state = null;
    function load() {
        if (state === null) {
            try { state = window.localStorage.getItem(KEY); } catch (e) { state = 'open'; }
        }
        return state === 'close' ? 'close' : 'open';
    }
    function save(value) {
        state = value;
        try { window.localStorage.setItem(KEY, value); } catch (e) { /* not kept */ }
    }

    function describe(layout) {
        var button = layout.querySelector(':scope > .collapse-toggle');
        if (!button) return;
        var text = isClosed(layout) ? texts.show : texts.hide;
        button.title = text;
        button.setAttribute('aria-label', text);
        button.dataset.label = texts.label;
    }

    function apply(except) {
        layouts().forEach(function (layout) {
            var sidebar = window.bslib && bslib.Sidebar && bslib.Sidebar.getInstance(layout);
            if (sidebar && wide() && layout !== except) sidebar.toggle(load(), true);
            describe(layout);
        });
    }

    // After the listener of bslib on the button itself, which has changed the state
    document.addEventListener('click', function (event) {
        var button = event.target.closest('.collapse-toggle');
        var layout = button && button.parentElement;
        if (!layout || layouts().indexOf(layout) < 0) return;
        if (wide()) save(isClosed(layout) ? 'close' : 'open');
        apply(layout);
    });

    // bslib sets the panels up when the page is ready, and again when the window passes the width of a phone
    document.addEventListener('DOMContentLoaded', function () { setTimeout(apply, 0); });
    var wasWide = wide();
    window.addEventListener('resize', function () {
        if (wide() === wasWide) return;
        wasWide = wide();
        setTimeout(apply, 0);
    });
})();
