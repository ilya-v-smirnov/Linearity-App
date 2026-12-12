// Buttons Back and Next (and Alt+Left / Alt+Right) leading through the steps
// of the analysis: the tabs of the navbar in order and, within each, the tabs
// of its main tab set (the first one in the tab), down to the last level. The
// order is read from the page at each use, so that a sub-tab shown or hidden
// by the server (e.g. the acceptance criteria, the quality controls) is
// followed; a hidden one is skipped. The tabs of the Help menu are not steps.
(function () {
    function shown(el) {
        for (var e = el; e && !e.classList.contains('nav'); e = e.parentElement) {
            if (getComputedStyle(e).display === 'none') return false;
        }
        return true;
    }

    // Links of the tabs of a tab set, without those of a drop-down menu
    function links(nav) {
        return Array.prototype.filter.call(nav.querySelectorAll('a[data-bs-toggle="tab"]'), function (a) {
            return !a.closest('.dropdown-menu') && shown(a);
        });
    }

    function navbar() {
        return document.querySelector('.navbar ul.nav[data-tabsetid]');
    }

    function pane(link) {
        var target = link.getAttribute('data-bs-target') || link.getAttribute('href');
        return target && target.charAt(0) === '#' ? document.getElementById(target.slice(1)) : null;
    }

    // The title of a tab, without the text of its tooltip and the number of filled wells of a layer
    function label(link) {
        var copy = link.cloneNode(true);
        copy.querySelectorAll('bslib-tooltip > :not([data-bs-toggle]), .layer-count').forEach(function (e) { e.remove(); });
        return copy.textContent.replace(/\s+/g, ' ').trim();
    }

    // The steps in order, each the path of links from the navbar to a tab
    // without sub-tabs: the sub-tabs of a tab are those of the first tab set
    // in it, at any depth (e.g. Result Summary > Samples > Replicates). A
    // tab set built by the server is followed once it is on the page
    function steps() {
        var nav = navbar();
        if (!nav) return [];
        var out = [];
        var expand = function (link, path) {
            var p = pane(link);
            var subnav = p && p.querySelector('ul.nav[data-tabsetid]');
            var subs = subnav ? links(subnav) : [];
            if (subs.length === 0) out.push(path);
            subs.forEach(function (sub) { expand(sub, path.concat([sub])); });
        };
        links(nav).forEach(function (top) { expand(top, [top]); });
        return out;
    }

    // The step shown: the one with the longest run of active links from the navbar
    function current(list) {
        var best = -1, depth = 0;
        list.forEach(function (path, i) {
            var n = 0;
            while (n < path.length && path[n].classList.contains('active')) n++;
            if (n > depth) { best = i; depth = n; }
        });
        return best;
    }

    function show(link) {
        if (link.classList.contains('active')) return;
        if (window.bootstrap && bootstrap.Tab) bootstrap.Tab.getOrCreateInstance(link).show();
        else link.click();
    }

    function go(dir) {
        var list = steps();
        var i = current(list);
        // From a tab that is not a step (Help), Next leads to the first step
        var j = i < 0 ? (dir > 0 ? 0 : -1) : i + dir;
        if (j < 0 || j >= list.length) return;
        list[j].forEach(show);
    }

    function update() {
        var bar = document.querySelector('.step-nav');
        if (!bar) return;
        var list = steps();
        var i = current(list);
        var name = function (path) { return path.map(label).join(' › '); };
        var set = function (dir, j, template, none) {
            var button = bar.querySelector('[data-dir="' + dir + '"]');
            var ok = j >= 0 && j < list.length;
            button.disabled = !ok;
            button.title = ok ? template.replace('{step}', name(list[j])) : none;
        };
        set('back', i < 0 ? -1 : i - 1, bar.dataset.backTo, bar.dataset.first);
        set('next', i < 0 ? 0 : i + 1, bar.dataset.nextTo, bar.dataset.last);
    }

    document.addEventListener('click', function (event) {
        var button = event.target.closest('.step-nav-btn');
        if (button) go(button.dataset.dir === 'next' ? 1 : -1);
    });
    // Alt+Left / Alt+Right, in place of the history of the browser
    document.addEventListener('keydown', function (event) {
        if (!event.altKey || event.ctrlKey || event.shiftKey || event.metaKey) return;
        if (event.key !== 'ArrowLeft' && event.key !== 'ArrowRight') return;
        event.preventDefault();
        go(event.key === 'ArrowRight' ? 1 : -1);
    });

    // The labels follow the tab shown and the sub-tabs the server shows or hides
    document.addEventListener('shown.bs.tab', update);
    document.addEventListener('DOMContentLoaded', update);
    if (window.jQuery) jQuery(document).on('shiny:idle shiny:value shown.bs.tab', function () { setTimeout(update, 0); });
})();
