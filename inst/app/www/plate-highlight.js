// Highlighting of wells on a plate map of imported data (data import step).
//
// Markup: a .plate-map-wrap holds wells td[data-key] and legend items
// .legend-item[data-key] (see plate_map() and plate_fill() in R). Hovering a
// well or an item with a key highlights all wells with that key and dims the
// others; a click keeps the highlight (pinned) until the same key is clicked
// again. Wells and items without a key do nothing.
(function () {
    'use strict';

    function keyed(target) {
        var el = target.closest('.plate-map-wrap [data-key]');
        return el && !el.closest('.plate-map.editable') ? el : null;
    }

    function show(wrap, key) {
        wrap.classList.toggle('highlighting', key !== null);
        wrap.querySelectorAll('[data-key]').forEach(function (el) {
            el.classList.toggle('lit', key !== null && el.dataset.key === key);
        });
    }

    function current(wrap) {
        return wrap.dataset.pinned === undefined ? null : wrap.dataset.pinned;
    }

    document.addEventListener('mouseover', function (e) {
        var el = keyed(e.target);
        if (!el) return;
        var wrap = el.closest('.plate-map-wrap');
        if (current(wrap) === null) show(wrap, el.dataset.key);
    });

    document.addEventListener('mouseout', function (e) {
        var el = keyed(e.target);
        if (!el || (e.relatedTarget && el.contains(e.relatedTarget))) return;
        var wrap = el.closest('.plate-map-wrap');
        if (current(wrap) === null) show(wrap, null);
    });

    document.addEventListener('click', function (e) {
        var el = keyed(e.target);
        if (!el) return;
        var wrap = el.closest('.plate-map-wrap');
        if (current(wrap) === el.dataset.key) {
            delete wrap.dataset.pinned;
            show(wrap, null);
        } else {
            wrap.dataset.pinned = el.dataset.key;
            show(wrap, el.dataset.key);
        }
    });
})();
