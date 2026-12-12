// The list under the plate map of a layer (template step, mod_layers.R): a text
// field per sample or well, input[data-wells] with the names of its wells.
//
// A field that was changed is sent when the user leaves it; a column pasted from
// a spreadsheet goes to this field and those after it. Both send {action: 'fill',
// rows: [{wells, text}], over, columns, nonce} to the shiny input of the editor
// (data-input of .plate-editor). The values come back in the message
// linapp-layer-list; data-saved is the text the server knows of.
// The wells of the field with the cursor are outlined on the map (row-focus); the
// rows of the wells selected on the map are marked (row-selected) and scrolled to.
(function () {
    'use strict';

    var kept = null;   // the field with the cursor while its list is drawn again

    function listOf(el) { return el.closest('.layer-list'); }
    function editorOf(el) { return el.closest('.plate-editor'); }
    function isField(el) { return !!el && !!el.matches && el.matches('.layer-list input[data-wells]'); }
    function fields(list) { return Array.prototype.slice.call(list.querySelectorAll('input[data-wells]')); }
    function wellsOf(field) { return field.dataset.wells.split(' '); }

    function send(list, rows, over, columns) {
        if (!window.Shiny || rows.length === 0) return;
        Shiny.setInputValue(editorOf(list).dataset.input,
            { action: 'fill', rows: rows, over: over, columns: columns, nonce: Date.now() },
            { priority: 'event' });
    }

    // The text is taken as saved: the answer of the server corrects it
    function take(field, text) {
        field.value = text;
        field.dataset.saved = text;
        field.classList.remove('is-invalid');
        return { wells: field.dataset.wells, text: text };
    }

    function outline(editor, field) {
        var wells = field ? wellsOf(field) : [];
        editor.querySelectorAll('.plate-map td[data-well]').forEach(function (td) {
            td.classList.toggle('row-focus', wells.indexOf(td.dataset.well) >= 0);
        });
    }

    // The list stays at the bottom of the view (sticky, see the CSS): bring the outlined well above it
    function reveal(field) {
        var list = listOf(field), td = editorOf(field).querySelector('td.row-focus'), box = list.parentElement;
        while (box && !/auto|scroll/.test(getComputedStyle(box).overflowY)) box = box.parentElement;
        if (!td || !box) return;
        var well = td.getBoundingClientRect(), top = box.getBoundingClientRect().top + 8;
        var bottom = list.getBoundingClientRect().top - 8;
        if (well.top < top) box.scrollTop -= top - well.top;
        else if (well.bottom > bottom) box.scrollTop += well.bottom - bottom;
        // A plate wider than the page has its own scroll bar
        var wrap = td.closest('.plate-map-wrap'), view = wrap.getBoundingClientRect();
        if (well.left < view.left) wrap.scrollLeft -= view.left - well.left + 8;
        else if (well.right > view.right) wrap.scrollLeft += well.right - view.right + 8;
    }

    function focusField(field) {
        field.focus();
        field.select();
    }

    document.addEventListener('focusin', function (e) {
        if (!isField(e.target)) return;
        outline(editorOf(e.target), e.target);
        requestAnimationFrame(function () { if (document.activeElement === e.target) reveal(e.target); });
    });

    document.addEventListener('focusout', function (e) {
        if (!isField(e.target) || kept) return;
        outline(editorOf(e.target), null);
        var text = e.target.value.trim();
        if (text === e.target.dataset.saved) e.target.value = text;
        else send(listOf(e.target), [take(e.target, text)], 0, 1);
    });

    document.addEventListener('keydown', function (e) {
        if (!isField(e.target) || e.isComposing) return;
        if (e.key === 'Escape') {
            e.target.value = e.target.dataset.saved;
            return;
        }
        var step = 0;
        if (e.key === 'ArrowDown' || e.key === 'Enter' && !e.shiftKey) step = 1;
        else if (e.key === 'ArrowUp' || e.key === 'Enter') step = -1;
        if (step === 0) return;
        e.preventDefault();
        var all = fields(listOf(e.target)), next = all[all.indexOf(e.target) + step];
        if (next) focusField(next);
        else if (e.key === 'Enter') e.target.blur();
    });

    document.addEventListener('paste', function (e) {
        if (!isField(e.target)) return;
        var text = e.clipboardData.getData('text');
        if (!/[\r\n\t]/.test(text)) return;   // a single value: pasted as usual
        e.preventDefault();
        var list = listOf(e.target), all = fields(list), first = all.indexOf(e.target);
        var cells = text.replace(/\r\n?/g, '\n').replace(/\n$/, '').split('\n')
            .map(function (line) { return line.split('\t'); });
        var targets = all.slice(first, first + cells.length);
        var rows = targets.map(function (field, i) { return take(field, cells[i][0].trim()); });
        var over = cells.slice(targets.length).filter(function (c) { return c[0].trim() !== ''; }).length;
        var columns = Math.max.apply(null, cells.map(function (c) { return c.length; }));
        send(list, rows, over, columns);
        focusField(targets[targets.length - 1]);
    });

    document.addEventListener('plate:selection', function (e) {
        var list = e.target.querySelector('.layer-list');
        if (!list) return;
        // One outline at a time: the cursor leaves the list for the map
        if (e.detail.length > 0 && list.contains(document.activeElement)) document.activeElement.blur();
        var first = null;
        fields(list).forEach(function (field) {
            var on = wellsOf(field).some(function (w) { return e.detail.indexOf(w) >= 0; });
            field.closest('tr').classList.toggle('row-selected', on);
            if (on && !first) first = field.closest('tr');
        });
        if (first) list.scrollTop = first.offsetTop - list.querySelector('thead').offsetHeight - 4;
    });

    // When the list is drawn again (a sample whose replicates became equal) or the map, the cursor and the outline
    // stay where they were
    $(document).on('shiny:value', function (e) {
        var field = document.activeElement;
        if (isField(field) && e.target.contains(field)) {
            kept = { list: listOf(field), field: field, well: wellsOf(field)[0], text: field.value,
                     changed: field.value !== field.dataset.saved, from: field.selectionStart, to: field.selectionEnd };
        }
        setTimeout(restore, 0);
    });
    $(document).on('shiny:idle', restore);

    function restore() {
        if (kept && !kept.field.isConnected) {
            var k = kept;
            var field = fields(k.list).filter(function (f) { return wellsOf(f).indexOf(k.well) >= 0; })[0];
            if (field) {
                if (k.changed) field.value = k.text;
                field.focus({ preventScroll: true });
                field.setSelectionRange(k.from, k.to);
            }
            kept = null;
        }
        var active = document.activeElement;
        if (!isField(active) || editorOf(active).querySelector('td.row-focus')) return;
        outline(editorOf(active), active);   // the map is new
        reveal(active);
    }

    $(function () {
        if (!window.Shiny) return;
        Shiny.addCustomMessageHandler('linapp-layer-list', function (m) {
            var list = document.getElementById(m.id);
            if (!list) return;
            var at = {};
            m.wells.forEach(function (w, i) { at[w] = i; });
            fields(list).forEach(function (field) {
                var i = at[field.dataset.wells];
                // What is being typed is not overwritten
                if (i === undefined || (field === document.activeElement && field.value !== field.dataset.saved)) return;
                if (field.value !== m.text[i]) field.value = m.text[i];
                field.dataset.saved = m.text[i];
                field.classList.toggle('is-invalid', m.refused[i]);
            });
        });
    });
})();
