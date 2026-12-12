// Import of an analysis file and the technical comments.
(function () {
    // The same file chosen again is uploaded again (e.g. after a cancelled replacement): a file input sends
    // nothing when its value does not change
    document.addEventListener('click', function (event) {
        if (event.target.matches && event.target.matches('input[type="file"]')) event.target.value = '';
    });

    // The comments on the Report and the Data import steps are one text: what is typed in one field, or set by
    // the server, is copied to the other. Only a field that differs is changed, so that this does not go round
    // and the cursor of the field being typed in stays in its place
    if (!window.jQuery) return;
    jQuery(document).on('input change', '.comments-sync textarea', function () {
        var source = this;
        jQuery('.comments-sync textarea').not(source).each(function () {
            if (this.value === source.value) return;
            this.value = source.value;
            jQuery(this).trigger('change');
        });
    });

    // An imported analysis has its own data: the name of the data file loaded before is cleared
    jQuery(document).on('shiny:connected', function () {
        Shiny.addCustomMessageHandler('linapp-clear-file', function (id) {
            var input = document.getElementById(id);
            if (!input) return;
            var group = input.closest('.shiny-input-container');
            group.querySelectorAll('input[type="text"]').forEach(function (text) { text.value = ''; });
            group.querySelectorAll('.progress').forEach(function (bar) { bar.style.visibility = 'hidden'; });
        });
    });
})();
