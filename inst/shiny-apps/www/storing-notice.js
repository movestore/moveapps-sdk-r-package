// Tells the user that this App is storing its result. The server cannot react until that is done, and
// shiny itself shows nothing: it reports idle before the result is stored.
$(function () {
    // a quick save shows no notice at all
    const delay = 1000;
    let timer = null;

    function setVisible(visible) {
        const notice = document.getElementById('ma_storing_result');
        if (notice) {
            notice.style.display = visible ? '' : 'none';
        }
    }

    function hide() {
        clearTimeout(timer);
        setVisible(false);
    }

    Shiny.addCustomMessageHandler('ma-storing', function (message) {
        clearTimeout(timer);
        timer = setTimeout(function () { setVisible(true); }, delay);
    });

    // stored. Not a message handler: shiny keeps one per message, and `run-markers.js` has it
    $(document).on('shiny:message', function (event) {
        const custom = event.message.custom;
        if (custom && 'ma-run-done' in custom) {
            hide();
        }
    });

    // storing failed, or the session ended for another reason
    $(document).on('shiny:disconnected', hide);
});
