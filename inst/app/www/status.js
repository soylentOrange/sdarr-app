// Show a message when the app does not respond, e.g. since R was stopped by the web browser
$(function () {
  var limit = 75000;
  var timer = null;
  function show(visible) {
    var message = document.getElementById("no-response");
    if (message) message.hidden = !visible;
  }
  function restart() {
    clearTimeout(timer);
    show(false);
    if (document.documentElement.classList.contains("shiny-busy")) {
      timer = setTimeout(function () { show(true); }, limit);
    }
  }
  $(document).on("shiny:busy shiny:idle shiny:message", function () {
    // the class is changed after the event
    setTimeout(restart, 0);
  });
});

// Show the value that is used for an empty input
$(function () {
  Shiny.addCustomMessageHandler("placeholder", function (message) {
    var input = document.getElementById(message.id);
    if (input) input.placeholder = message.text;
  });
});
