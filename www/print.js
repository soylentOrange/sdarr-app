// Print the report, the browser offers to save it as PDF
$(function () {
  Shiny.addCustomMessageHandler("print_report", function (report) {
    var former = document.getElementById("report-frame");
    if (former) former.remove();
    var frame = document.createElement("iframe");
    frame.id = "report-frame";
    frame.title = "Report";
    frame.style.cssText = "position:absolute;left:-10px;width:0;height:0;border:0";
    frame.onload = function () {
      // the title is suggested as file name
      var title = document.title;
      document.title = report.title;
      frame.contentWindow.focus();
      frame.contentWindow.print();
      setTimeout(function () { document.title = title; }, 1000);
    };
    frame.srcdoc = report.html;
    document.body.appendChild(frame);
  });
});
