// Save the report as html file, or print it: the browser offers to save it as PDF
$(function () {
  Shiny.addCustomMessageHandler("save_report", function (report) {
    var link = document.createElement("a");
    link.href = URL.createObjectURL(new Blob([report.html], { type: "text/html;charset=utf-8" }));
    link.download = report.name;
    document.body.appendChild(link);
    link.click();
    link.remove();
    setTimeout(function () { URL.revokeObjectURL(link.href); }, 60000);
  });

  Shiny.addCustomMessageHandler("print_report", function (report) {
    var former = document.getElementById("report-frame");
    if (former) former.remove();
    var frame = document.createElement("iframe");
    frame.id = "report-frame";
    frame.title = "Report";
    frame.style.cssText = "position:fixed;top:0;left:-1000px;width:800px;height:600px;border:0";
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
