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
      // The title is suggested as file name. Web browsers use the one of the whole page, and the
      // published app is a frame of it.
      var pages = [document];
      if (window.top !== window) {
        try { pages.push(window.top.document); } catch (error) { /* page of another site */ }
      }
      var titles = pages.map(function (page) { return page.title; });
      pages.forEach(function (page) { page.title = report.title; });
      frame.contentWindow.addEventListener("afterprint", function () {
        setTimeout(function () {
          pages.forEach(function (page, i) { page.title = titles[i]; });
        }, 1000);
      }, { once: true });
      frame.contentWindow.focus();
      frame.contentWindow.print();
    };
    frame.srcdoc = report.html;
    document.body.appendChild(frame);
  });
});
