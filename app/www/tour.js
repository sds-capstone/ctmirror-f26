// Tutorial tour using driver.js (www/driver)
// Elements are found by their Shiny ids, e.g. home_ui("home") + ns("map") = "home-map"

(function () {
  var SEEN_KEY = "ctm_tour_seen";

  function byId(id) {
    return document.getElementById(id);
  }

  // pickerInput hides the actual select, so highlight the box around it instead
  function boxAround(id, selector) {
    var el = byId(id);
    return el ? el.closest(selector) : null;
  }

  function tabLink(value) {
    return document.querySelector('.nav-link[data-value="' + value + '"]');
  }

  var steps = [
    {
      element: function () { return boxAround("sidebar-beat", ".form-group"); },
      popover: {
        title: "Pick a topic",
        description: "Start here. A beat is a topic, like Housing or Education. Choosing one narrows the list of variables below. Type in the search box to find a beat quickly.",
        side: "right", align: "start"
      }
    },
    {
      element: function () { return boxAround("sidebar-table", ".form-group"); },
      popover: {
        title: "Pick a variable",
        description: "Choose what to look at from the variables in your beat. Some variables add more dropdowns below so you can narrow it down further, for example by sex or age.",
        side: "right", align: "start"
      }
    },
    {
      element: function () { return boxAround("home-map", ".card"); },
      popover: {
        title: "Map of Connecticut towns",
        description: "Each town is shaded by its value for the variable you picked. Hover over a town to see its number. Grey towns have no data, or an estimate too uncertain to show.",
        side: "bottom", align: "center"
      }
    },
    {
      element: function () { return document.querySelector(".summary-card"); },
      popover: {
        title: "Summary",
        description: "The 3 highest and 3 lowest towns, with the Connecticut and U.S. values for comparison.",
        side: "left", align: "start"
      }
    },
    {
      element: function () { return byId("home-view_data"); },
      popover: {
        title: "See the full dataset",
        description: "Opens the Data tab with the table behind the map, where you can download it.",
        side: "top", align: "center"
      }
    },
    {
      element: function () { return byId("home-time_series"); },
      popover: {
        title: "Statewide trend",
        description: "How the value for all of Connecticut has changed over the years. Hover over a point to see its value. The shaded band shows the margin of error.",
        side: "top", align: "center"
      }
    },
    {
      element: function () { return tabLink("compare_towns"); },
      popover: {
        title: "Compare Towns",
        description: "Compare any towns with Connecticut and the U.S. over time, on the same variable.",
        side: "bottom", align: "start"
      }
    },
    {
      element: function () { return tabLink("find_variables"); },
      popover: {
        title: "Find Variables",
        description: "Can't find what you need in the sidebar? Search every variable in the American Community Survey and add it to the dashboard.",
        side: "bottom", align: "start"
      }
    },
    {
      element: function () { return tabLink("data"); },
      popover: {
        title: "Data",
        description: "See the data behind every chart and download it as a CSV file.",
        side: "bottom", align: "start"
      }
    },
    {
      element: function () { return tabLink("about"); },
      popover: {
        title: "About",
        description: "Where the data comes from, and the difference between 1-year and 5-year estimates.",
        side: "bottom", align: "start"
      }
    },
    {
      element: function () { return tabLink("help"); },
      popover: {
        title: "Help",
        description: "Step-by-step instructions and answers to common questions. You can restart this tour from the Help tab anytime.",
        side: "bottom", align: "end"
      }
    }
  ];

  var tour = null;

  function markSeen() {
    try { localStorage.setItem(SEEN_KEY, "1"); } catch (e) {}
  }

  function hasSeen() {
    try { return localStorage.getItem(SEEN_KEY) === "1"; } catch (e) { return false; }
  }

  // most steps are on Home, so switch there first (wait so the map/plot can resize)
  function goHome(then) {
    var link = tabLink("home");
    if (!link || link.classList.contains("active")) { then(); return; }
    link.click();
    setTimeout(then, 400);
  }

  function startTour() {
    if (tour && tour.isActive()) return;
    markSeen();
    goHome(function () {
      tour = window.driver.js.driver({
        steps: steps,
        showProgress: true,
        progressText: "{{current}} of {{total}}",
        nextBtnText: "Next",
        prevBtnText: "Back",
        doneBtnText: "Finish",
        popoverClass: "ctm-tour",
        stagePadding: 6,
        stageRadius: 6,
        overlayOpacity: 0.55,
        skipMissingElement: true
      });
      tour.drive();
    });
  }

  function showWelcome() {
    var el = byId("tour-welcome");
    if (!el || hasSeen()) return;
    el.addEventListener("hidden.bs.modal", markSeen, { once: true });
    bootstrap.Modal.getOrCreateInstance(el).show();
  }

  document.addEventListener("click", function (e) {
    if (e.target.closest("#tour-welcome-start")) {
      var el = byId("tour-welcome");
      el.addEventListener("hidden.bs.modal", startTour, { once: true });
      bootstrap.Modal.getOrCreateInstance(el).hide();
      return;
    }
    if (e.target.closest("[data-tour-start]")) startTour();
  });

  $(document).one("shiny:idle", showWelcome);

  // ctmTour.reset() in the console to see the welcome popup again
  window.ctmTour = {
    start: startTour,
    reset: function () { try { localStorage.removeItem(SEEN_KEY); } catch (e) {} }
  };
})();
