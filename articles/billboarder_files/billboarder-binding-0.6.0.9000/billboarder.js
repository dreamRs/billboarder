// HTMLWidgets billboard ----

/* global HTMLWidgets, bb, Shiny */

// Proxy messages received before the chart is rendered (e.g. sent by an observer at
// app startup) are kept here, by chart id, and applied once the chart is rendered.
const billboarderPendingMessages = {};

function applyPendingMessages(id, chart) {
  const queue = billboarderPendingMessages[id];
  if (!queue) {
    return;
  }
  delete billboarderPendingMessages[id];
  queue.forEach(function(apply) {
    apply(chart);
  });
}

HTMLWidgets.widget({
  name: "billboarder",
  type: "output",

  factory: function(el, width, height) {
    let chart = null;
    let bb_opts = null;

    const head = document.head || document.getElementsByTagName("head")[0];

    // <style> elements of the chart are placed in its container (removed with the
    // widget, e.g. with removeUI()), or in <head> if there's no container.
    function styleParent() {
      return el.parentNode || head;
    }

    function safeGetChartSize() {
      return {
        width: el.clientWidth || width || 0,
        height: el.clientHeight || height || 0
      };
    }

    function upsertStyle(styleId, cssText) {
      let styleEl = document.getElementById(styleId);

      if (!styleEl) {
        styleEl = document.createElement("style");
        styleEl.id = styleId;
        styleEl.type = "text/css";
        styleParent().appendChild(styleEl);
      }

      if (styleEl.styleSheet) {
        styleEl.styleSheet.cssText = cssText;
      } else {
        styleEl.textContent = cssText;
      }
    }

    function removeStyle(styleId) {
      const styleEl = document.getElementById(styleId);
      if (styleEl && styleEl.parentNode) {
        styleEl.parentNode.removeChild(styleEl);
      }
    }

    // Scope CSS to the widget: prefix every selector of every rule,
    // including rules concatenated in one string and comma-separated selectors.
    function prefixCssWithWidgetId(css, widgetId) {
      const rules = Array.isArray(css) ? css : [css];
      return rules.map(function(rule) {
        return String(rule).replace(/([^{}]+)\{([^{}]*)\}/g, function(match, selectors, declarations) {
          const prefixed = selectors.split(",").map(function(selector) {
            return "#" + widgetId + " " + selector.trim();
          }).join(", ");
          return prefixed + " {" + declarations + "}";
        });
      }).join("\n");
    }

    function cloneEventPayload(payload) {
      return JSON.parse(JSON.stringify(payload));
    }

    function getCategoriesFromChart(ctx) {
      if (ctx && typeof ctx.categories === "function") {
        return ctx.categories() || [];
      }

      return [];
    }

    function addCategoryToDatum(ctx, datum) {
      const cloned = cloneEventPayload(datum);
      const categories = getCategoriesFromChart(ctx);

      cloned.category =
        Array.isArray(categories) && typeof cloned.index !== "undefined"
          ? categories[cloned.index] ?? null
          : null;

      return cloned;
    }

    // Send value as is to Shiny (e.g. input$<id>_click$category in R).
    // priority "event": input is invalidated even if value hasn't changed
    // (e.g. clicking twice on the same point).
    function shinySetInput(name, value, priority) {
      if (HTMLWidgets.shinyMode && typeof Shiny !== "undefined") {
        if (priority) {
          Shiny.setInputValue(name, value, { priority: priority });
        } else {
          Shiny.setInputValue(name, value);
        }
      }
    }

    // Dates are sent to Shiny as numbers (clock time in milliseconds, see R/time.R),
    // with type and time zone of x variable to restore them in R
    let timeInfo = null;

    function dateToNumber(d) {
      return d instanceof Date ? d.getTime() : d;
    }

    function timeDatum(d) {
      if (!timeInfo || !d || !(d.x instanceof Date)) {
        return d;
      }
      const datum = Object.assign({}, d);
      datum.x = dateToNumber(d.x);
      datum.time = timeInfo;
      return datum;
    }

    // input name with its type when it contains dates, for the input handler in R
    function timeInputName(name, value) {
      return value && value.time ? name + ":billboarder.time" : name;
    }

    function shinySetTimeInput(name, value, priority) {
      shinySetInput(timeInputName(name, value), value, priority);
    }

    function attachDefaultShinyCallbacks(opts) {
      opts.data = opts.data || {};

      if (typeof opts.data.onclick === "undefined") {
        opts.data.onclick = function(d) {
          shinySetTimeInput(el.id + "_click", addCategoryToDatum(this, timeDatum(d)), "event");
        };
      }

      if (typeof opts.data.onover === "undefined") {
        opts.data.onover = function(d) {
          shinySetTimeInput(el.id + "_over", addCategoryToDatum(this, timeDatum(d)));
        };
      }

      if (typeof opts.data.onselected === "undefined") {
        opts.data.onselected = function(d) {
          shinySetTimeInput(el.id + "_selected", timeDatum(d));
        };
      }

      if (typeof opts.data.onunselected === "undefined") {
        opts.data.onunselected = function(d) {
          shinySetTimeInput(el.id + "_unselected", timeDatum(d));
        };
      }

      if (opts.zoom && typeof opts.zoom.onzoom === "undefined") {
        opts.zoom.onzoom = function(domain) {
          if (timeInfo && Array.isArray(domain)) {
            shinySetTimeInput(el.id + "_zoom", { values: domain.map(dateToNumber), time: timeInfo });
          } else {
            shinySetInput(el.id + "_zoom", domain);
          }
        };
      }
    }

    // Export link (bb_export()): the PNG is generated when the link is clicked
    function setupExportLink(opts) {
      const link = document.getElementById(el.id + "-export");

      if (!link) {
        return;
      }

      if (typeof opts.export === "undefined" || opts.export === null) {
        link.style.display = "none";
        link.onclick = null;
        return;
      }

      link.innerHTML = opts.export.download_label || "Export (.png)";
      link.href = "#";
      link.style.display = "inline-block";
      link.onclick = function(event) {
        event.preventDefault();
        if (chart) {
          exportChart(chart, opts.export.filename);
        }
      };
    }

    function applyWidgetSizing(opts) {
      const size = safeGetChartSize();

      opts.size = opts.size || {};
      opts.size.width = size.width;
      opts.size.height = size.height;
    }

    function applyBillboarderSpecialStyles(opts) {
      if (
        opts.billboarderspecials &&
        typeof opts.billboarderspecials.opacity !== "undefined"
      ) {
        const css =
          "#" +
          el.id +
          " .bb-area { opacity: " +
          opts.billboarderspecials.opacity +
          " !important; }";

        upsertStyle(el.id + "-billboarder-opacity-style", css);
      } else {
        // style from a previous render (Shiny)
        removeStyle(el.id + "-billboarder-opacity-style");
      }
    }

    function applyCustomStyles(opts) {
      if (typeof opts.customStyle === "undefined" || opts.customStyle === null) {
        // style from a previous render (Shiny)
        removeStyle(el.id + "-billboarder-custom-style");
        return;
      }

      const css = prefixCssWithWidgetId(opts.customStyle, el.id);
      upsertStyle(el.id + "-billboarder-custom-style", css);
    }

    function destroyExistingChart() {
      if (chart && typeof chart.destroy === "function") {
        chart.destroy();
      }
      chart = null;
    }

    function resizeChartToContainer() {
      if (!chart || typeof chart.resize !== "function") {
        return;
      }

      const container = document.getElementById(el.id);

      if (!container) {
        return;
      }

      chart.resize({
        width: container.clientWidth,
        height: container.clientHeight
      });
    }

    function handleFlexdashboardResize() {
      if (typeof window.FlexDashboard === "undefined") {
        return;
      }

      window.requestAnimationFrame(function() {
        window.requestAnimationFrame(function() {
          if (!chart) {
            return;
          }

          if (typeof chart.flush === "function") {
            chart.flush();
          }

          resizeChartToContainer();
        });
      });
    }

    function resolveOptions(x) {
      if (x && x.bb_opts && typeof x.bb_opts.data !== "undefined") {
        return x.bb_opts;
      }

      return x.bb_empty || {};
    }

    return {
      renderValue: function(x) {
        bb_opts = resolveOptions(x);
        timeInfo = x.time || null;

        bb_opts = bb_opts || {};
        bb_opts.data = bb_opts.data || {};
        bb_opts.bindto = "#" + el.id;

        if (HTMLWidgets.shinyMode) {
          attachDefaultShinyCallbacks(bb_opts);
        }

        applyWidgetSizing(bb_opts);

        destroyExistingChart();
        chart = bb.generate(bb_opts);

        handleFlexdashboardResize();
        applyBillboarderSpecialStyles(bb_opts);
        applyCustomStyles(bb_opts);
        setupExportLink(bb_opts);
        applyPendingMessages(el.id, chart);
      },

      getChart: function() {
        return chart;
      },

      resize: function() {
        resizeChartToContainer();
      }
    };
  }
});

// Access underlying billboard instance ----

function get_billboard(id) {
  const htmlWidgetsObj = HTMLWidgets.find("#" + id);

  if (typeof htmlWidgetsObj === "undefined" || htmlWidgetsObj === null) {
    return undefined;
  }

  return htmlWidgetsObj.getChart();
}

// Shiny ----

if (HTMLWidgets.shinyMode) {
  const withChart = function(message, callback) {
    const chart = get_billboard(message.id);

    if (!chart) {
      // chart not rendered yet: apply message later (limited to avoid unbounded growth
      // if the id never matches a chart)
      const queue = billboarderPendingMessages[message.id] || [];
      if (queue.length < 100) {
        queue.push(function(renderedChart) {
          callback(renderedChart, message.data, message);
        });
      }
      billboarderPendingMessages[message.id] = queue;
      return;
    }

    callback(chart, message.data, message);
  };

  Shiny.addCustomMessageHandler("update-billboard-data", function(message) {
    withChart(message, function(chart, data) {
      chart.load(data);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-load", function(message) {
    withChart(message, function(chart, data) {
      chart.load(data);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-unload", function(message) {
    withChart(message, function(chart, data) {
      if (typeof chart.unload !== "function") {
        return;
      }

      if (data && Object.keys(data).length > 0) {
        chart.unload(data);
      } else {
        chart.unload();
      }
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-focus", function(message) {
    withChart(message, function(chart, data) {
      if (data && Array.isArray(data.ids) && data.ids.length > 0) {
        chart.focus(data.ids);
      } else {
        chart.focus();
      }
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-defocus", function(message) {
    withChart(message, function(chart, data) {
      if (data && Array.isArray(data.ids) && data.ids.length > 0) {
        chart.defocus(data.ids);
      } else {
        chart.defocus();
      }
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-axis_labels", function(message) {
    withChart(message, function(chart, data) {
      if (chart.axis && typeof chart.axis.labels === "function") {
        chart.axis.labels(data);
      }
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-xs", function(message) {
    withChart(message, function(chart, data) {
      chart.xs(data);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-categories", function(message) {
    withChart(message, function(chart, data) {
      chart.categories(data);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-regions", function(message) {
    withChart(message, function(chart, data) {
      chart.regions(data);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-groups", function(message) {
    withChart(message, function(chart, data) {
      chart.groups(data);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-legend-show", function(message) {
    withChart(message, function(chart, data) {
      if (data && data.targetIds !== null) {
        chart.legend.show(data.targetIds);
      } else {
        chart.legend.show();
      }
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-legend-hide", function(message) {
    withChart(message, function(chart, data) {
      if (data && data.targetIds !== null) {
        chart.legend.hide(data.targetIds);
      } else {
        chart.legend.hide();
      }
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-tooltip-show", function(message) {
    withChart(message, function(chart, data) {
      chart.tooltip.show(data);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-tooltip-hide", function(message) {
    withChart(message, function(chart) {
      chart.tooltip.hide();
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-hide", function(message) {
    withChart(message, function(chart, data) {
      chart.hide(data.targetIdsValue, data.options);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-show", function(message) {
    withChart(message, function(chart, data) {
      chart.show(data.targetIdsValue, data.options);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-data-names", function(message) {
    withChart(message, function(chart, data) {
      chart.data.names(data.names);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-data-colors", function(message) {
    withChart(message, function(chart, data) {
      chart.data.colors(data.colors);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-flow", function(message) {
    withChart(message, function(chart, data) {
      chart.flow(data);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-config", function(message) {
    withChart(message, function(chart, data) {
      configChart(chart, data.options || {}, data.evals, data.redraw);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-zoom", function(message) {
    withChart(message, function(chart, data) {
      zoomChart(chart, data.domain);
    });
  });

  Shiny.addCustomMessageHandler("update-billboard-export", function(message) {
    withChart(message, function(chart, data) {
      if (typeof chart.export !== "function") {
        return;
      }

      exportChart(chart, data && data.filename);
    });
  });
}

// Utils ----

// Export chart to PNG and download it, default filename: export-<date-time>.png
function exportChart(chart, filename) {
  if (!chart || typeof chart.export !== "function") {
    return;
  }

  const pad = function(n) {
    return String(n).padStart(2, "0");
  };
  const now = new Date();
  const name = filename
    ? filename
    : "export-" + now.getFullYear() + "-" + pad(now.getMonth() + 1) + "-" + pad(now.getDate()) +
      "-" + pad(now.getHours()) + "-" + pad(now.getMinutes()) + "-" + pad(now.getSeconds());

  chart.export({ mimeType: "image/png" }, function(dataUrl) {
    download(name + ".png", dataUrl);
  });
}

function download(filename, dataImage) {
  const element = document.createElement("a");
  element.setAttribute("href", dataImage);
  element.setAttribute("download", filename);
  element.style.display = "none";

  document.body.appendChild(element);
  element.click();
  document.body.removeChild(element);
}

// Evaluate JavaScript functions (JS() in R) at the given paths of an object
function evalPaths(obj, paths) {
  (paths || []).forEach(function(path) {
    let o = obj;
    for (let i = 0; i < path.length - 1; i++) {
      if (o === null || typeof o !== "object") return;
      o = o[path[i]];
    }
    const key = path[path.length - 1];
    if (o !== null && typeof o === "object" && typeof o[key] === "string") {
      o[key] = (new Function("return (" + o[key] + ");"))();
    }
  });
}

// Update options with chart.config(), nested objects are split into option paths
// until an existing option is found (e.g. {axis: {y: {max: 10}}} -> "axis.y.max")
function configChart(chart, options, evals, redraw) {
  evalPaths(options, evals);
  const config = chart.internal && chart.internal.config;
  const set = function(name, value) {
    if (config && name.replace(/\./g, "_") in config) {
      chart.config(name, value, false);
    } else if (value !== null && typeof value === "object" && !Array.isArray(value)) {
      Object.keys(value).forEach(function(key) {
        set(name + "." + key, value[key]);
      });
    } else {
      console.warn("billboarder: unknown option '" + name + "' ignored.");
    }
  };
  Object.keys(options).forEach(function(name) {
    set(name, options[name]);
  });
  if (redraw) {
    chart.flush();
  }
}

// Zoom with chart.zoom(), or by moving the selection of the subchart
// (chart.zoom() requires zoom to be enabled and doesn't update the subchart alone)
function zoomChart(chart, domain) {
  const internal = chart.internal;
  const config = internal.config;
  if (domain && config.axis_x_type === "category") {
    const categories = chart.categories();
    domain = domain.map(function(d) {
      return typeof d === "string" ? categories.indexOf(d) : d;
    });
  }
  if (config.subchart_show && internal.brush && internal.scale.subX && !internal.state.isCanvasMode) {
    internal.brush.getSelection().call(
      internal.brush.move,
      domain ? domain.map(internal.scale.subX) : null
    );
  } else if (config.zoom_enabled) {
    if (domain) {
      chart.zoom(domain);
    } else {
      chart.unzoom();
    }
  } else {
    console.warn("billboarder: bb_proxy_zoom() needs zoom or subchart to be enabled.");
  }
}
