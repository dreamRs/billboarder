HTMLWidgets.widget({

  name: 'bauge',

  type: 'output',

  factory: function(el, width, height) {

    var bauge = null;
    var currentKey = null;

    function containerSize() {
      return {
        width: el.clientWidth || width || 0,
        height: el.clientHeight || height || 0
      };
    }

    // Serialize options except the value of the gauge, functions included
    // (e.g. label format), to know if the chart must be generated again.
    function configKey(x) {
      var copy = Object.assign({}, x, { data: Object.assign({}, x.data) });
      copy.data.json = Object.keys(x.data.json || {});
      return JSON.stringify(copy, function(key, value) {
        return typeof value === 'function' ? value.toString() : value;
      });
    }

    function generate(x) {
      if (bauge !== null) {
        bauge.destroy();
      }
      var opts = Object.assign({}, x, { bindto: '#' + el.id });
      var size = containerSize();
      if (size.width > 0 && size.height > 0) {
        opts.size = size;
      }
      bauge = bb.generate(opts);
    }

    return {

      renderValue: function(x) {
        var key = configKey(x);
        if (bauge === null || key !== currentKey) {
          // first render, or options other than the value changed (colors, steps, label, ...)
          generate(x);
        } else {
          // only the value changed: update with transition
          bauge.load({ json: x.data.json });
        }
        currentKey = key;
      },

      resize: function(width, height) {
        if (bauge !== null && width > 0 && height > 0) {
          bauge.resize({ width: width, height: height });
        }
      },

      getChart: function() {
        return bauge;
      }

    };
  }
});
