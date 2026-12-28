(() => {
  let lastSent;
  function allowed() {
    const shorterSide = Math.min(window.screen.width, window.screen.height);
    return window.innerWidth >= 768 && shorterSide >= 600;
  }
  function update() {
    const supported = allowed();
    document.documentElement.classList.toggle('device-blocked', !supported);
    if (window.Shiny && Shiny.setInputValue && lastSent !== supported) {
      lastSent = supported;
      Shiny.setInputValue('device_allowed', supported, {priority: 'event'});
    }
  }
  // Set before app controls are rendered; repeat when the Shiny socket connects.
  document.addEventListener('DOMContentLoaded', update);
  window.addEventListener('resize', update);
  window.addEventListener('orientationchange', update);
  if (window.jQuery) jQuery(document).on('shiny:connected', () => { lastSent = undefined; update(); });
  update();
})();
