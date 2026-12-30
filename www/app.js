/* ===========================================================================
   app.js - the browser-side behaviour for FINN-Tuner
   ===========================================================================

   A normal JavaScript file, loaded by the tags$script() line in app.R.

   Two kinds of thing live here:

     1. Plain functions the page calls directly (nav highlighting, the toast,
        the FINN chat panel).

     2. Message handlers.  R can send a message to the browser with
        session$sendCustomMessage("name", value), and the matching
        Shiny.addCustomMessageHandler("name", ...) below receives it.
   =========================================================================== */


/* ---------------------------------------------------------------------------
   Sidebar: highlight the page you are on
   --------------------------------------------------------------------------- */
function setActiveNav(id) {
  document.querySelectorAll('.sidebar-link').forEach(function (el) {
    el.classList.remove('active');
  });
  var el = document.getElementById(id);
  if (el) {
    el.classList.add('active');
  }
}


/* ---------------------------------------------------------------------------
   Toast: the little message that slides in and disappears again
   --------------------------------------------------------------------------- */
function showToast(msg) {
  var toast = document.getElementById('finn-toast');
  if (!toast) {
    return;
  }
  toast.textContent = msg;
  toast.classList.add('toast-show');
  setTimeout(function () {
    toast.classList.remove('toast-show');
  }, 2500);
}


/* ---------------------------------------------------------------------------
   Make the big numbers "pop" when you move to a new page
   --------------------------------------------------------------------------- */
function animateKPIs() {
  /* .metric-value is the Sustainability page's card.
     .hero-tile-value is the main dashboard's. Both pop on navigation. */
  document.querySelectorAll('.metric-value, .hero-tile-value').forEach(function (el) {
    el.classList.remove('kpi-pop');
    void el.offsetWidth;          /* forces the browser to restart the animation */
    el.classList.add('kpi-pop');
  });
}


/* ---------------------------------------------------------------------------
   The FINN chat panel
   --------------------------------------------------------------------------- */
var finnOpen = false;

function toggleFinn() {
  finnOpen = !finnOpen;

  var panel  = document.getElementById('finn-panel');
  var toggle = document.getElementById('finn-toggle');
  if (!panel || !toggle) {
    return;
  }

  if (finnOpen) {
    panel.classList.remove('finn-panel-closed');
    panel.classList.add('finn-panel-open');
    toggle.style.animation = 'none';

    /* Wait for the slide-in to finish before putting the cursor in the box. */
    setTimeout(function () {
      var input = document.getElementById('finn_input_box');
      if (input) {
        input.focus();
      }
      scrollFinnToBottom();
    }, 320);

  } else {
    panel.classList.remove('finn-panel-open');
    panel.classList.add('finn-panel-closed');
    toggle.style.animation = '';
  }
}

function openFinn() {
  if (!finnOpen) {
    toggleFinn();
  }
}

/* Send whatever is in the box to R, then clear the box. */
function finnAsk() {
  var input = document.getElementById('finn_input_box');
  if (!input) {
    return;
  }

  var question = input.value.trim();
  if (!question) {
    return;
  }

  Shiny.setInputValue('finn_question', question, { priority: 'event' });
  input.value = '';
}

function scrollFinnToBottom() {
  var messages = document.getElementById('finn-messages');
  if (messages) {
    messages.scrollTop = messages.scrollHeight;
  }
}


/* ---------------------------------------------------------------------------
   Messages coming from R
   --------------------------------------------------------------------------- */

/* Add one chat bubble.  textContent (not innerHTML) is used on purpose: it
   stops anything the language model returns from being treated as HTML. */
Shiny.addCustomMessageHandler('finnAppendBubble', function (d) {
  var messages = document.getElementById('finn-messages');
  if (!messages) {
    return;
  }

  var typing = document.getElementById('finn-typing');
  if (typing) {
    typing.remove();
  }

  var bubble = document.createElement('div');
  bubble.className = 'finn-bubble ' + d.cls;
  bubble.textContent = d.text;
  messages.appendChild(bubble);

  scrollFinnToBottom();
});

/* Show the three bouncing dots while we wait for an answer. */
Shiny.addCustomMessageHandler('finnTyping', function (_) {
  var messages = document.getElementById('finn-messages');
  if (!messages || document.getElementById('finn-typing')) {
    return;
  }

  var dots = document.createElement('div');
  dots.id = 'finn-typing';
  dots.className = 'finn-typing';
  dots.innerHTML =
    '<div class="finn-dot"></div>' +
    '<div class="finn-dot"></div>' +
    '<div class="finn-dot"></div>';
  messages.appendChild(dots);

  scrollFinnToBottom();
});

/* Put a suggested question into the input box. */
Shiny.addCustomMessageHandler('finnSetInput', function (text) {
  var input = document.getElementById('finn_input_box');
  if (input) {
    input.value = text;
    input.focus();
  }
});

Shiny.addCustomMessageHandler('openFinn',    function (_)   { openFinn(); });
Shiny.addCustomMessageHandler('activateNav', function (id)  { setActiveNav(id); });
Shiny.addCustomMessageHandler('showToast',   function (msg) { showToast(msg); });
Shiny.addCustomMessageHandler('animateKPIs', function (_)   { animateKPIs(); });

/* The Runtime / Cost / CO2 switches above a chart. */
Shiny.addCustomMessageHandler('setActivePill', function (d) {
  document.querySelectorAll('[data-pill-group="' + d.group + '"]').forEach(function (el) {
    el.classList.remove('active-pill');
  });
  var el = document.getElementById(d.id);
  if (el) {
    el.classList.add('active-pill');
  }
});

/* Theme swap.  Every theme colour lives in custom.css under a data-theme
   selector, so switching is one attribute change rather than a long list of
   CSS variables set from R. */
Shiny.addCustomMessageHandler('setTheme', function (key) {
  document.documentElement.setAttribute('data-theme', key);

  // Bootstrap's own widgets (inputs, dropdowns, tables) have a dark mode of
  // their own, switched by this attribute.
  document.documentElement.setAttribute('data-bs-theme', key === 'dark' ? 'dark' : 'light');

  // Tell the server, so the plotly and ggplot charts draw themselves again in
  // the new colours. A true/false value only changes when the theme goes to or
  // from dark, so clicking between the light themes does not redraw anything.
  Shiny.setInputValue('is_dark', key === 'dark');
});


/* A plotly chart inside a closed <details> is drawn at zero width. When the
   reader opens the fold, tell the page its size changed so the chart fits.
   The "toggle" event does not bubble, so it is caught on the way down. */
document.addEventListener('toggle', function (event) {
  var fold = event.target;
  if (fold && fold.classList && fold.classList.contains('finn-details') && fold.open) {
    window.dispatchEvent(new Event('resize'));
  }
}, true);
