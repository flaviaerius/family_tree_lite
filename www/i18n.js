// Botão EN | PT da navbar.
//
// O idioma escolhido fica no localStorage (padrão: inglês) e vai para o
// servidor como `input$lang`. O servidor redesenha tudo o que depende de
// `lang()` e devolve, pela mensagem "i18n", os textos da UI fixa: os elementos
// com `data-i18n` (texto) e `data-i18n-title` (title/aria-label), além dos
// placeholders das caixas de parentesco. Os textos vêm de R/i18n.R.

(function () {
  var STORAGE_KEY = "family_tree_lite_lang";
  var PLACEHOLDERS = { kin_a: "kin.placeholder", kin_b: "kin.placeholder" };
  var dict = {};
  var registered = false;

  function storedLang() {
    try {
      var l = window.localStorage.getItem(STORAGE_KEY);
      return l === "pt" || l === "en" ? l : "en";
    } catch (e) {
      return "en";
    }
  }

  function markActive(lang) {
    var buttons = document.querySelectorAll(".lang-toggle [data-lang]");
    for (var i = 0; i < buttons.length; i++) {
      var on = buttons[i].getAttribute("data-lang") === lang;
      buttons[i].classList.toggle("active", on);
      buttons[i].setAttribute("aria-pressed", on ? "true" : "false");
    }
    document.documentElement.lang = lang === "pt" ? "pt-BR" : "en";
  }

  function modalOpen() {
    var m = document.getElementById("shiny-modal");
    return !!(m && m.classList.contains("show"));
  }

  // `modal_open` vai antes de `lang`, na mesma leva: o servidor usa para
  // reabrir no idioma novo o modal que estiver aberto.
  function send(lang) {
    markActive(lang);
    Shiny.setInputValue("modal_open", modalOpen());
    Shiny.setInputValue("lang", lang);
  }

  function applyStatic() {
    var els = document.querySelectorAll("[data-i18n]");
    for (var i = 0; i < els.length; i++) {
      var t = dict[els[i].getAttribute("data-i18n")];
      if (t != null) els[i].textContent = t;
    }
    els = document.querySelectorAll("[data-i18n-title]");
    for (var j = 0; j < els.length; j++) {
      var title = dict[els[j].getAttribute("data-i18n-title")];
      if (title != null) {
        els[j].title = title;
        els[j].setAttribute("aria-label", title);
      }
    }
    Object.keys(PLACEHOLDERS).forEach(function (id) {
      var text = dict[PLACEHOLDERS[id]];
      var sel = document.getElementById(id);
      var sz = sel && sel.selectize;
      if (text == null || !sz) return;
      sz.settings.placeholder = text;
      if (typeof sz.updatePlaceholder === "function") {
        sz.updatePlaceholder();
      } else {
        sz.$control_input.attr("placeholder", text);
      }
    });
  }

  function register() {
    if (registered || !window.Shiny || !Shiny.addCustomMessageHandler) return;
    registered = true;
    Shiny.addCustomMessageHandler("i18n", function (msg) {
      dict = msg || {};
      applyStatic();
    });
  }

  document.addEventListener("click", function (e) {
    var b = e.target.closest && e.target.closest(".lang-toggle [data-lang]");
    if (!b || !window.Shiny) return;
    var lang = b.getAttribute("data-lang");
    try {
      window.localStorage.setItem(STORAGE_KEY, lang);
    } catch (err) {
      // Sem localStorage (navegação privada): vale só para esta visita.
    }
    send(lang);
  });

  function init() {
    markActive(storedLang());
    register();
    $(document).on("shiny:connected", function () {
      register();
      send(storedLang());
    });
    // Se a conexão abriu antes deste script, o evento já passou.
    if (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected()) {
      send(storedLang());
    }
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", init);
  } else {
    init();
  }
})();
