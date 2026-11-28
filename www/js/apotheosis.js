// ===========================================================================
// Project Apotheosis: pequenos comportamentos no navegador
//  1. Alternar modo claro/escuro (lembrando a escolha no navegador)
//  2. Avisar o servidor que o usuário está ativo (para o encerramento por
//     inatividade). Só um "sinal de vida" a cada 30 s no máximo; nenhum dado
//     pessoal é enviado.
// ===========================================================================
(function () {
  function aplicarTema(escuro) {
    document.body.classList.toggle("modo-escuro", escuro);
    try { localStorage.setItem("apotheosis-tema", escuro ? "escuro" : "claro"); } catch (e) {}
  }

  document.addEventListener("DOMContentLoaded", function () {
    var salvo = null;
    try { salvo = localStorage.getItem("apotheosis-tema"); } catch (e) {}
    var prefereEscuro = window.matchMedia && window.matchMedia("(prefers-color-scheme: dark)").matches;
    aplicarTema(salvo ? salvo === "escuro" : prefereEscuro);
  });

  document.addEventListener("click", function (evento) {
    if (evento.target.closest && evento.target.closest("#alternar_tema")) {
      aplicarTema(!document.body.classList.contains("modo-escuro"));
    }
  });

  var ultimoEnvio = 0;
  function sinalizarAtividade() {
    var agora = Date.now();
    if (agora - ultimoEnvio < 30000 || !window.Shiny || !Shiny.setInputValue) return;
    ultimoEnvio = agora;
    Shiny.setInputValue("atividade_usuario", agora);
  }
  ["click", "keydown", "mousemove", "scroll", "touchstart"].forEach(function (tipo) {
    document.addEventListener(tipo, sinalizarAtividade, { passive: true });
  });
})();
