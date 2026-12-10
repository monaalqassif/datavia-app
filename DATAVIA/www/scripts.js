function applyTheme(theme) {
  document.documentElement.setAttribute("data-theme", theme);
  document.documentElement.style.colorScheme = theme;
  try { localStorage.setItem("bb_theme", theme); } catch (e) {}
  $("#bb-theme-label").text(theme === "dark" ? "Light Mode" : "Dark Mode");
  if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue("app_theme", theme);
}
function toggleBBTheme() {
  applyTheme(document.documentElement.getAttribute("data-theme") === "dark" ? "light" : "dark");
}

function resizePlots() { window.dispatchEvent(new Event("resize")); }
function isNarrow() { return window.matchMedia("(max-width: 900px)").matches; }
function bbShell() {
  var el = document.getElementById("bb-shell-root");
  return el || document.querySelector(".bb-shell");
}
function toggleBBSidebar() {
  var shell = bbShell();
  if (!shell) return;
  shell.classList.toggle("sidebar-collapsed");
  setTimeout(resizePlots, 360);
}

function bbShowPage(page) {
  document.body.setAttribute("data-page", page);
  $(".bb-nav-btn").removeClass("active").filter("[data-page='" + page + "']").addClass("active");
  var link = document.querySelector(".nav-link[data-value='" + page + "']");
  if (link && !link.classList.contains("active")) link.click();
  window.scrollTo(0, 0);
  setTimeout(resizePlots, 180);
}

var BB_FACES = ["happy", "excited", "curious", "wow", "sleepy"];

function robotInit() {
  var bot = document.getElementById("bb-robot");
  if (!bot || bot.dataset.bound === "1") return;
  bot.dataset.bound = "1";

  var head = bot.querySelector(".bb-head");
  var jumper = bot.querySelector(".bb-jumper");
  var ground = bot.querySelector(".bb-ground");
  var eyes = bot.querySelector(".bb-eyes");
  var faceTimer = null, jumpTimer = null, blinkTimer = null, idleTimer = null, laughTimer = null, sleepTimer = null, waveTimer = null, walkTimer = null;
  var asleep = false;
  var holding = false;

  function rand(a, b) { return a + Math.random() * (b - a); }
  function pick(list) { return list[Math.floor(Math.random() * list.length)]; }
  function clamp(v, lo, hi) { return Math.max(lo, Math.min(hi, v)); }
  function setFace(face) { bot.setAttribute("data-face", face); }
  function replay(el, cls) {
    if (!el) return;
    el.classList.remove(cls);
    void el.offsetWidth;
    el.classList.add(cls);
  }

  function jump() {
    replay(jumper, "is-jumping");
    replay(ground, "is-squash");
    setTimeout(function () {
      if (jumper) jumper.classList.remove("is-jumping");
      if (ground) ground.classList.remove("is-squash");
    }, 720);
  }

  function loopBlink() {
    clearTimeout(blinkTimer);
    blinkTimer = setTimeout(function () {
      if (eyes) {
        eyes.classList.add("is-blink");
        setTimeout(function () { if (eyes) eyes.classList.remove("is-blink"); }, rand(90, 170));
        if (Math.random() < 0.25) {
          setTimeout(function () {
            if (eyes) {
              eyes.classList.add("is-blink");
              setTimeout(function () { if (eyes) eyes.classList.remove("is-blink"); }, 120);
            }
          }, rand(220, 400));
        }
      }
      loopBlink();
    }, rand(1400, 5200));
  }

  function loopFace() {
    clearTimeout(faceTimer);
    faceTimer = setTimeout(function () {
      if (!holding) {
        var face = pick(BB_FACES);
        setFace(face);
        if (face === "wow" || face === "excited") jump();
      }
      loopFace();
    }, rand(1600, 3800));
  }

  function loopJump() {
    clearTimeout(jumpTimer);
    jumpTimer = setTimeout(function () { if (!holding) jump(); loopJump(); }, rand(3000, 6200));
  }

  function loopIdle() {
    clearTimeout(idleTimer);
    idleTimer = setTimeout(function () {
      var r = bot.getBoundingClientRect();
      var cx = r.left + r.width / 2, cy = r.top + r.height * 0.3;
      var dx = rand(-90, 90), dy = rand(-40, 30);
      var dist = Math.hypot(dx, dy) || 1;
      bot.style.setProperty("--bb-ex", (dx / dist * 4).toFixed(2) + "px");
      bot.style.setProperty("--bb-ey", (dy / dist * 3).toFixed(2) + "px");
      if (head) head.style.setProperty("--bb-head-tilt", clamp(dx / 90, -6, 6).toFixed(2) + "deg");
      loopIdle();
    }, rand(2600, 6000));
  }

  function laugh() {
    if (holding) return;
    replay(bot, "is-laughing");
    setFace("excited");
    clearTimeout(laughTimer);
    laughTimer = setTimeout(function () {
      if (bot) bot.classList.remove("is-laughing");
      if (!holding) setFace("happy");
    }, rand(1200, 1900));
  }

  function walk(ms) {
    if (asleep) return;
    bot.classList.add("is-walking");
    clearTimeout(walkTimer);
    walkTimer = setTimeout(function () { bot.classList.remove("is-walking"); }, ms || 2400);
  }
  window.bbRobotWalk = walk;

  function goAsleep() {
    if (asleep) return;
    asleep = true;
    clearTimeout(walkTimer);
    bot.classList.remove("is-walking");
    bot.classList.add("is-asleep");
    setFace("sleepy");
    clearTimeout(faceTimer); clearTimeout(jumpTimer); clearTimeout(blinkTimer); clearTimeout(idleTimer);
  }

  function wake() {
    if (!asleep) { armSleep(); return; }
    asleep = false;
    bot.classList.remove("is-asleep");
    replay(bot, "is-waking");
    setFace("curious");
    setTimeout(function () { bot.classList.remove("is-waking"); }, 950);
    setTimeout(function () { if (!asleep) setFace("happy"); }, 950);
    loopFace(); loopJump(); loopIdle();
    armSleep();
    walk(1800);
  }

  function armSleep() {
    clearTimeout(sleepTimer);
    sleepTimer = setTimeout(goAsleep, 16000);
  }

  function press(down) {
    holding = down;
    bot.classList.toggle("is-pressed", down);
    if (down) {
      replay(jumper, "is-press");
      setFace("wow");
    } else {
      if (jumper) jumper.classList.remove("is-press");
      setFace("excited");
      jump();
      replay(ground, "is-ripple");
      setTimeout(function () { if (ground) ground.classList.remove("is-ripple"); }, 600);
      setTimeout(function () { if (!holding) setFace("happy"); }, 1200);
    }
  }
  bot.addEventListener("pointerdown", function () { press(true); });
  bot.addEventListener("pointerup", function () { press(false); });
  bot.addEventListener("pointercancel", function () { press(false); });
  document.addEventListener("pointerup", function () { if (holding) press(false); });
  bot.addEventListener("mouseenter", function () {
    if (holding || asleep) return;
    setFace("excited");
    replay(bot, "is-waving");
    clearTimeout(waveTimer);
    waveTimer = setTimeout(function () { bot.classList.remove("is-waving"); }, 2400);
    laugh();
  });
  bot.addEventListener("mouseleave", function () { if (holding) press(false); else setFace("happy"); });

  var pending = null;
  document.addEventListener("mousemove", function (ev) {
    clearTimeout(idleTimer);
    loopIdle();
    if (pending) return;
    pending = requestAnimationFrame(function () {
      pending = null;
      var r = bot.getBoundingClientRect();
      var cx = r.left + r.width / 2, cy = r.top + r.height * 0.3;
      var dx = ev.clientX - cx, dy = ev.clientY - cy;
      var dist = Math.hypot(dx, dy) || 1;
      var reach = clamp(dist / 24, 0, 5);
      bot.style.setProperty("--bb-ex", (dx / dist * reach).toFixed(2) + "px");
      bot.style.setProperty("--bb-ey", (dy / dist * reach).toFixed(2) + "px");
      bot.style.setProperty("--bb-lx", clamp(dx / 30, -8, 8).toFixed(2) + "px");
      bot.style.setProperty("--bb-ly", clamp(dy / 30, -6, 6).toFixed(2) + "px");
      bot.style.setProperty("--bb-tilt", clamp(dx / 120, -3, 3).toFixed(2) + "deg");
      if (head) head.style.setProperty("--bb-head-tilt", clamp(dx / 90, -6, 6).toFixed(2) + "deg");
    });
  });

  ["pointermove", "pointerdown", "keydown", "wheel", "touchstart"].forEach(function (evt) {
    document.addEventListener(evt, function () { if (asleep) wake(); else armSleep(); }, { passive: true });
  });
  document.addEventListener("visibilitychange", function () {
    if (document.hidden) goAsleep(); else wake();
  });

  loopFace();
  loopJump();
  loopBlink();
  loopIdle();
  armSleep();
}

$(document).on("shiny:connected", function () {
  var saved = null;
  try { saved = localStorage.getItem("bb_theme"); } catch (e) {}
  applyTheme(saved || "light");
  robotInit();
});

$(document).on("click", "#start_journey_btn", function () {
  if (!isNarrow() && bbShell()) bbShell().classList.remove("sidebar-collapsed");
});

$(document).on("click", ".bb-nav-btn", function () {
  bbShowPage($(this).data("page"));
  if (isNarrow() && bbShell()) bbShell().classList.add("sidebar-collapsed");
});

$(function () {
  var box = document.querySelector(".bb-content");
  if (!box || !window.ResizeObserver) return;
  var timer = null, lastW = 0;
  new ResizeObserver(function (entries) {
    var w = Math.round(entries[0].contentRect.width);
    if (w === lastW) return;
    lastW = w;
    clearTimeout(timer);
    timer = setTimeout(resizePlots, 150);
  }).observe(box);
});

$(function () {
  document.body.setAttribute("data-page", "welcome");
  Shiny.addCustomMessageHandler("bb_navigate", function (page) {
    bbShowPage(page);
    if (window.bbRobotWalk) window.bbRobotWalk(2600);
  });
});
