

// الثيم والقائمة الجانبية
function applyTheme(theme) {
  document.documentElement.setAttribute("data-theme", theme);
  try { localStorage.setItem("bb_theme_v2", theme); } catch (e) {}
  $("#bb-theme-label").text(theme === "dark" ? "Light Mode" : "Dark Mode");
  $("#bb-theme-icon").text(theme === "dark" ? "☀️" : "🌙");
  if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue("app_theme", theme);
}
function toggleBBTheme() {
  applyTheme(document.documentElement.getAttribute("data-theme") === "dark" ? "light" : "dark");
}
function resizePlots() { window.dispatchEvent(new Event("resize")); }
function isNarrow() { return window.matchMedia("(max-width: 900px)").matches; }
function toggleBBSidebar() {
  $("#bb-shell-root").toggleClass("sidebar-collapsed");
  setTimeout(resizePlots, 360);
}
$(document).on("shiny:connected", function () {
  var saved = null;
  try { saved = localStorage.getItem("bb_theme_v2"); } catch (e) {}
  applyTheme(saved || "dark");
});
// على الشاشات الكبيرة القائمة تفتح مع Get Started، وعلى الموبايل تفضل مقفولة
$(document).on("click", "#start_journey_btn", function () {
  if (!isNarrow()) $("#bb-shell-root").removeClass("sidebar-collapsed");
});
// على الموبايل: اختيار صفحة يقفل القائمة
$(document).on("click", ".bb-nav-btn", function () {
  if (isNarrow()) $("#bb-shell-root").addClass("sidebar-collapsed");
});
// إعادة رسم الرسومات لما عرض المحتوى يتغير (تصغير الشاشة / فتح القائمة)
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

// التنقل بين الصفحات
$(function () {
  document.body.setAttribute("data-page", "welcome");
  Shiny.addCustomMessageHandler("bb_navigate", function (page) {
    document.body.setAttribute("data-page", page);
    $(".bb-nav-btn").removeClass("active").filter("[data-page='" + page + "']").addClass("active");
    $("#bb-page-wrapper").removeClass("bb-page-enter").width();
    $("#bb-page-wrapper").addClass("bb-page-enter");
    setTimeout(resizePlots, 180);
    window.scrollTo(0, 0);
  });
});

// الروبوت يتبع الماوس
$(document).on("mousemove", function (e) {
  if (isNarrow()) return;
  var robot = document.getElementById("bb-robot-scene");
  if (!robot) return;
  var r = robot.getBoundingClientRect();
  var clamp = function (v) { return Math.max(-1, Math.min(1, v / 400)); };
  var x = clamp(e.clientX - r.left - r.width / 2), y = clamp(e.clientY - r.top - r.height / 2);
  robot.style.transform = "rotateY(" + x * 18 + "deg) rotateX(" + -y * 14 + "deg)";
});

// شبكة عصبية ثلاثية الأبعاد خلف الروبوت
$(function () {
  var box = document.querySelector(".bb-landing-visual");
  if (!box) return;
  var canvas = document.getElementById("bb-cloud") || box.insertBefore(document.createElement("canvas"), box.firstChild);
  canvas.id = "bb-cloud";
  canvas.style.cssText = "position:absolute;left:0;top:0;width:100%;height:100%;pointer-events:none";
  box.style.position = "relative";
  var g = canvas.getContext("2d");
  var still = window.matchMedia("(prefers-reduced-motion: reduce)").matches;

  // 1) توزيع العقد بالتساوي على سطح كرة
  var N = 90, nodes = [], links = [];
  for (var i = 0; i < N; i++) {
    var y = 1 - 2 * (i + 0.5) / N, r = Math.sqrt(1 - y * y), a = i * 2.39996;
    nodes.push([r * Math.cos(a), y, r * Math.sin(a)]);
  }
  // 2) توصيل العقد القريبة من بعض
  nodes.forEach(function (p, i) {
    nodes.forEach(function (q, j) {
      if (j > i && Math.hypot(p[0] - q[0], p[1] - q[1], p[2] - q[2]) < 0.5) links.push([i, j]);
    });
  });

  // 3) تحويل النقطة من 3D إلى 2D مع الدوران
  function project(p, t, R) {
    var x = p[0] * Math.cos(t) - p[2] * Math.sin(t), z = p[0] * Math.sin(t) + p[2] * Math.cos(t);
    var y = p[1] * Math.cos(0.35) - z * Math.sin(0.35);
    z = p[1] * Math.sin(0.35) + z * Math.cos(0.35);
    var s = 2.6 / (2.6 - z);
    return { x: x * R * s, y: y * R * s, s: s, d: (z + 1) / 2 };
  }
  function circle(x, y, rx, ry, start, end) {
    g.beginPath();
    g.ellipse(x, y, rx, ry, 0, start, end);
  }

  function draw(ms) {
    var w = canvas.clientWidth, h = canvas.clientHeight, t = ms / 1000;
    if (w && h) {
      var k = window.devicePixelRatio || 1;
      canvas.width = w * k; canvas.height = h * k;
      g.setTransform(k, 0, 0, k, w * k / 2, h * k / 2);
      var R = Math.min(w, h) * 0.36;
      // ألوان أغمق في الوضع الفاتح علشان تبان
      var light = document.documentElement.getAttribute("data-theme") === "light";

      var glow = g.createRadialGradient(0, 0, 0, 0, 0, R * 1.3);
      glow.addColorStop(0, "rgba(124,58,237,0.4)");
      glow.addColorStop(1, "rgba(124,58,237,0)");
      g.fillStyle = glow;
      circle(0, 0, R * 1.3, R * 1.3, 0, 7); g.fill();

      var pts = nodes.map(function (p) { return project(p, t * 0.25, R); });
      links.forEach(function (l, n) {
        var a = pts[l[0]], b = pts[l[1]], depth = (a.d + b.d) / 2;
        g.strokeStyle = (light ? "rgba(76,29,149," : "rgba(139,120,250,") + (light ? 0.2 + depth * 0.6 : 0.06 + depth * 0.4) + ")";
        g.lineWidth = 0.5 + depth;
        g.beginPath(); g.moveTo(a.x, a.y); g.lineTo(b.x, b.y); g.stroke();
        // إشارة ضوئية تتحرك على بعض الوصلات
        if (n % 9 === 0) {
          var f = (t * 0.8 + n * 0.137) % 1;
          g.fillStyle = (light ? "rgba(14,116,144," : "rgba(103,232,249,") + (0.3 + depth * 0.7) + ")";
          g.shadowColor = "#22D3EE"; g.shadowBlur = 12;
          circle(a.x + (b.x - a.x) * f, a.y + (b.y - a.y) * f, 2.6, 2.6, 0, 7); g.fill();
          g.shadowBlur = 0;
        }
      });
      pts.forEach(function (p, i) {
        g.fillStyle = "rgba(" + (i % 7 ? (light ? "91,33,182" : "196,181,253") : (light ? "190,24,93" : "244,114,182")) + "," + (0.25 + p.d * 0.75) + ")";
        circle(p.x, p.y, 2.4 * p.s * (0.5 + p.d), 2.4 * p.s * (0.5 + p.d), 0, 7); g.fill();
      });

      // منصة هولوجرام: حلقات متقطعة تدور
      [0.55, 0.8, 1.05].forEach(function (size, i) {
        g.strokeStyle = (light ? "rgba(14,116,144," : "rgba(34,211,238,") + (light ? 0.95 - i * 0.2 : 0.65 - i * 0.18) + ")";
        g.lineWidth = 2;
        g.setLineDash([R * size * 0.5, R * 0.12]);
        g.lineDashOffset = (i % 2 ? 1 : -1) * t * 40;
        circle(0, R * 1.14, R * size, R * size * 0.18, 0, 7); g.stroke();
      });
      g.setLineDash([]);
    }
    if (!still || !w || !h) requestAnimationFrame(draw);
  }
  requestAnimationFrame(draw);
});
