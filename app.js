(() => {
  "use strict";

  const STORAGE_KEYS = {
    theme: "calc.theme",
    mode: "calc.mode",
    angleUnit: "calc.angleUnit",
    history: "calc.history",
    memory: "calc.memory",
  };

  const MAX_HISTORY = 30;
  const FUNCTIONS = new Set(["sin", "cos", "tan", "log", "ln", "sqrt", "abs"]);
  const CONSTANTS = {
    pi: Math.PI,
    e: Math.E,
  };

  /**
   * Clean IEEE 754 floating-point noise (e.g. 0.1 + 0.2 -> 0.3, sin(30 deg) -> 0.5).
   */
  function normalizeNumber(value) {
    if (!Number.isFinite(value)) {
      throw new Error("Math error");
    }
    if (Math.abs(value) < 1e-14) {
      return 0;
    }
    const rounded = Number(value.toPrecision(12));
    return Object.is(rounded, -0) ? 0 : rounded;
  }

  /**
   * Format a number cleanly for display.
   */
  function formatNumber(value) {
    if (!Number.isFinite(value)) {
      return "Error";
    }
    const clean = normalizeNumber(value);
    const abs = Math.abs(clean);
    if (abs !== 0 && (abs >= 1e12 || abs < 1e-9)) {
      return clean.toExponential(8).replace(/\.?0+e/, "e");
    }
    return String(clean);
  }

  function factorial(n) {
    if (!Number.isInteger(n) || n < 0) {
      throw new Error("Invalid factorial");
    }
    if (n > 170) {
      throw new Error("Overflow");
    }
    let res = 1;
    for (let i = 2; i <= n; i += 1) {
      res *= i;
    }
    return res;
  }

  /**
   * Tokenize an expression string into typed tokens.
   */
  function tokenize(raw) {
    const input = raw
      .replace(/×/g, "*")
      .replace(/÷/g, "/")
      .replace(/−/g, "-")
      .replace(/π/g, "pi")
      .replace(/√/g, "sqrt")
      .trim();

    if (!input) {
      throw new Error("Empty expression");
    }

    const tokens = [];
    let i = 0;

    while (i < input.length) {
      const ch = input[i];

      if (/\s/.test(ch)) {
        i += 1;
        continue;
      }

      if (/[0-9.]/.test(ch)) {
        let numStr = "";
        let hasDot = false;
        while (i < input.length && /[0-9.]/.test(input[i])) {
          if (input[i] === ".") {
            if (hasDot) throw new Error("Invalid number");
            hasDot = true;
          }
          numStr += input[i];
          i += 1;
        }
        // Scientific notation like 1e-5 or 2.5e+8 (only if followed by digits)
        if (i < input.length && (input[i] === "e" || input[i] === "E")) {
          const rest = input.slice(i + 1);
          const expMatch = rest.match(/^[+-]?\d+/);
          if (expMatch) {
            numStr += input[i] + expMatch[0];
            i += 1 + expMatch[0].length;
          }
        }
        if (numStr === ".") {
          throw new Error("Invalid number");
        }
        const val = Number(numStr);
        if (!Number.isFinite(val)) {
          throw new Error("Invalid number");
        }
        tokens.push({ type: "number", value: val });
        continue;
      }

      if (/[a-zA-Z]/.test(ch)) {
        let ident = "";
        while (i < input.length && /[a-zA-Z]/.test(input[i])) {
          ident += input[i];
          i += 1;
        }
        const lower = ident.toLowerCase();
        if (FUNCTIONS.has(lower)) {
          tokens.push({ type: "func", value: lower });
        } else if (Object.prototype.hasOwnProperty.call(CONSTANTS, lower)) {
          tokens.push({ type: "number", value: CONSTANTS[lower] });
        } else {
          throw new Error(`Unknown token: ${ident}`);
        }
        continue;
      }

      if ("+-*/^%!".includes(ch)) {
        tokens.push({ type: "op", value: ch });
        i += 1;
        continue;
      }

      if (ch === "(" || ch === ")") {
        tokens.push({ type: "paren", value: ch });
        i += 1;
        continue;
      }

      throw new Error(`Unexpected character: ${ch}`);
    }

    return insertImplicitMultiplication(tokens);
  }

  function isValueEnd(token) {
    if (!token) return false;
    return (
      token.type === "number" ||
      (token.type === "paren" && token.value === ")") ||
      (token.type === "op" && (token.value === "!" || token.value === "%"))
    );
  }

  function isValueStart(token) {
    if (!token) return false;
    return (
      token.type === "number" ||
      token.type === "func" ||
      (token.type === "paren" && token.value === "(")
    );
  }

  function insertImplicitMultiplication(tokens) {
    const out = [];
    for (let i = 0; i < tokens.length; i += 1) {
      const prev = out[out.length - 1];
      const curr = tokens[i];
      if (isValueEnd(prev) && isValueStart(curr)) {
        out.push({ type: "op", value: "*" });
      }
      out.push(curr);
    }
    return out;
  }

  /**
   * Recursive-descent evaluator with full operator precedence:
   *   Expr   -> Term (('+' | '-') Term)*
   *   Term   -> Power (('*' | '/') Power)*
   *   Power  -> Unary ('^' Power)?
   *   Unary  -> ('+' | '-') Unary | Postfix
   *   Postfix-> Primary ('!' | '%')*
   *   Primary-> NUMBER | FUNC '(' Expr ')' | '(' Expr ')'
   */
  function evaluateExpression(raw, angleUnit = "DEG") {
    const tokens = tokenize(raw);
    let pos = 0;

    function peek() {
      return tokens[pos];
    }

    function consume() {
      const tok = tokens[pos];
      pos += 1;
      return tok;
    }

    function parseExpr() {
      let left = parseTerm();
      while (peek() && peek().type === "op" && (peek().value === "+" || peek().value === "-")) {
        const op = consume().value;
        const right = parseTerm();
        left = op === "+" ? left + right : left - right;
      }
      return left;
    }

    function parseTerm() {
      let left = parsePower();
      while (peek() && peek().type === "op" && (peek().value === "*" || peek().value === "/")) {
        const op = consume().value;
        const right = parsePower();
        if (op === "/") {
          if (right === 0) {
            throw new Error("Cannot divide by zero");
          }
          left /= right;
        } else {
          left *= right;
        }
      }
      return left;
    }

    function parsePower() {
      const base = parseUnary();
      if (peek() && peek().type === "op" && peek().value === "^") {
        consume();
        const exponent = parsePower();
        const result = Math.pow(base, exponent);
        if (!Number.isFinite(result)) {
          throw new Error("Math error");
        }
        return result;
      }
      return base;
    }

    function parseUnary() {
      if (peek() && peek().type === "op" && (peek().value === "+" || peek().value === "-")) {
        const op = consume().value;
        const val = parseUnary();
        return op === "-" ? -val : val;
      }
      return parsePostfix();
    }

    function parsePostfix() {
      let val = parsePrimary();
      while (peek() && peek().type === "op" && (peek().value === "!" || peek().value === "%")) {
        const op = consume().value;
        if (op === "!") {
          val = factorial(val);
        } else {
          val /= 100;
        }
      }
      return val;
    }

    function applyFunction(name, arg) {
      const toRad = (deg) => (deg * Math.PI) / 180;
      const angle = angleUnit === "DEG" ? toRad(arg) : arg;

      switch (name) {
        case "sin":
          return normalizeNumber(Math.sin(angle));
        case "cos":
          return normalizeNumber(Math.cos(angle));
        case "tan": {
          const cosVal = normalizeNumber(Math.cos(angle));
          if (cosVal === 0) {
            throw new Error("Undefined");
          }
          return normalizeNumber(Math.tan(angle));
        }
        case "log":
          if (arg <= 0) throw new Error("Domain error");
          return normalizeNumber(Math.log10(arg));
        case "ln":
          if (arg <= 0) throw new Error("Domain error");
          return normalizeNumber(Math.log(arg));
        case "sqrt":
          if (arg < 0) throw new Error("Domain error");
          return normalizeNumber(Math.sqrt(arg));
        case "abs":
          return Math.abs(arg);
        default:
          throw new Error(`Unknown function: ${name}`);
      }
    }

    function parsePrimary() {
      const tok = peek();
      if (!tok) {
        throw new Error("Incomplete expression");
      }

      if (tok.type === "number") {
        consume();
        return tok.value;
      }

      if (tok.type === "func") {
        const fn = consume().value;
        if (!peek() || peek().type !== "paren" || peek().value !== "(") {
          throw new Error("Expected '(' after function");
        }
        consume();
        const arg = parseExpr();
        if (!peek() || peek().type !== "paren" || peek().value !== ")") {
          throw new Error("Missing ')'");
        }
        consume();
        return applyFunction(fn, arg);
      }

      if (tok.type === "paren" && tok.value === "(") {
        consume();
        const val = parseExpr();
        if (!peek() || peek().type !== "paren" || peek().value !== ")") {
          throw new Error("Missing ')'");
        }
        consume();
        return val;
      }

      throw new Error("Syntax error");
    }

    const result = parseExpr();
    if (pos < tokens.length) {
      throw new Error("Unexpected token");
    }
    return normalizeNumber(result);
  }

  /**
   * Auto-close unmatched open parentheses for forgiving evaluation on '='.
   */
  function balanceParentheses(expr) {
    let open = 0;
    for (const ch of expr) {
      if (ch === "(") open += 1;
      else if (ch === ")") open = Math.max(0, open - 1);
    }
    return expr + ")".repeat(open);
  }

  /**
   * Pretty-print internal expression string for display.
   */
  function formatExpressionForDisplay(expr) {
    return expr
      .replace(/\*/g, "×")
      .replace(/\//g, "÷")
      .replace(/([eE])?-/g, (match, expPrefix) => (expPrefix ? match : "−"))
      .replace(/\bpi\b/g, "π")
      .replace(/\bsqrt\(/g, "√(");
  }

  // Export engine helpers for Node verification tests without requiring DOM
  if (typeof module !== "undefined" && module.exports) {
    module.exports = {
      evaluateExpression,
      balanceParentheses,
      formatNumber,
      normalizeNumber,
      formatExpressionForDisplay,
    };
  }

  if (typeof document === "undefined") {
    return;
  }

  // --- UI State & DOM Controller ---
  const state = {
    expr: "",
    lastExpr: "",
    lastResult: "0",
    justEvaluated: false,
    hasError: false,
    mode: localStorage.getItem(STORAGE_KEYS.mode) || "standard",
    angleUnit: localStorage.getItem(STORAGE_KEYS.angleUnit) || "DEG",
    theme: localStorage.getItem(STORAGE_KEYS.theme) || "dark",
    memory: Number(localStorage.getItem(STORAGE_KEYS.memory) || "0") || 0,
    hasMemory: localStorage.getItem(STORAGE_KEYS.memory) !== null && Number(localStorage.getItem(STORAGE_KEYS.memory)) !== 0,
    history: loadHistory(),
    historyOpen: false,
  };

  const els = {
    card: document.querySelector(".calculator-card"),
    modeButtons: document.querySelectorAll(".mode-btn"),
    angleToggle: document.getElementById("angle-toggle"),
    historyToggle: document.getElementById("history-toggle"),
    themeToggle: document.getElementById("theme-toggle"),
    memoryBadge: document.getElementById("memory-badge"),
    expressionDisplay: document.getElementById("expression-display"),
    resultDisplay: document.getElementById("result-display"),
    scientificKeys: document.getElementById("scientific-keys"),
    historyPanel: document.getElementById("history-panel"),
    historyList: document.getElementById("history-list"),
    historyEmpty: document.getElementById("history-empty"),
    clearHistoryBtn: document.getElementById("clear-history"),
  };

  function loadHistory() {
    try {
      const parsed = JSON.parse(localStorage.getItem(STORAGE_KEYS.history) || "[]");
      return Array.isArray(parsed) ? parsed : [];
    } catch {
      return [];
    }
  }

  function saveHistory() {
    localStorage.setItem(STORAGE_KEYS.history, JSON.stringify(state.history));
  }

  function applyTheme(theme) {
    state.theme = theme;
    document.documentElement.setAttribute("data-theme", theme);
    localStorage.setItem(STORAGE_KEYS.theme, theme);
  }

  function applyMode(mode) {
    state.mode = mode === "scientific" ? "scientific" : "standard";
    const isSci = state.mode === "scientific";
    els.scientificKeys.classList.toggle("hidden", !isSci);
    els.angleToggle.classList.toggle("hidden", !isSci);
    els.card.classList.toggle("is-scientific", isSci);
    els.modeButtons.forEach((btn) => {
      const active = btn.dataset.mode === state.mode;
      btn.classList.toggle("is-active", active);
      btn.setAttribute("aria-selected", String(active));
    });
    localStorage.setItem(STORAGE_KEYS.mode, state.mode);
  }

  function applyAngleUnit(unit) {
    state.angleUnit = unit === "RAD" ? "RAD" : "DEG";
    els.angleToggle.textContent = state.angleUnit;
    els.angleToggle.setAttribute(
      "aria-label",
      `Angle unit: ${state.angleUnit === "DEG" ? "Degrees" : "Radians"}`
    );
    localStorage.setItem(STORAGE_KEYS.angleUnit, state.angleUnit);
  }

  function renderDisplay() {
    els.memoryBadge.classList.toggle("hidden", !state.hasMemory);
    els.resultDisplay.classList.toggle("is-error", state.hasError);

    if (state.hasError) {
      els.expressionDisplay.textContent = formatExpressionForDisplay(state.lastExpr);
      els.resultDisplay.textContent = state.lastResult;
      return;
    }

    if (state.justEvaluated) {
      els.expressionDisplay.textContent = `${formatExpressionForDisplay(state.lastExpr)} =`;
      els.resultDisplay.textContent = state.lastResult;
    } else {
      els.expressionDisplay.textContent = state.expr ? formatExpressionForDisplay(state.expr) : "";
      els.resultDisplay.textContent = getMainReadout();
    }
    els.resultDisplay.scrollLeft = els.resultDisplay.scrollWidth;
  }

  function getMainReadout() {
    if (!state.expr) return "0";
    // Show live preview or active trailing operand cleanly
    const trailingNum = state.expr.match(
      /(?:\(-?\d+\.?\d*(?:[eE][+-]?\d+)?\)|-?(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?|\bpi\b|\be\b)$/
    );
    if (trailingNum && !/[+\-*/^(]$/.test(state.expr)) {
      return formatExpressionForDisplay(trailingNum[0]);
    }
    return formatExpressionForDisplay(state.expr);
  }

  function renderHistory() {
    els.historyList.innerHTML = "";
    els.historyEmpty.classList.toggle("hidden", state.history.length > 0);

    state.history.forEach((item) => {
      const li = document.createElement("li");
      const btn = document.createElement("button");
      btn.type = "button";
      btn.className = "history-item";
      btn.innerHTML = `<span class="history-expr"></span><span class="history-val"></span>`;
      btn.querySelector(".history-expr").textContent = `${formatExpressionForDisplay(item.expr)} =`;
      btn.querySelector(".history-val").textContent = item.result;
      btn.addEventListener("click", () => {
        state.expr = item.result;
        state.lastExpr = item.expr;
        state.lastResult = item.result;
        state.justEvaluated = false;
        state.hasError = false;
        renderDisplay();
      });
      li.appendChild(btn);
      els.historyList.appendChild(li);
    });
  }

  function resetIfErrorOrEvaluated(keepResultForOperator = false) {
    if (state.hasError) {
      state.expr = "";
      state.lastExpr = "";
      state.lastResult = "0";
      state.hasError = false;
      state.justEvaluated = false;
      return;
    }
    if (state.justEvaluated) {
      state.expr = keepResultForOperator ? state.lastResult : "";
      state.justEvaluated = false;
    }
  }

  function appendDigit(digit) {
    resetIfErrorOrEvaluated(false);
    // Prevent multiple leading zeros on a standalone integer segment
    const segmentMatch = state.expr.match(/(^|[+\-*/^(\s])0$/);
    if (segmentMatch) {
      if (digit === "0") return;
      state.expr = state.expr.slice(0, -1) + digit;
    } else {
      state.expr += digit;
    }
    renderDisplay();
  }

  function appendDecimal() {
    resetIfErrorOrEvaluated(false);
    if (!state.expr || /[+\-*/^(\s]$/.test(state.expr)) {
      state.expr += "0.";
      renderDisplay();
      return;
    }
    const lastToken = state.expr.match(/[0-9.]+$/);
    if (lastToken && lastToken[0].includes(".")) {
      return;
    }
    if (/(?:\)|pi|e|!|%)$/.test(state.expr)) {
      state.expr += "*0.";
    } else {
      state.expr += ".";
    }
    renderDisplay();
  }

  function appendOperator(op) {
    if (state.hasError) {
      resetIfErrorOrEvaluated(false);
      if (op === "-") {
        state.expr = "-";
        renderDisplay();
      }
      return;
    }
    if (state.justEvaluated) {
      state.expr = state.lastResult;
      state.justEvaluated = false;
    }
    if (!state.expr) {
      if (op === "-") {
        state.expr = "-";
      } else {
        state.expr = `0${op}`;
      }
      renderDisplay();
      return;
    }
    // Replace trailing binary operator instead of duplicating
    if (/[+\-*/^]$/.test(state.expr)) {
      // Allow unary minus after * / ^ (
      if (op === "-" && /[*/^(]$/.test(state.expr)) {
        state.expr += "-";
      } else if (state.expr.length > 1) {
        state.expr = state.expr.replace(/[+\-*/^]+$/, op);
      }
    } else if (state.expr.endsWith("(")) {
      if (op === "-") {
        state.expr += "-";
      }
    } else {
      state.expr += op;
    }
    renderDisplay();
  }

  function appendToken(token) {
    resetIfErrorOrEvaluated(false);
    state.expr += token;
    renderDisplay();
  }

  function appendFunction(fn) {
    resetIfErrorOrEvaluated(false);
    state.expr += `${fn}(`;
    renderDisplay();
  }

  function appendConstant(name) {
    resetIfErrorOrEvaluated(false);
    state.expr += name;
    renderDisplay();
  }

  function clearAll() {
    state.expr = "";
    state.lastExpr = "";
    state.lastResult = "0";
    state.justEvaluated = false;
    state.hasError = false;
    renderDisplay();
  }

  function backspace() {
    if (state.hasError || state.justEvaluated) {
      clearAll();
      return;
    }
    if (!state.expr) return;
    const fnMatch = state.expr.match(/(sin|cos|tan|log|ln|sqrt|abs)\($/);
    if (fnMatch) {
      state.expr = state.expr.slice(0, -fnMatch[0].length);
    } else if (state.expr.endsWith("pi")) {
      state.expr = state.expr.slice(0, -2);
    } else {
      state.expr = state.expr.slice(0, -1);
    }
    renderDisplay();
  }

  function negateCurrent() {
    if (state.hasError) return;
    if (state.justEvaluated) {
      const val = Number(state.lastResult);
      if (Number.isFinite(val)) {
        const negated = formatNumber(-val);
        state.expr = negated;
        state.lastResult = negated;
        state.justEvaluated = false;
        renderDisplay();
      }
      return;
    }
    if (!state.expr) {
      state.expr = "-";
      renderDisplay();
      return;
    }
    // Toggle (-num) at the end
    const wrappedMatch = state.expr.match(/\(-(\d*\.?\d+)\)$/);
    if (wrappedMatch) {
      state.expr = state.expr.slice(0, -wrappedMatch[0].length) + wrappedMatch[1];
      renderDisplay();
      return;
    }
    // Toggle leading negative when expression is just -num
    if (/^-\d*\.?\d+$/.test(state.expr)) {
      state.expr = state.expr.slice(1);
      renderDisplay();
      return;
    }
    const numMatch = state.expr.match(/(\d*\.?\d+)$/);
    if (numMatch) {
      const num = numMatch[1];
      const prefix = state.expr.slice(0, -num.length);
      state.expr = prefix ? `${prefix}(-${num})` : `-${num}`;
      renderDisplay();
    }
  }

  function applyPercent() {
    if (state.hasError) return;
    if (state.justEvaluated) {
      const val = Number(state.lastResult);
      if (Number.isFinite(val)) {
        state.expr = formatNumber(val / 100);
        state.justEvaluated = false;
        renderDisplay();
      }
      return;
    }
    if (!state.expr) return;

    // Context-aware percentage for `A + B%` or `A - B%` -> `A + (A * B / 100)`
    const additiveMatch = state.expr.match(/^(.+?)([+-])(\d*\.?\d+)$/);
    if (additiveMatch) {
      const [, baseExpr, op, pctStr] = additiveMatch;
      try {
        const baseVal = evaluateExpression(balanceParentheses(baseExpr), state.angleUnit);
        const pctVal = normalizeNumber((baseVal * Number(pctStr)) / 100);
        state.expr = `${baseExpr}${op}${formatNumber(pctVal)}`;
        renderDisplay();
        return;
      } catch {
        // Fall through to simple /100
      }
    }

    const numMatch = state.expr.match(/(\d*\.?\d+)$/);
    if (numMatch) {
      const val = Number(numMatch[1]) / 100;
      state.expr = state.expr.slice(0, -numMatch[1].length) + formatNumber(val);
      renderDisplay();
    }
  }

  function applySquare() {
    if (state.hasError) return;
    if (state.justEvaluated) {
      state.expr = `(${state.lastResult})^2`;
      state.justEvaluated = false;
      evaluateAndShow();
      return;
    }
    if (!state.expr || /[+\-*/^(]$/.test(state.expr)) return;
    state.expr += "^2";
    renderDisplay();
  }

  function applyInverse() {
    if (state.hasError) return;
    if (state.justEvaluated) {
      state.expr = `1/(${state.lastResult})`;
      state.justEvaluated = false;
      evaluateAndShow();
      return;
    }
    if (!state.expr || /[+\-*/^(]$/.test(state.expr)) {
      state.expr += "1/(";
      renderDisplay();
      return;
    }
    const tail = state.expr.match(/(\d*\.?\d+|pi|e|\([^()]+\))$/);
    if (tail) {
      const prefix = state.expr.slice(0, -tail[0].length);
      state.expr = `${prefix}(1/(${tail[0]}))`;
      renderDisplay();
    }
  }

  function applyFactorial() {
    if (state.hasError) return;
    if (state.justEvaluated) {
      state.expr = `(${state.lastResult})!`;
      state.justEvaluated = false;
      evaluateAndShow();
      return;
    }
    if (!state.expr || /[+\-*/^(]$/.test(state.expr)) return;
    state.expr += "!";
    renderDisplay();
  }

  function evaluateAndShow() {
    if (state.hasError) return;
    const raw = state.justEvaluated ? state.lastExpr : state.expr;
    if (!raw) return;

    const balanced = balanceParentheses(raw);
    try {
      const value = evaluateExpression(balanced, state.angleUnit);
      const formatted = formatNumber(value);
      state.lastExpr = balanced;
      state.lastResult = formatted;
      state.expr = formatted;
      state.justEvaluated = true;
      state.hasError = false;

      if (balanced !== formatted) {
        state.history.unshift({ expr: balanced, result: formatted });
        if (state.history.length > MAX_HISTORY) {
          state.history.length = MAX_HISTORY;
        }
        saveHistory();
        renderHistory();
      }
      renderDisplay();
    } catch (err) {
      state.lastExpr = balanced;
      state.lastResult = err.message || "Error";
      state.hasError = true;
      state.justEvaluated = false;
      renderDisplay();
    }
  }

  function getActiveNumericValue() {
    if (state.hasError) return null;
    if (state.justEvaluated) {
      const num = Number(state.lastResult);
      return Number.isFinite(num) ? num : null;
    }
    if (!state.expr) return 0;
    try {
      return evaluateExpression(balanceParentheses(state.expr), state.angleUnit);
    } catch {
      return null;
    }
  }

  function handleMemory(action) {
    if (action === "mc") {
      state.memory = 0;
      state.hasMemory = false;
      localStorage.removeItem(STORAGE_KEYS.memory);
      renderDisplay();
      return;
    }
    if (action === "mr") {
      if (!state.hasMemory) return;
      resetIfErrorOrEvaluated(false);
      state.expr += formatNumber(state.memory);
      renderDisplay();
      return;
    }
    const val = getActiveNumericValue();
    if (val === null) return;
    if (action === "m-plus") {
      state.memory = normalizeNumber(state.memory + val);
    } else if (action === "m-minus") {
      state.memory = normalizeNumber(state.memory - val);
    }
    state.hasMemory = true;
    localStorage.setItem(STORAGE_KEYS.memory, String(state.memory));
    renderDisplay();
  }

  async function copyResult(button) {
    const text = els.resultDisplay.textContent;
    if (!text || state.hasError) return;
    try {
      await navigator.clipboard.writeText(text);
      const original = button.textContent;
      button.textContent = "Copied";
      setTimeout(() => {
        button.textContent = original;
      }, 1100);
    } catch {
      // Clipboard may be restricted in non-HTTPS contexts
    }
  }

  // --- Event Wiring ---
  els.modeButtons.forEach((btn) => {
    btn.addEventListener("click", () => applyMode(btn.dataset.mode));
  });

  els.angleToggle.addEventListener("click", () => {
    applyAngleUnit(state.angleUnit === "DEG" ? "RAD" : "DEG");
  });

  els.themeToggle.addEventListener("click", () => {
    applyTheme(state.theme === "dark" ? "light" : "dark");
  });

  els.historyToggle.addEventListener("click", () => {
    state.historyOpen = !state.historyOpen;
    els.historyPanel.classList.toggle("hidden", !state.historyOpen);
    els.historyToggle.classList.toggle("is-active", state.historyOpen);
    els.historyToggle.setAttribute("aria-expanded", String(state.historyOpen));
  });

  els.clearHistoryBtn.addEventListener("click", () => {
    state.history = [];
    saveHistory();
    renderHistory();
  });

  document.addEventListener("click", (event) => {
    const btn = event.target.closest("button");
    if (!btn) return;

    if (btn.dataset.digit !== undefined) {
      appendDigit(btn.dataset.digit);
    } else if (btn.dataset.op !== undefined) {
      appendOperator(btn.dataset.op);
    } else if (btn.dataset.func !== undefined) {
      appendFunction(btn.dataset.func);
    } else if (btn.dataset.const !== undefined) {
      appendConstant(btn.dataset.const);
    } else if (btn.dataset.token !== undefined) {
      appendToken(btn.dataset.token);
    } else if (btn.dataset.action !== undefined) {
      const action = btn.dataset.action;
      switch (action) {
        case "decimal":
          appendDecimal();
          break;
        case "clear":
          clearAll();
          break;
        case "backspace":
          backspace();
          break;
        case "negate":
          negateCurrent();
          break;
        case "percent":
          applyPercent();
          break;
        case "equals":
          evaluateAndShow();
          break;
        case "square":
          applySquare();
          break;
        case "inv":
          applyInverse();
          break;
        case "fact":
          applyFactorial();
          break;
        case "mc":
        case "mr":
        case "m-plus":
        case "m-minus":
          handleMemory(action);
          break;
        case "copy":
          copyResult(btn);
          break;
        default:
          break;
      }
    }
  });

  function pulseKey(selector) {
    const el = document.querySelector(selector);
    if (!el) return;
    el.classList.add("is-pressed");
    setTimeout(() => el.classList.remove("is-pressed"), 110);
  }

  document.addEventListener("keydown", (event) => {
    if (event.ctrlKey || event.metaKey || event.altKey) return;
    const { key } = event;

    if (/^[0-9]$/.test(key)) {
      event.preventDefault();
      appendDigit(key);
      pulseKey(`[data-digit="${key}"]`);
    } else if (key === ".") {
      event.preventDefault();
      appendDecimal();
      pulseKey('[data-action="decimal"]');
    } else if ("+-*/^".includes(key)) {
      event.preventDefault();
      appendOperator(key);
      pulseKey(`[data-op="${key}"]`);
    } else if (key === "(" || key === ")") {
      event.preventDefault();
      appendToken(key);
      pulseKey(`[data-token="${key}"]`);
    } else if (key === "!") {
      event.preventDefault();
      applyFactorial();
      pulseKey('[data-action="fact"]');
    } else if (key === "%") {
      event.preventDefault();
      applyPercent();
      pulseKey('[data-action="percent"]');
    } else if (key === "Enter" || key === "=") {
      event.preventDefault();
      evaluateAndShow();
      pulseKey('[data-action="equals"]');
    } else if (key === "Backspace") {
      event.preventDefault();
      backspace();
      pulseKey('[data-action="backspace"]');
    } else if (key === "Escape" || key === "Delete") {
      event.preventDefault();
      clearAll();
      pulseKey('[data-action="clear"]');
    } else if (key.toLowerCase() === "h") {
      event.preventDefault();
      els.historyToggle.click();
    }
  });

  // Initialize UI
  applyTheme(state.theme);
  applyMode(state.mode);
  applyAngleUnit(state.angleUnit);
  renderHistory();
  renderDisplay();
})();
