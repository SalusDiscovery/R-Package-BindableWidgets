/**
 * BindableWidgets Client-Side Input Validation, Debounce, & Discrete Slider Gate
 * - Enforces declarative data-bw-* bounds, regex patterns, and empty checks.
 * - Maintains strict data-bw-last-valid invariant (updated ONLY on valid inputs)
 *   so repeated invalid edits can never corrupt recovery state.
 * - Supports custom data-bw-debounce-ms cleanly via data-update-on="blur" + managed timer.
 * - Supports discrete stop vectors (data-bw-values) on shiny::sliderInput().
 */
(function() {
  'use strict';

  function hasAttr(el, name) {
    return el && el.hasAttribute && el.hasAttribute(name);
  }

  function parseBoolAttr(el, name, defaultVal) {
    if (!hasAttr(el, name)) return defaultVal;
    const v = el.getAttribute(name);
    return v === 'true' || v === '1';
  }

  function parseNumAttr(el, name) {
    if (!hasAttr(el, name)) return null;
    const raw = el.getAttribute(name);
    if (raw === null || raw === '') return null;
    const num = Number(raw);
    return Number.isFinite(num) ? num : null;
  }

  function isValidated(el) {
    return Boolean(el && el.getAttribute && el.getAttribute('data-bw-validate') === '1');
  }

  function getResetValue(el) {
    if (el.dataset.bwLastValid !== undefined) {
      return el.dataset.bwLastValid;
    }
    if (hasAttr(el, 'data-bw-fallback')) {
      return el.getAttribute('data-bw-fallback');
    }
    return '';
  }

  function clearPendingDebounce(el) {
    if (el && el._bwDebounceTimer) {
      clearTimeout(el._bwDebounceTimer);
      el._bwDebounceTimer = null;
    }
  }

  function triggerShinyCommit(el) {
    if (window.jQuery) {
      window.jQuery(el).triggerHandler('change.textInputBinding');
      window.jQuery(el).triggerHandler('change.numberInputBinding');
      window.jQuery(el).triggerHandler('blur.textInputBinding');
      window.jQuery(el).triggerHandler('blur.numberInputBinding');
    } else {
      el.dispatchEvent(new Event('change', { bubbles: true }));
    }
  }

  function validateElementDeclarative(el) {
    if (!isValidated(el)) {
      return { ok: true, value: el.value };
    }

    const type = el.getAttribute('data-bw-type') || 'text';
    const label = el.getAttribute('data-bw-label') || el.id || 'Input';
    const raw = el.value;
    const badInput = Boolean(el.validity && el.validity.badInput);

    if (type === 'numeric' || type === 'slider') {
      const allowNa = parseBoolAttr(el, 'data-bw-allow-na', false);
      if (badInput) {
        return { ok: false, raw: '<invalid number>', reason: label + ' must be a valid finite number.' };
      }
      if (raw === null || raw === undefined || String(raw).trim() === '') {
        if (allowNa) {
          return { ok: true, value: '' };
        }
        return { ok: false, raw: 'NA', reason: label + ' cannot be empty.' };
      }
      const num = Number(raw);
      if (!Number.isFinite(num)) {
        return { ok: false, raw: String(raw), reason: label + ' must be a finite number.' };
      }

      const minVal = parseNumAttr(el, 'data-bw-min');
      const maxVal = parseNumAttr(el, 'data-bw-max');
      const minInc = parseBoolAttr(el, 'data-bw-min-inc', true);
      const maxInc = parseBoolAttr(el, 'data-bw-max-inc', true);

      if (minVal !== null) {
        const failMin = minInc ? (num < minVal) : (num <= minVal);
        if (failMin) {
          const op = minInc ? '>=' : '>';
          return { ok: false, raw: String(raw), reason: label + ' must be ' + op + ' ' + minVal + ' (got ' + raw + ').' };
        }
      }
      if (maxVal !== null) {
        const failMax = maxInc ? (num > maxVal) : (num >= maxVal);
        if (failMax) {
          const op = maxInc ? '<=' : '<';
          return { ok: false, raw: String(raw), reason: label + ' must be ' + op + ' ' + maxVal + ' (got ' + raw + ').' };
        }
      }
      return { ok: true, value: String(raw), num: num };
    }

    if (type === 'text') {
      const allowEmpty = parseBoolAttr(el, 'data-bw-allow-empty', true);
      const strVal = raw === null || raw === undefined ? '' : String(raw);
      if (!allowEmpty && strVal.trim() === '') {
        return { ok: false, raw: strVal, reason: label + ' cannot be empty.' };
      }
      if (hasAttr(el, 'data-bw-pattern')) {
        const pat = el.getAttribute('data-bw-pattern');
        if (pat && strVal !== '') {
          try {
            const re = new RegExp(pat);
            if (!re.test(strVal)) {
              return { ok: false, raw: strVal, reason: label + ' does not match the required format.' };
            }
          } catch (e) {
            // Defer to server R PCRE regex check if syntax differs
          }
        }
      }
      return { ok: true, value: strVal };
    }

    return { ok: true, value: raw };
  }

  function initValidatedElement(el) {
    if (!el || el.dataset.bwInitDone === '1') return;
    el.dataset.bwInitDone = '1';
    if (!isValidated(el)) return;

    const res = validateElementDeclarative(el);
    if (res.ok) {
      el.dataset.bwLastValid = el.value;
    } else if (hasAttr(el, 'data-bw-fallback')) {
      el.dataset.bwLastValid = el.getAttribute('data-bw-fallback');
    }
  }

  function mapSliderValueToIdx(vals, target) {
    if (!Array.isArray(vals) || vals.length === 0) return 0;
    const exact = vals.findIndex((v) => String(v) === String(target));
    if (exact >= 0) return exact;
    const numTarget = Number(target);
    if (Number.isFinite(numTarget)) {
      let bestIdx = 0;
      let bestDist = Infinity;
      for (let i = 0; i < vals.length; i++) {
        const n = Number(vals[i]);
        if (Number.isFinite(n)) {
          const d = Math.abs(n - numTarget);
          if (d < bestDist) {
            bestDist = d;
            bestIdx = i;
          }
        }
      }
      return bestIdx;
    }
    return 0;
  }

  function parseDiscreteSliderVals(el) {
    if (!hasAttr(el, 'data-bw-values')) return null;
    try {
      const parsed = JSON.parse(el.getAttribute('data-bw-values'));
      return Array.isArray(parsed) && parsed.length > 0 ? parsed : null;
    } catch (e) {
      return null;
    }
  }

  function patchSliderBinding() {
    if (!window.Shiny || !window.Shiny.inputBindings || !window.Shiny.inputBindings.bindingNames) return;
    const entry = window.Shiny.inputBindings.bindingNames['shiny.sliderInput'];
    if (!entry || !entry.binding || entry.binding._bwPatched) return;

    const binding = entry.binding;
    const origGetRatePolicy = typeof binding.getRatePolicy === 'function' ? binding.getRatePolicy : null;
    const origGetValue = typeof binding.getValue === 'function' ? binding.getValue : null;
    const origSetValue = typeof binding.setValue === 'function' ? binding.setValue : null;
    const origReceiveMessage = typeof binding.receiveMessage === 'function' ? binding.receiveMessage : null;

    binding.getRatePolicy = function(el) {
      const customMs = parseNumAttr(el, 'data-bw-debounce-ms');
      if (customMs !== null) {
        return customMs <= 0 ? null : { policy: 'debounce', delay: customMs };
      }
      return origGetRatePolicy ? origGetRatePolicy.call(this, el) : null;
    };

    binding.getValue = function(el) {
      const vals = parseDiscreteSliderVals(el);
      const rawIdx = origGetValue ? origGetValue.call(this, el) : 0;
      if (!vals) return rawIdx;
      if (Array.isArray(rawIdx)) {
        return rawIdx.map((i) => vals[Math.max(0, Math.min(vals.length - 1, Number(i) || 0))]);
      }
      const idx = Math.max(0, Math.min(vals.length - 1, Number(rawIdx) || 0));
      return vals[idx];
    };

    binding.setValue = function(el, value) {
      const vals = parseDiscreteSliderVals(el);
      if (!vals) {
        return origSetValue ? origSetValue.call(this, el, value) : undefined;
      }
      const mapped = Array.isArray(value)
        ? value.map((v) => mapSliderValueToIdx(vals, v))
        : mapSliderValueToIdx(vals, value);
      return origSetValue ? origSetValue.call(this, el, mapped) : undefined;
    };

    binding.receiveMessage = function(el, data) {
      const vals = parseDiscreteSliderVals(el);
      if (vals && data && data.value !== undefined) {
        const cloned = Object.assign({}, data);
        cloned.value = Array.isArray(data.value)
          ? data.value.map((v) => mapSliderValueToIdx(vals, v))
          : mapSliderValueToIdx(vals, data.value);
        return origReceiveMessage ? origReceiveMessage.call(this, el, cloned) : undefined;
      }
      return origReceiveMessage ? origReceiveMessage.call(this, el, data) : undefined;
    };

    binding._bwPatched = true;
  }

  function initAll(root) {
    patchSliderBinding();
    const scope = root && root.querySelectorAll ? root : document;
    scope.querySelectorAll('[data-bw-validate="1"], [data-bw-debounce-ms], [data-bw-values]').forEach(initValidatedElement);
  }

  function emitClientInvalid(el, reason, rawValue, resetValue) {
    const label = el.getAttribute('data-bw-label') || el.id || 'Input';
    const action = el.getAttribute('data-bw-invalid-action') || 'modal';
    if (window.Shiny && typeof window.Shiny.setInputValue === 'function') {
      window.Shiny.setInputValue('__bw_client_invalid', {
        id: el.id,
        label: label,
        raw_value: rawValue,
        reset_value: resetValue,
        reason: reason,
        action: action,
        nonce: String(Date.now()) + '_' + String(Math.random())
      }, { priority: 'event' });
    } else if (action === 'modal' || action === 'notify') {
      window.alert(reason + ' Resetting to ' + resetValue + '.');
    }
  }

  function emitClientAdjusted(el, rawValue, adjustedValue) {
    if (!parseBoolAttr(el, 'data-bw-notify-adjust', false)) return;
    const label = el.getAttribute('data-bw-label') || el.id || 'Input';
    if (window.Shiny && typeof window.Shiny.setInputValue === 'function') {
      window.Shiny.setInputValue('__bw_client_adjusted', {
        id: el.id,
        label: label,
        raw_value: rawValue,
        adjusted_value: adjustedValue,
        reason: 'Adjusted ' + label + ' from ' + rawValue + ' to ' + adjustedValue + '.',
        nonce: String(Date.now()) + '_' + String(Math.random())
      }, { priority: 'event' });
    }
  }

  function tryClampNumeric(el) {
    const action = el.getAttribute('data-bw-invalid-action') || 'modal';
    const type = el.getAttribute('data-bw-type') || 'text';
    if (action !== 'clamp' || (type !== 'numeric' && type !== 'slider')) return false;

    const raw = el.value;
    const num = Number(raw);
    const minVal = parseNumAttr(el, 'data-bw-min');
    const maxVal = parseNumAttr(el, 'data-bw-max');
    const minInc = parseBoolAttr(el, 'data-bw-min-inc', true);
    const maxInc = parseBoolAttr(el, 'data-bw-max-inc', true);
    if (!Number.isFinite(num)) return false;

    let clamped = num;
    const eps = parseNumAttr(el, 'data-bw-eps') || 1e-6;
    if (minVal !== null && (minInc ? clamped < minVal : clamped <= minVal)) {
      clamped = minInc ? minVal : (minVal + eps);
    }
    if (maxVal !== null && (maxInc ? clamped > maxVal : clamped >= maxVal)) {
      clamped = maxInc ? maxVal : (maxVal - eps);
    }
    el.value = String(clamped);
    el.dataset.bwLastValid = el.value;
    if (String(raw) !== el.value) {
      emitClientAdjusted(el, raw, el.value);
    }
    return true;
  }

  function enforceOnEvent(el, event) {
    initValidatedElement(el);
    clearPendingDebounce(el);

    const res = validateElementDeclarative(el);
    if (res.ok) {
      if (isValidated(el)) {
        el.dataset.bwLastValid = el.value;
      }
      return true;
    }

    if (tryClampNumeric(el)) {
      return true;
    }

    if (event) {
      event.preventDefault();
      event.stopImmediatePropagation();
    }
    const resetVal = getResetValue(el);
    el.value = resetVal;
    emitClientInvalid(el, res.reason, res.raw, resetVal);
    return false;
  }

  // Patch Shiny's slider binding immediately before Shiny binds initialValues on DOMContentLoaded
  patchSliderBinding();

  document.addEventListener('DOMContentLoaded', function() { initAll(document); });
  if (document.readyState !== 'loading') {
    initAll(document);
  }

  if (window.jQuery) {
    window.jQuery(document).on('shiny:connected shiny:value', function() {
      initAll(document);
    });
    window.jQuery(document).on('shiny:updateinput', function(ev) {
      const el = ev && ev.target;
      if (el && isValidated(el)) {
        setTimeout(function() {
          const check = validateElementDeclarative(el);
          if (check.ok) {
            el.dataset.bwLastValid = el.value;
          }
        }, 0);
      }
    });
    window.jQuery(document).on('shiny:inputchanged', function(ev) {
      const el = ev && ev.el;
      if (!el || !isValidated(el)) return;
      const res = validateElementDeclarative(el);
      if (res.ok) {
        el.dataset.bwLastValid = el.value;
        return;
      }
      if (tryClampNumeric(el)) {
        ev.value = Number(el.value);
        return;
      }
      ev.preventDefault();
      const resetVal = getResetValue(el);
      el.value = resetVal;
      emitClientInvalid(el, res.reason, res.raw, resetVal);
    });
  }

  document.addEventListener('input', function(event) {
    const el = event.target;
    if (!el || !el.getAttribute || el.getAttribute('data-bw-trigger') !== 'debounced') return;

    initValidatedElement(el);
    clearPendingDebounce(el);

    const delayMs = parseNumAttr(el, 'data-bw-debounce-ms');
    const waitMs = delayMs !== null ? Math.max(0, delayMs) : 250;

    el._bwDebounceTimer = setTimeout(function() {
      el._bwDebounceTimer = null;
      const res = validateElementDeclarative(el);
      if (res.ok) {
        if (isValidated(el)) {
          el.dataset.bwLastValid = el.value;
        }
        triggerShinyCommit(el);
        return;
      }
      if (tryClampNumeric(el)) {
        triggerShinyCommit(el);
        return;
      }
      const resetVal = getResetValue(el);
      el.value = resetVal;
      emitClientInvalid(el, res.reason, res.raw, resetVal);
    }, waitMs);
  }, true);

  document.addEventListener('keydown', function(event) {
    const el = event.target;
    if (!el || (!isValidated(el) && el.getAttribute('data-bw-trigger') !== 'debounced')) return;
    if (event.key !== 'Enter') return;
    const ok = enforceOnEvent(el, event);
    if (ok && (el.getAttribute('data-update-on') === 'blur' || el.getAttribute('data-bw-trigger') === 'debounced')) {
      triggerShinyCommit(el);
    }
  }, true);

  document.addEventListener('blur', function(event) {
    const el = event.target;
    if (!el || (!isValidated(el) && el.getAttribute('data-bw-trigger') !== 'debounced')) return;
    enforceOnEvent(el, event);
  }, true);

  document.addEventListener('change', function(event) {
    const el = event.target;
    if (!el || !isValidated(el)) return;
    if (el.getAttribute('data-update-on') === 'blur' && document.activeElement === el) {
      return;
    }
    enforceOnEvent(el, event);
  }, true);
})();
