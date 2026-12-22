/**
 * BindableWidgets Client-Side Input Validation Gate
 * Pairs with Shiny's native data-update-on="blur" (or "change") and declarative
 * data-bw-* constraint attributes to block invalid values before WebSocket send.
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

  function getResetValue(el) {
    if (el.dataset.bwLastValid !== undefined) {
      return el.dataset.bwLastValid;
    }
    if (hasAttr(el, 'data-bw-fallback')) {
      return el.getAttribute('data-bw-fallback');
    }
    return '';
  }

  function validateElementDeclarative(el) {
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
            // Leave regex validation to R if JS RegExp differs from PCRE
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
    const res = validateElementDeclarative(el);
    if (res.ok) {
      el.dataset.bwLastValid = el.value;
    } else if (hasAttr(el, 'data-bw-fallback')) {
      el.dataset.bwLastValid = el.getAttribute('data-bw-fallback');
    }
  }

  function initAll(root) {
    const scope = root && root.querySelectorAll ? root : document;
    scope.querySelectorAll('[data-bw-validate="1"]').forEach(initValidatedElement);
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

  function enforceOnEvent(el, event, fromEnter) {
    initValidatedElement(el);

    if (event.type === 'blur' && el._bwSkipNextBlur) {
      el._bwSkipNextBlur = false;
      event.stopImmediatePropagation();
      return;
    }

    const res = validateElementDeclarative(el);
    if (res.ok) {
      el.dataset.bwLastValid = el.value;
      if (fromEnter && el.getAttribute('data-update-on') === 'blur') {
        // Sync DOM focus cleanly when Enter commits a valid edit
        setTimeout(function() {
          if (document.activeElement === el) {
            el._bwSkipNextBlur = true;
            el.blur();
          }
        }, 0);
      }
      return;
    }

    const action = el.getAttribute('data-bw-invalid-action') || 'modal';
    const type = el.getAttribute('data-bw-type') || 'text';
    if (action === 'clamp' && (type === 'numeric' || type === 'slider')) {
      const num = Number(el.value);
      const minVal = parseNumAttr(el, 'data-bw-min');
      const maxVal = parseNumAttr(el, 'data-bw-max');
      const minInc = parseBoolAttr(el, 'data-bw-min-inc', true);
      const maxInc = parseBoolAttr(el, 'data-bw-max-inc', true);
      if (Number.isFinite(num)) {
        let clamped = num;
        const eps = 1e-6;
        if (minVal !== null && (minInc ? clamped < minVal : clamped <= minVal)) {
          clamped = minInc ? minVal : (minVal + eps);
        }
        if (maxVal !== null && (maxInc ? clamped > maxVal : clamped >= maxVal)) {
          clamped = maxInc ? maxVal : (maxVal - eps);
        }
        if (minVal !== null && maxVal !== null && clamped >= minVal && clamped <= maxVal) {
          el.value = String(clamped);
          el.dataset.bwLastValid = el.value;
          return;
        }
      }
    }

    // Invalid value: block Shiny from ever transmitting it over WebSocket
    event.preventDefault();
    event.stopImmediatePropagation();

    const resetVal = getResetValue(el);
    el.value = resetVal;

    if (fromEnter) {
      el._bwSkipNextBlur = true;
      el.blur();
    }

    emitClientInvalid(el, res.reason, res.raw, resetVal);
  }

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
      if (el && el.getAttribute && el.getAttribute('data-bw-validate') === '1') {
        setTimeout(function() {
          const check = validateElementDeclarative(el);
          if (check.ok) {
            el.dataset.bwLastValid = el.value;
          }
        }, 0);
      }
    });
  }

  document.addEventListener('keydown', function(event) {
    const el = event.target;
    if (!el || !el.getAttribute || el.getAttribute('data-bw-validate') !== '1') return;
    if (event.key !== 'Enter') return;
    enforceOnEvent(el, event, true);
  }, true);

  document.addEventListener('blur', function(event) {
    const el = event.target;
    if (!el || !el.getAttribute || el.getAttribute('data-bw-validate') !== '1') return;
    enforceOnEvent(el, event, false);
  }, true);

  document.addEventListener('change', function(event) {
    const el = event.target;
    if (!el || !el.getAttribute || el.getAttribute('data-bw-validate') !== '1') return;
    if (el.getAttribute('data-update-on') === 'blur' && document.activeElement === el) {
      return;
    }
    enforceOnEvent(el, event, false);
  }, true);
})();
