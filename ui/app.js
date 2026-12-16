/* BAPTA v2.0 frontend — faithful to the original BAPTA interface.
   Clean white canvas, original BAPTA green/red controls, auto pre-flight on folder select,
   no cluttered previews on the Analyze page, full QC review & rebuild on Results. */

function h(tag, props = {}, ...children) {
  const el = document.createElement(tag);
  for (const [k, v] of Object.entries(props || {})) {
    if (v === null || v === undefined || v === false) continue;
    if (k === 'class') el.className = v;
    else if (k.startsWith('on') && typeof v === 'function') el.addEventListener(k.slice(2).toLowerCase(), v);
    else if (k === 'value' && ('value' in el)) el.value = v;
    else if (k === 'checked' && ('checked' in el)) el.checked = Boolean(v);
    else if (v === true) el.setAttribute(k, '');
    else el.setAttribute(k, String(v));
  }
  for (const ch of children.flat()) {
    if (ch === null || ch === undefined || ch === false) continue;
    el.appendChild(typeof ch === 'string' || typeof ch === 'number' ? document.createTextNode(String(ch)) : ch);
  }
  return el;
}

const state = {
  screen: 'analyze', // 'analyze' | 'results' | 'runs'
  bootstrap: null,
  form: {
    data_path: '',
    recording_mode: 'paced',
    file_format: '.abf',
    apd_values: [10, 30, 50, 70, 90],
    sweeps: 5,
    sweeps_sd: 30,
    save_mode: 'SS',
    save_representatives: true,
    time_unit: 's',
    channel: 0,
    stim_end_ms: '',
    ediast_quantile: 0.55,
    dvdt_filter: 'none',
    min_peak_height_mv: -10,
    min_prominence_mv: 20,
    min_peak_distance_ms: 100,
    generate_plots: true,
    generate_report: true,
  },
  preflight: null,
  preflightBusy: false,
  preflightTimer: null,
  runningName: null,
  liveRun: null,
  currentRunName: null,
  currentRun: null,
  rebuilding: false,
  sortCol: 'filename',
  sortDir: 'asc',
  dialog: null,
  pollTimer: null,
};

async function api(url, opts = {}) {
  const res = await fetch(url, {
    headers: { 'Content-Type': 'application/json', ...(opts.headers || {}) },
    ...opts,
  });
  const data = await res.json().catch(() => ({}));
  if (!res.ok) throw new Error(data.error || `Request failed (${res.status})`);
  return data;
}

function toast(msg, isErr = false) {
  const host = document.getElementById('toasts');
  const box = h('div', { class: `toast${isErr ? ' toast-err' : ''}`, role: isErr ? 'alert' : 'status' },
    h('span', {}, msg),
    h('button', {
      type: 'button', class: 'btn btn-sm btn-default', 'aria-label': 'Close',
      onClick: () => box.remove(),
    }, '×'),
  );
  host.appendChild(box);
  setTimeout(() => box.remove(), isErr ? 6500 : 3500);
}

function fmtNum(v, d = 1) {
  if (v === null || v === undefined || Number.isNaN(Number(v))) return '—';
  return Number(v).toFixed(d);
}

function fmtSec(sec) {
  if (sec === null || sec === undefined) return '—';
  const s = Math.max(0, Math.round(Number(sec)));
  if (s < 60) return `${s} s`;
  return `${Math.floor(s / 60)} min ${s % 60} s`;
}

function statusTag(rec) {
  if (rec.excluded) return h('span', { class: 'tag tag-excl' }, 'Excluded');
  if (rec.status === 'failed') return h('span', { class: 'tag tag-failed' }, 'Failed');
  if (rec.status === 'review') return h('span', { class: 'tag tag-review' }, 'Review');
  return h('span', { class: 'tag tag-good' }, 'Good');
}

function buildCliPreview() {
  const f = state.form;
  const parts = [
    'python', '-m', 'bapta', 'analyze',
    '--data', f.data_path || '<data_folder>',
    '--mode', f.recording_mode,
    '--format', f.file_format,
    '--apds', f.apd_values.join(','),
    '--sweeps', String(f.sweeps),
    '--sweeps-sd', String(f.sweeps_sd),
  ];
  if (f.recording_mode === 'spontaneous') {
    parts.push('--save-mode', f.save_mode, '--min-peak-height', String(f.min_peak_height_mv),
      '--min-prominence', String(f.min_prominence_mv), '--min-peak-distance', String(f.min_peak_distance_ms));
  } else if (f.stim_end_ms !== '' && f.stim_end_ms !== null) {
    parts.push('--stim-end-ms', String(f.stim_end_ms));
  }
  if (f.dvdt_filter !== 'none') parts.push('--dvdt-filter', f.dvdt_filter);
  if (f.file_format !== '.abf' && f.time_unit !== 's') parts.push('--time-unit', f.time_unit);
  if (Number(f.channel) !== 0) parts.push('--channel', String(f.channel));
  if (!f.save_representatives) parts.push('--no-representatives');
  if (!f.generate_plots) parts.push('--no-plots');
  if (!f.generate_report) parts.push('--no-report');
  return parts.map(p => (/\s/.test(p) ? `"${p}"` : p)).join(' ');
}

function syncNav() {
  const nAnalyze = document.getElementById('nav-analyze');
  const nResults = document.getElementById('nav-results');
  const nRuns = document.getElementById('nav-runs');
  nAnalyze.classList.toggle('is-active', state.screen === 'analyze');
  nResults.classList.toggle('is-active', state.screen === 'results');
  nRuns.classList.toggle('is-active', state.screen === 'runs');
  nResults.classList.toggle('hidden', !state.currentRunName);
}

async function refreshBootstrap() {
  state.bootstrap = await api('/api/bootstrap');
  syncNav();
}

function schedulePreflight() {
  if (state.preflightTimer) clearTimeout(state.preflightTimer);
  if (!state.form.data_path.trim()) {
    state.preflight = null;
    render();
    return;
  }
  state.preflightTimer = setTimeout(runAutoPreflight, 220);
}

async function runAutoPreflight() {
  if (!state.form.data_path.trim()) return;
  state.preflightBusy = true;
  render();
  try {
    state.preflight = await api('/api/preflight', {
      method: 'POST',
      body: JSON.stringify(state.form),
    });
  } catch (err) {
    state.preflight = { can_start: false, global_warnings: [err.message], items: [], n_ok: 0, n_check: 0, n_failed: 0 };
  } finally {
    state.preflightBusy = false;
    render();
  }
}

async function chooseFolder() {
  try {
    const res = await api('/api/choose-folder', {
      method: 'POST',
      body: JSON.stringify({ title: 'Choose recording folder', start: state.form.data_path }),
    });
    if (res.path) {
      state.form.data_path = res.path;
      runAutoPreflight();
    }
  } catch (err) {
    toast(err.message, true);
  }
}

function stopPolling() {
  if (state.pollTimer) {
    clearInterval(state.pollTimer);
    state.pollTimer = null;
  }
}

async function startRun() {
  if (!state.form.data_path.trim()) {
    toast('Please choose a recording folder first.', true);
    return;
  }
  try {
    const res = await api('/api/runs', {
      method: 'POST',
      body: JSON.stringify(state.form),
    });
    state.runningName = res.run_name;
    state.liveRun = { run_name: res.run_name, state: 'running', done: 0, total: 0, current: 'Starting analysis...' };
    render();
    pollLiveRun(res.run_name);
  } catch (err) {
    toast(err.message, true);
  }
}

function pollLiveRun(runName) {
  stopPolling();
  state.pollTimer = setInterval(async () => {
    try {
      const latest = await api(`/api/runs/${encodeURIComponent(runName)}`);
      if (latest.state === 'running') {
        state.liveRun = latest;
        render();
      } else {
        stopPolling();
        state.runningName = null;
        state.liveRun = null;
        state.currentRunName = runName;
        state.currentRun = latest;
        state.screen = 'results';
        await refreshBootstrap();
        syncNav();
        render();
        toast(`Finished analysis (${latest.run_info ? latest.run_info.n_processed : ''} files).`);
      }
    } catch (_) {
      stopPolling();
      state.runningName = null;
      state.liveRun = null;
      render();
    }
  }, 600);
}

async function stopActiveRun() {
  if (state.runningName) {
    await api(`/api/runs/${encodeURIComponent(state.runningName)}/cancel`, { method: 'POST' });
    toast('Stopping after current recording...');
  } else {
    state.form.data_path = '';
    state.preflight = null;
    render();
  }
}

async function openSavedRun(runName) {
  stopPolling();
  try {
    const detail = await api(`/api/runs/${encodeURIComponent(runName)}`);
    if (detail.state === 'running') {
      state.runningName = runName;
      state.liveRun = detail;
      state.screen = 'analyze';
      syncNav();
      render();
      pollLiveRun(runName);
      return;
    }
    state.currentRunName = runName;
    state.currentRun = detail;
    state.screen = 'results';
    state.dialog = null;
    syncNav();
    render();
  } catch (err) {
    toast(err.message, true);
  }
}

async function toggleExclude(rec, excluded, note = undefined) {
  try {
    const res = await api(`/api/runs/${encodeURIComponent(state.currentRunName)}/qc`, {
      method: 'POST',
      body: JSON.stringify({ id: rec.id, excluded, note }),
    });
    Object.assign(rec, res.recording);
    state.currentRun.needs_rebuild = true;
    render();
    renderDialog();
  } catch (err) {
    toast(err.message, true);
  }
}

async function rebuildRun() {
  state.rebuilding = true;
  render();
  try {
    state.currentRun = await api(`/api/runs/${encodeURIComponent(state.currentRunName)}/rebuild`, { method: 'POST' });
    await refreshBootstrap();
    toast('Combined tables, plots, and reports rebuilt.');
  } catch (err) {
    toast(err.message, true);
  } finally {
    state.rebuilding = false;
    render();
  }
}

async function deleteSavedRun(runName) {
  if (!confirm(`Delete ${runName} from results/? Raw recording files are not affected.`)) return;
  try {
    await api(`/api/runs/${encodeURIComponent(runName)}`, { method: 'DELETE' });
    if (state.currentRunName === runName) {
      state.currentRunName = null;
      state.currentRun = null;
    }
    await refreshBootstrap();
    render();
    toast(`Deleted ${runName}.`);
  } catch (err) {
    toast(err.message, true);
  }
}

// ------------------------------------------------------------------ screen 1: Analyze (faithful original BAPTA form)
function renderAnalyze() {
  const f = state.form;
  const boot = state.bootstrap || {};
  const availableApds = boot.available_apds || [5, 10, 20, 30, 40, 50, 60, 70, 75, 80, 85, 90, 95];

  // Quick folder links (demo & recent)
  const quickItems = [];
  for (const d of (boot.demo_folders || [])) {
    quickItems.push(h('button', {
      type: 'button', class: 'text-link',
      onClick: () => {
        f.data_path = d.path;
        f.recording_mode = d.mode;
        f.file_format = '.abf';
        runAutoPreflight();
      },
    }, d.label));
  }
  for (const r of (boot.recent_folders || []).slice(0, 3)) {
    const shortName = r.split('/').filter(Boolean).slice(-2).join('/');
    quickItems.push(h('button', {
      type: 'button', class: 'text-link', title: r,
      onClick: () => { f.data_path = r; runAutoPreflight(); },
    }, shortName || r));
  }

  // Automatic silent pre-flight status line
  let pfBox = null;
  if (state.preflightBusy) {
    pfBox = h('div', { class: 'preflight-note' }, 'Checking recordings in folder...');
  } else if (state.preflight) {
    const pf = state.preflight;
    const isErr = !pf.can_start;
    const isWarn = !isErr && (pf.n_check > 0 || pf.n_failed > 0 || (pf.global_warnings || []).length > 0);
    const cls = isErr ? 'preflight-err' : (isWarn ? 'preflight-warn' : 'preflight-ok');
    const summary = pf.n_total
      ? `Found ${pf.n_total} recording(s) across ${pf.conditions.length} folder(s): ${pf.n_ok} ready`
        + (pf.n_check ? `, ${pf.n_check} with warnings` : '')
        + (pf.n_failed ? `, ${pf.n_failed} skipped/failed` : '')
        + '.'
      : 'No matching recordings found.';
    const extraNotes = [
      ...(pf.global_warnings || []),
      ...(pf.items || []).filter(i => i.issues && i.issues.length).slice(0, 5)
        .map(i => `${i.condition}/${i.filename}: ${i.issues.join('; ')}`),
    ];
    pfBox = h('div', { class: `preflight-note ${cls}` },
      h('strong', {}, summary),
      extraNotes.length ? h('ul', {}, ...extraNotes.map(n => h('li', {}, n))) : null,
    );
  }

  // Example CSV/TXT table (matches original app.R)
  let csvExample = null;
  if (f.file_format !== '.abf') {
    const isPaced = f.recording_mode === 'paced';
    csvExample = h('div', { class: 'example-box' },
      h('p', {}, isPaced
        ? 'Files should contain 2 or more columns in order: Time (s or ms), Voltage 1 (mV), Voltage 2 (mV), ...'
        : 'Files should contain 2 columns in order: Time (s or ms), Voltage (mV)'),
      h('table', { class: 'example-table' },
        h('thead', {}, h('tr', {},
          h('th', {}, 'Time_s'),
          h('th', {}, isPaced ? 'Trace_1_mV' : 'Trace_mV'),
          isPaced ? h('th', {}, 'Trace_2_mV') : null,
          isPaced ? h('th', {}, 'Trace_n_mV') : null,
        )),
        h('tbody', {},
          ...[
            ['0', '-73.36', '-76.53', '...'],
            ['0.0002', '-73.39', '-76.57', '...'],
            ['0.0004', '-73.46', '-76.53', '...'],
          ].map(row => h('tr', {},
            h('td', {}, row[0]),
            h('td', {}, row[1]),
            isPaced ? h('td', {}, row[2]) : null,
            isPaced ? h('td', {}, row[3]) : null,
          )),
        ),
      ),
    );
  }

  // Live progress box (only visible while a run is executing)
  let liveBox = null;
  if (state.liveRun) {
    const lr = state.liveRun;
    const total = Math.max(1, lr.total || 1);
    const eta = lr.eta_sec > 0 ? ` — about ${fmtSec(lr.eta_sec)} remaining` : '';
    liveBox = h('div', { class: 'progress-box', 'aria-live': 'polite' },
      h('div', { class: 'progress-head' },
        h('span', {}, `Processing ${lr.done || 0} / ${lr.total || '?'} files${eta}`),
        h('span', {}, fmtSec(lr.elapsed_sec || 0)),
      ),
      h('progress', { class: 'bar', value: lr.done || 0, max: total }),
      h('p', { class: 'field-help' }, lr.current || 'Analyzing...'),
    );
  }

  return h('div', { class: 'form-col' },
    h('h1', { class: 'page-title' }, 'Action Potential Batch Analysis'),
    h('p', { class: 'page-sub' }, 'Choose your data folder, select your parameters, and click Run.'),

    // Section 1: Data & Mode
    h('section', { class: 'form-section' },
      h('h2', { class: 'section-heading' }, '1. Recordings & Mode'),

      h('div', { class: 'field-group' },
        h('label', { class: 'field-label', for: 'data-path' }, 'Data folder'),
        h('div', { class: 'path-row' },
          h('input', {
            id: 'data-path',
            class: 'form-control form-control-path',
            type: 'text',
            placeholder: '/path/to/recordings',
            value: f.data_path,
            onInput: e => { f.data_path = e.target.value; schedulePreflight(); },
          }),
          h('button', { type: 'button', class: 'btn btn-default', onClick: chooseFolder }, 'Choose folder...'),
        ),
        quickItems.length ? h('div', { class: 'quick-links' }, h('span', {}, 'Quick select:'), ...quickItems) : null,
        pfBox,
      ),

      h('div', { class: 'field-group' },
        h('span', { class: 'field-label' }, 'Were the cells paced or spontaneously beating?'),
        h('div', { class: 'inline-options', role: 'radiogroup' },
          h('label', { class: 'radio-label' },
            h('input', {
              type: 'radio', name: 'mode', value: 'paced', checked: f.recording_mode === 'paced',
              onChange: () => { f.recording_mode = 'paced'; schedulePreflight(); render(); },
            }),
            'Paced (Triggered)',
          ),
          h('label', { class: 'radio-label' },
            h('input', {
              type: 'radio', name: 'mode', value: 'spontaneous', checked: f.recording_mode === 'spontaneous',
              onChange: () => { f.recording_mode = 'spontaneous'; schedulePreflight(); render(); },
            }),
            'Spontaneously Beating (Gap-Free)',
          ),
        ),
      ),

      h('div', { class: 'two-col' },
        h('div', { class: 'field-group' },
          h('label', { class: 'field-label', for: 'file-fmt' }, 'Choose file format'),
          h('select', {
            id: 'file-fmt', class: 'form-control', value: f.file_format,
            onChange: e => { f.file_format = e.target.value; schedulePreflight(); render(); },
          },
            h('option', { value: '.abf' }, '.abf (Axon Binary)'),
            h('option', { value: '.csv' }, '.csv'),
            h('option', { value: '.txt' }, '.txt'),
            h('option', { value: 'auto' }, 'Auto-detect (.abf / .csv / .txt)'),
          ),
        ),
        f.file_format !== '.abf' ? h('div', { class: 'field-group' },
          h('label', { class: 'field-label', for: 'time-unit' }, 'Time in seconds or milliseconds?'),
          h('select', {
            id: 'time-unit', class: 'form-control', value: f.time_unit,
            onChange: e => { f.time_unit = e.target.value; schedulePreflight(); },
          },
            h('option', { value: 's' }, 'Seconds'),
            h('option', { value: 'ms' }, 'Milliseconds'),
          ),
        ) : null,
      ),
      csvExample,
    ),

    // Section 2: Action Potential Parameters
    h('section', { class: 'form-section' },
      h('h2', { class: 'section-heading' }, '2. Action Potential Parameters'),

      h('div', { class: 'field-group' },
        h('span', { class: 'field-label' }, 'Which Action Potential Durations do you want? (APD90 is mandatory)'),
        h('div', { class: 'inline-options' },
          ...availableApds.map(pct => {
            const checked = f.apd_values.includes(pct);
            const locked = pct === 90;
            return h('label', { class: `check-label${locked ? ' is-locked' : ''}` },
              h('input', {
                type: 'checkbox',
                checked,
                disabled: locked,
                onChange: e => {
                  if (locked) return;
                  if (e.target.checked) f.apd_values = [...f.apd_values, pct].sort((a, b) => a - b);
                  else f.apd_values = f.apd_values.filter(v => v !== pct);
                  render();
                },
              }),
              String(pct),
            );
          }),
        ),
        h('span', { class: 'field-help' }, 'Triangulation (APD90 - APD30), Time to Peak (TTP), and automated EAD/QC flags are always included.'),
      ),

      h('div', { class: 'two-col' },
        h('div', { class: 'field-group' },
          h('label', { class: 'field-label', for: 'sweeps-in' }, 'Sweeps to average for steady state (Default = 5)'),
          h('input', {
            id: 'sweeps-in', class: 'form-control', type: 'number', min: 1, max: 1000, value: f.sweeps,
            onChange: e => { f.sweeps = Math.max(1, Number(e.target.value) || 5); schedulePreflight(); },
          }),
        ),
        h('div', { class: 'field-group' },
          h('label', { class: 'field-label', for: 'sweeps-sd-in' }, 'Sweeps for SD1 and SD2 calculations (Default = 30)'),
          h('input', {
            id: 'sweeps-sd-in', class: 'form-control', type: 'number', min: 2, max: 1000, value: f.sweeps_sd,
            onChange: e => { f.sweeps_sd = Math.max(2, Number(e.target.value) || 30); schedulePreflight(); },
          }),
        ),
      ),

      h('div', { class: 'field-group' },
        h('span', { class: 'field-label' }, 'Do you want to save representative traces?'),
        h('div', { class: 'inline-options', role: 'radiogroup' },
          h('label', { class: 'radio-label' },
            h('input', {
              type: 'radio', name: 'reps', checked: f.save_representatives,
              onChange: () => { f.save_representatives = true; render(); },
            }),
            'Yes',
          ),
          h('label', { class: 'radio-label' },
            h('input', {
              type: 'radio', name: 'reps', checked: !f.save_representatives,
              onChange: () => { f.save_representatives = false; render(); },
            }),
            'No',
          ),
        ),
      ),
    ),

    // Section 3 (Spontaneous only)
    f.recording_mode === 'spontaneous' ? h('section', { class: 'form-section' },
      h('h2', { class: 'section-heading' }, '3. Spontaneous Peak Detection'),
      h('div', { class: 'two-col' },
        h('div', { class: 'field-group' },
          h('label', { class: 'field-label', for: 'min-pk' }, 'Minimum voltage threshold (Default = -10 mV)'),
          h('input', {
            id: 'min-pk', class: 'form-control', type: 'number', min: -100, max: 100, value: f.min_peak_height_mv,
            onChange: e => { f.min_peak_height_mv = Number(e.target.value); },
          }),
        ),
        h('div', { class: 'field-group' },
          h('label', { class: 'field-label', for: 'min-prom' }, 'Minimum AP prominence (Default = 20 mV)'),
          h('input', {
            id: 'min-prom', class: 'form-control', type: 'number', min: 5, max: 150, value: f.min_prominence_mv,
            onChange: e => { f.min_prominence_mv = Number(e.target.value); },
          }),
        ),
        h('div', { class: 'field-group' },
          h('label', { class: 'field-label', for: 'min-dist' }, 'Minimum cycle length between APs (Default = 100 ms)'),
          h('input', {
            id: 'min-dist', class: 'form-control', type: 'number', min: 20, max: 5000, value: f.min_peak_distance_ms,
            onChange: e => { f.min_peak_distance_ms = Number(e.target.value); schedulePreflight(); },
          }),
        ),
        h('div', { class: 'field-group' },
          h('span', { class: 'field-label' }, 'Save/average all data or only steady state?'),
          h('div', { class: 'inline-options', role: 'radiogroup' },
            h('label', { class: 'radio-label' },
              h('input', {
                type: 'radio', name: 'savemode', checked: f.save_mode === 'SS',
                onChange: () => { f.save_mode = 'SS'; render(); },
              }),
              'SS (Steady state)',
            ),
            h('label', { class: 'radio-label' },
              h('input', {
                type: 'radio', name: 'savemode', checked: f.save_mode === 'All',
                onChange: () => { f.save_mode = 'All'; render(); },
              }),
              'All',
            ),
          ),
        ),
      ),
    ) : null,

    // Advanced options (collapsed by default)
    h('details', { class: 'advanced' },
      h('summary', {}, 'Advanced options & CLI command'),
      h('div', { class: 'adv-body' },
        h('div', { class: 'two-col' },
          f.recording_mode === 'paced' ? h('div', { class: 'field-group' },
            h('label', { class: 'field-label', for: 'stim-end' }, 'Stimulus artifact end override (ms)'),
            h('input', {
              id: 'stim-end', class: 'form-control', type: 'number', step: '0.1', placeholder: 'Auto from ABF epochs', value: f.stim_end_ms,
              onChange: e => { f.stim_end_ms = e.target.value; schedulePreflight(); },
            }),
          ) : null,
          h('div', { class: 'field-group' },
            h('label', { class: 'field-label', for: 'ed-q' }, 'Ediast polarization quantile (Default = 0.55)'),
            h('input', {
              id: 'ed-q', class: 'form-control', type: 'number', min: 0.1, max: 1.0, step: '0.05', value: f.ediast_quantile,
              onChange: e => { f.ediast_quantile = Number(e.target.value) || 0.55; },
            }),
          ),
          h('div', { class: 'field-group' },
            h('label', { class: 'field-label', for: 'dv-flt' }, 'First derivative (dV/dt) filter'),
            h('select', {
              id: 'dv-flt', class: 'form-control', value: f.dvdt_filter,
              onChange: e => { f.dvdt_filter = e.target.value; },
            },
              h('option', { value: 'none' }, 'Raw finite difference'),
              h('option', { value: 'savgol' }, 'Savitzky-Golay (~0.6 ms)'),
            ),
          ),
          h('div', { class: 'field-group' },
            h('label', { class: 'field-label', for: 'abf-ch' }, 'ABF channel index (Default = 0)'),
            h('input', {
              id: 'abf-ch', class: 'form-control', type: 'number', min: 0, max: 16, value: f.channel,
              onChange: e => { f.channel = Math.max(0, Number(e.target.value) || 0); schedulePreflight(); },
            }),
          ),
        ),
        h('div', { class: 'field-group', style: 'margin-top:12px' },
          h('div', { class: 'inline-options' },
            h('label', { class: 'check-label' },
              h('input', {
                type: 'checkbox', checked: f.generate_plots,
                onChange: e => { f.generate_plots = e.target.checked; },
              }),
              'Generate diagnostic & summary plots',
            ),
            h('label', { class: 'check-label' },
              h('input', {
                type: 'checkbox', checked: f.generate_report,
                onChange: e => { f.generate_report = e.target.checked; },
              }),
              'Generate HTML and A4 PDF reports',
            ),
          ),
        ),
        h('div', { class: 'field-group', style: 'margin-top:14px' },
          h('span', { class: 'field-label' }, 'Equivalent CLI command'),
          h('pre', { class: 'cmd-pre' }, state.preflight && state.preflight.cli_command ? state.preflight.cli_command : buildCliPreview()),
        ),
      ),
    ),

    // Classic Green Run! + Red Stop buttons
    h('div', { class: 'action-row' },
      h('button', {
        type: 'button',
        class: 'btn btn-lg btn-run',
        disabled: Boolean(state.runningName) || !f.data_path.trim() || (state.preflight && !state.preflight.can_start),
        onClick: startRun,
      }, state.runningName ? 'Running...' : 'Run!'),
      h('button', {
        type: 'button',
        class: 'btn btn-lg btn-stop',
        onClick: stopActiveRun,
      }, state.runningName ? 'Stop' : 'Reset'),
    ),

    liveBox,
  );
}

// ------------------------------------------------------------------ screen 2: Results & QC
function getSortedRecordings(recs, mode) {
  const baseKey = mode === 'paced' ? 'Ediast (mV)' : 'MDP (mV)';
  const col = state.sortCol;
  const dir = state.sortDir === 'asc' ? 1 : -1;
  return [...recs].sort((a, b) => {
    const val = r => {
      const sm = r.summary || {};
      if (col === 'filename') return r.filename.toLowerCase();
      if (col === 'condition') return r.condition.toLowerCase();
      if (col === 'status') return r.excluded ? 'z' : r.status;
      if (col === 'baseline') return Number(sm[baseKey] ?? -Infinity);
      if (col === 'apa') return Number(sm['APA (mV)'] ?? -Infinity);
      if (col === 'dvdt') return Number(sm['dV/dt max (V/s)'] ?? -Infinity);
      if (col === 'apd90') return Number(sm['APD 90 (ms)'] ?? -Infinity);
      if (col === 'tri') return Number(sm['Triangulation (ms)'] ?? -Infinity);
      if (col === 'sd1') return Number(sm['SD1 (ms)'] ?? -Infinity);
      if (col === 'sd2') return Number(sm['SD2 (ms)'] ?? -Infinity);
      return r.filename;
    };
    const va = val(a), vb = val(b);
    return va < vb ? -1 * dir : (va > vb ? 1 * dir : 0);
  });
}

function renderResults() {
  const run = state.currentRun;
  if (!run) return h('p', { class: 'muted' }, 'No run selected.');
  const info = run.run_info || {};
  const qc = run.qc_state || { recordings: [], summary_plots: {} };
  const recs = qc.recordings || [];
  const mode = (info.config && info.config.recording_mode) || 'paced';
  const baseKey = mode === 'paced' ? 'Ediast (mV)' : 'MDP (mV)';
  const runName = run.run_name;
  const fileUrl = (rel, dl = false) =>
    `/api/runs/${encodeURIComponent(runName)}/file/${rel.split('/').map(encodeURIComponent).join('/')}${dl ? '?download=1' : ''}`;

  const nGood = recs.filter(r => r.status === 'good' && !r.excluded).length;
  const nReview = recs.filter(r => r.status === 'review' && !r.excluded).length;
  const nExcl = recs.filter(r => r.excluded).length;
  const nFail = recs.filter(r => r.status === 'failed').length;

  const rebuildBar = run.needs_rebuild ? h('div', { class: 'preflight-note preflight-warn', style: 'display:flex;justify-content:space-between;align-items:center;gap:12px;margin-bottom:16px;' },
    h('strong', {}, 'Exclusions changed. Rebuild to update combined CSV tables, summary plots, and reports.'),
    h('button', {
      type: 'button', class: 'btn btn-run', disabled: state.rebuilding,
      onClick: rebuildRun,
    }, state.rebuilding ? 'Rebuilding...' : 'Rebuild tables & report'),
  ) : null;

  const condRows = run.condition_summary || [];
  const fmtMS = (o, d = 1) => (!o ? '—' : `${o.mean.toFixed(d)} ± ${o.sem.toFixed(d)}`);

  const sorted = getSortedRecordings(recs, mode);
  const sortTh = (label, key, isNum = false) => {
    const active = state.sortCol === key;
    const arrow = active ? (state.sortDir === 'asc' ? '↑' : '↓') : '↕';
    return h('th', { class: isNum ? 'num' : '' },
      h('button', {
        type: 'button', class: 'sort-btn',
        onClick: () => {
          if (state.sortCol === key) state.sortDir = state.sortDir === 'asc' ? 'desc' : 'asc';
          else { state.sortCol = key; state.sortDir = 'asc'; }
          render();
        },
      }, label, h('span', { class: 'muted' }, arrow)),
    );
  };

  const plotEntries = Object.entries(qc.summary_plots || {});
  const bust = encodeURIComponent(qc.updated_at || '');

  return h('div', {},
    h('div', { class: 'results-header' },
      h('div', {},
        h('h1', { class: 'page-title' }, `Analysis Results — ${runName}`),
        h('p', { class: 'muted' }, `${mode === 'paced' ? 'Paced' : 'Spontaneous'} · ${info.finished_at || ''} · ${fmtSec(info.elapsed_sec)} · ${info.config ? info.config.data_path : ''}`),
      ),
      h('div', { class: 'results-actions' },
        run.has_pdf ? h('a', { class: 'btn btn-run', href: fileUrl('report.pdf', true) }, 'Download PDF report') : null,
        run.has_html ? h('a', { class: 'btn btn-default', href: fileUrl('run_report.html'), target: '_blank' }, 'HTML report') : null,
        run.has_wide_csv ? h('a', { class: 'btn btn-default', href: fileUrl('analyses/Combined Mean Values_wide.csv', true) }, 'CSV (wide)') : null,
        run.has_long_csv ? h('a', { class: 'btn btn-default', href: fileUrl('analyses/Combined Mean Values.csv', true) }, 'CSV (tidy)') : null,
      ),
    ),

    rebuildBar,

    h('div', { class: 'summary-bar' },
      h('div', { class: 'stat-pill' }, 'Recordings', h('strong', {}, String(recs.length))),
      h('div', { class: 'stat-pill' }, 'Good', h('strong', {}, String(nGood))),
      h('div', { class: 'stat-pill' }, 'To review', h('strong', {}, String(nReview))),
      h('div', { class: 'stat-pill' }, 'Excluded / Failed', h('strong', {}, `${nExcl} / ${nFail}`)),
    ),

    condRows.length ? h('section', { class: 'block' },
      h('h2', { class: 'block-title' }, 'Condition Summary (mean ± SEM)'),
      h('div', { class: 'table-wrap' },
        h('table', { class: 'data-table' },
          h('thead', {}, h('tr', {},
            h('th', {}, 'Condition'),
            h('th', { class: 'num' }, 'n'),
            h('th', { class: 'num' }, baseKey),
            h('th', { class: 'num' }, 'APA (mV)'),
            h('th', { class: 'num' }, 'dV/dt max (V/s)'),
            h('th', { class: 'num' }, 'APD90 (ms)'),
            h('th', { class: 'num' }, 'Triangulation (ms)'),
            h('th', { class: 'num' }, 'SD1 (ms)'),
            h('th', { class: 'num' }, 'SD2 (ms)'),
            mode === 'spontaneous' ? h('th', { class: 'num' }, 'Freq (Hz)') : null,
          )),
          h('tbody', {}, ...condRows.map(c => h('tr', {},
            h('td', {}, h('strong', {}, c.condition)),
            h('td', { class: 'num' }, String(c.n)),
            h('td', { class: 'num' }, fmtMS(c[baseKey], 1)),
            h('td', { class: 'num' }, fmtMS(c['APA (mV)'], 1)),
            h('td', { class: 'num' }, fmtMS(c['dV/dt max (V/s)'], 1)),
            h('td', { class: 'num' }, fmtMS(c['APD 90 (ms)'], 1)),
            h('td', { class: 'num' }, fmtMS(c['Triangulation (ms)'], 1)),
            h('td', { class: 'num' }, fmtMS(c['SD1 (ms)'], 2)),
            h('td', { class: 'num' }, fmtMS(c['SD2 (ms)'], 2)),
            mode === 'spontaneous' ? h('td', { class: 'num' }, fmtMS(c['Frequency (Hz)'], 2)) : null,
          ))),
        ),
      ),
    ) : null,

    h('section', { class: 'block' },
      h('h2', { class: 'block-title' }, 'Per-Recording Quality Control & Parameters'),
      h('p', { class: 'field-help', style: 'margin-bottom:10px' }, 'Click any row to inspect AP traces, first derivatives, steady-state selection, and Poincaré plot.'),
      h('div', { class: 'table-wrap' },
        h('table', { class: 'data-table' },
          h('thead', {}, h('tr', {},
            sortTh('Recording', 'filename'),
            sortTh('Condition', 'condition'),
            sortTh('Status', 'status'),
            sortTh(baseKey, 'baseline', true),
            sortTh('APA', 'apa', true),
            sortTh('dV/dt', 'dvdt', true),
            sortTh('APD90', 'apd90', true),
            sortTh('Tri', 'tri', true),
            sortTh('SD1', 'sd1', true),
            sortTh('SD2', 'sd2', true),
            h('th', {}, 'Notes'),
            h('th', {}, 'Action'),
          )),
          h('tbody', {}, ...sorted.map((r, idx) => {
            const sm = r.summary || {};
            const note = r.note || r.error || (r.warnings || []).join('; ') || '—';
            return h('tr', {
              class: `clickable${r.excluded ? ' is-excluded' : ''}`,
              onClick: () => {
                const defaultTab = mode === 'paced' ? 'ap_parameters' : 'gap_free';
                const avail = Object.keys(r.plots || {});
                state.dialog = {
                  type: 'qc',
                  records: sorted,
                  idx,
                  plotTab: avail.includes(defaultTab) ? defaultTab : (avail[0] || 'error'),
                };
                renderDialog();
              },
            },
              h('td', {}, h('strong', {}, r.filename)),
              h('td', {}, r.condition),
              h('td', {}, statusTag(r)),
              h('td', { class: 'num' }, fmtNum(sm[baseKey], 1)),
              h('td', { class: 'num' }, fmtNum(sm['APA (mV)'], 1)),
              h('td', { class: 'num' }, fmtNum(sm['dV/dt max (V/s)'], 1)),
              h('td', { class: 'num' }, fmtNum(sm['APD 90 (ms)'], 1)),
              h('td', { class: 'num' }, fmtNum(sm['Triangulation (ms)'], 1)),
              h('td', { class: 'num' }, fmtNum(sm['SD1 (ms)'], 2)),
              h('td', { class: 'num' }, fmtNum(sm['SD2 (ms)'], 2)),
              h('td', { class: 'muted' }, note),
              h('td', { onClick: e => e.stopPropagation() },
                r.status !== 'failed' ? h('button', {
                  type: 'button',
                  class: `btn btn-sm ${r.excluded ? 'btn-run' : 'btn-stop'}`,
                  onClick: () => toggleExclude(r, !r.excluded),
                }, r.excluded ? 'Include' : 'Exclude') : null,
              ),
            );
          })),
        ),
      ),
    ),

    plotEntries.length ? h('section', { class: 'block' },
      h('h2', { class: 'block-title' }, 'Summary Figures (LS Theme)'),
      h('div', { class: 'plots-grid' }, ...plotEntries.map(([_, p]) => {
        const pngSrc = `${fileUrl(p.png)}?t=${bust}`;
        const pdfHref = fileUrl(p.pdf, true);
        return h('div', {
          class: 'plot-box',
          onClick: () => { state.dialog = { type: 'plot', title: p.title, src: pngSrc, pdf: pdfHref }; renderDialog(); },
        },
          h('img', { src: pngSrc, alt: p.title }),
          h('div', { class: 'plot-foot' },
            h('span', {}, p.title),
            h('a', { class: 'btn btn-sm btn-default', href: pdfHref, onClick: e => e.stopPropagation() }, 'Vector PDF'),
          ),
        );
      })),
    ) : null,
  );
}

// ------------------------------------------------------------------ screen 3: Past runs
function renderRuns() {
  const runs = (state.bootstrap && state.bootstrap.runs) || [];
  return h('div', {},
    h('div', { class: 'results-header' },
      h('div', {},
        h('h1', { class: 'page-title' }, 'Past Runs'),
        h('p', { class: 'muted' }, 'Open any previous run to review traces or download reports.'),
      ),
      h('button', {
        type: 'button', class: 'btn btn-run',
        onClick: () => { state.screen = 'analyze'; syncNav(); render(); },
      }, 'New Analysis'),
    ),
    !runs.length
      ? h('p', { class: 'muted' }, 'No past runs found in results/.')
      : h('div', { class: 'table-wrap' },
        h('table', { class: 'data-table' },
          h('thead', {}, h('tr', {},
            h('th', {}, 'Run'),
            h('th', {}, 'Mode'),
            h('th', {}, 'Data folder'),
            h('th', { class: 'num' }, 'Duration'),
            h('th', {}, 'Summary'),
            h('th', {}, 'Action'),
          )),
          h('tbody', {}, ...runs.map(r => h('tr', {
            class: 'clickable',
            onClick: () => openSavedRun(r.run_name),
          },
            h('td', {}, h('strong', {}, r.run_name)),
            h('td', {}, r.mode === 'paced' ? 'Paced' : 'Spontaneous'),
            h('td', { class: 'muted' }, r.data_path),
            h('td', { class: 'num' }, fmtSec(r.elapsed_sec)),
            h('td', {}, `${r.n_good} good` + (r.n_review ? `, ${r.n_review} review` : '') + (r.n_excluded ? `, ${r.n_excluded} excluded` : '') + (r.n_failed ? `, ${r.n_failed} failed` : '')),
            h('td', { onClick: e => e.stopPropagation() },
              h('button', {
                type: 'button', class: 'btn btn-sm btn-stop',
                onClick: () => deleteSavedRun(r.run_name),
              }, 'Delete'),
            ),
          ))),
        ),
      ),
  );
}

// ------------------------------------------------------------------ QC dialog
const TAB_LABELS = {
  ap_parameters: 'AP & dV/dt',
  gap_free: 'Gap-free trace',
  ap_overlaid: 'Overlaid APs',
  ss_selection: 'Steady-state selection',
  apd_values: 'APD values',
  bvr_apd90: 'Poincaré BVR',
  error: 'Error trace',
};

function closeDialog() {
  state.dialog = null;
  document.body.classList.remove('no-scroll');
  document.getElementById('dialog-root').innerHTML = '';
}

function renderDialog() {
  const host = document.getElementById('dialog-root');
  host.innerHTML = '';
  const dlg = state.dialog;
  if (!dlg) {
    document.body.classList.remove('no-scroll');
    return;
  }
  document.body.classList.add('no-scroll');

  if (dlg.type === 'plot') {
    const ov = h('div', { class: 'overlay', onClick: e => { if (e.target === ov) closeDialog(); } },
      h('div', { class: 'dialog', role: 'dialog', 'aria-modal': 'true' },
        h('div', { class: 'dialog-head' },
          h('h2', { class: 'dialog-title' }, dlg.title),
          h('div', { class: 'results-actions' },
            dlg.pdf ? h('a', { class: 'btn btn-sm btn-run', href: dlg.pdf }, 'Download Vector PDF') : null,
            h('button', { type: 'button', class: 'btn btn-sm btn-default', onClick: closeDialog }, 'Close'),
          ),
        ),
        h('img', { class: 'dialog-img', src: dlg.src, alt: dlg.title }),
      ),
    );
    host.appendChild(ov);
    return;
  }

  const recs = dlg.records;
  const rec = recs[dlg.idx];
  const plots = rec.plots || {};
  const keys = Object.keys(plots);
  if (!keys.includes(dlg.plotTab) && keys.length) dlg.plotTab = keys[0];
  const rel = plots[dlg.plotTab];
  const imgSrc = rel
    ? `/api/runs/${encodeURIComponent(state.currentRunName)}/file/${rel.split('/').map(encodeURIComponent).join('/')}`
    : null;

  const noteInput = h('input', {
    class: 'form-control',
    style: 'max-width:420px',
    type: 'text',
    placeholder: 'Optional reviewer note...',
    value: rec.note || '',
    onBlur: e => { if (e.target.value !== (rec.note || '')) toggleExclude(rec, rec.excluded, e.target.value); },
  });

  const ov = h('div', { class: 'overlay', onClick: e => { if (e.target === ov) closeDialog(); } },
    h('div', { class: 'dialog', role: 'dialog', 'aria-modal': 'true' },
      h('div', { class: 'dialog-head' },
        h('div', {},
          h('h2', { class: 'dialog-title' }, `${rec.condition} / ${rec.filename}`),
          h('div', { style: 'margin-top:4px;display:flex;gap:8px;align-items:center;' },
            statusTag(rec),
            rec.sampling_rate_hz ? h('span', { class: 'muted' }, `${Math.round(rec.sampling_rate_hz)} Hz · ${rec.n_beats} beats`) : null,
          ),
        ),
        h('div', { class: 'results-actions' },
          h('span', { class: 'muted' }, `${dlg.idx + 1} / ${recs.length}`),
          h('button', {
            type: 'button', class: 'btn btn-sm btn-default', disabled: dlg.idx === 0,
            onClick: () => { dlg.idx -= 1; renderDialog(); },
          }, '◀ Prev'),
          h('button', {
            type: 'button', class: 'btn btn-sm btn-default', disabled: dlg.idx === recs.length - 1,
            onClick: () => { dlg.idx += 1; renderDialog(); },
          }, 'Next ▶'),
          h('button', { type: 'button', class: 'btn btn-sm btn-default', onClick: closeDialog }, 'Close'),
        ),
      ),
      (rec.warnings && rec.warnings.length)
        ? h('div', { class: 'preflight-note preflight-warn', style: 'margin-bottom:12px' },
          h('strong', {}, 'QC notes: '), rec.warnings.join('; '))
        : null,
      h('div', { class: 'dialog-bar' },
        h('div', { class: 'results-actions' },
          ...keys.map(k => h('button', {
            type: 'button',
            class: `btn btn-sm ${dlg.plotTab === k ? 'btn-run' : 'btn-default'}`,
            onClick: () => { dlg.plotTab = k; renderDialog(); },
          }, TAB_LABELS[k] || k)),
        ),
        rec.status !== 'failed' ? h('button', {
          type: 'button',
          class: `btn btn-sm ${rec.excluded ? 'btn-run' : 'btn-stop'}`,
          onClick: () => toggleExclude(rec, !rec.excluded, noteInput.value),
        }, rec.excluded ? 'Include in summary' : 'Exclude from summary') : null,
      ),
      imgSrc
        ? h('img', { class: 'dialog-img', src: imgSrc, alt: rec.filename })
        : h('p', { class: 'muted' }, 'No diagnostic figure available.'),
      rec.status !== 'failed' ? h('div', { style: 'margin-top:12px;display:flex;align-items:center;gap:10px;' },
        h('label', { style: 'font-weight:700;font-size:13px' }, 'Note:'),
        noteInput,
      ) : null,
    ),
  );
  host.appendChild(ov);
}

function render() {
  const main = document.getElementById('main');
  main.innerHTML = '';
  if (state.screen === 'analyze') main.appendChild(renderAnalyze());
  else if (state.screen === 'results') main.appendChild(renderResults());
  else main.appendChild(renderRuns());
}

document.addEventListener('keydown', e => {
  if (!state.dialog) return;
  if (e.key === 'Escape') closeDialog();
  if (state.dialog.type === 'qc' && document.activeElement.tagName !== 'INPUT') {
    if (e.key === 'ArrowLeft' && state.dialog.idx > 0) { state.dialog.idx -= 1; renderDialog(); }
    if (e.key === 'ArrowRight' && state.dialog.idx < state.dialog.records.length - 1) { state.dialog.idx += 1; renderDialog(); }
  }
});

async function boot() {
  document.getElementById('logo-home').addEventListener('click', e => {
    e.preventDefault();
    state.screen = 'analyze';
    syncNav();
    render();
  });
  document.getElementById('nav-analyze').addEventListener('click', () => {
    state.screen = 'analyze';
    syncNav();
    render();
  });
  document.getElementById('nav-results').addEventListener('click', () => {
    if (!state.currentRunName) return;
    state.screen = 'results';
    syncNav();
    render();
  });
  document.getElementById('nav-runs').addEventListener('click', async () => {
    state.screen = 'runs';
    await refreshBootstrap();
    render();
  });

  try {
    await refreshBootstrap();
    render();
  } catch (err) {
    toast(`Could not connect to BAPTA server: ${err.message}`, true);
  }
}

boot();
