/**
 * Live Simultaneous Interpreter - Main Application Controller
 * Features:
 *  - Mode 1: 1:1 Bidirectional Conversation (+ 180° Face-to-Face Split, Auto-Turn, Text Fallback)
 *  - Mode 2: Continuous Live Subtitles / Lecture Mode (+ Fullscreen, Font Size, Auto-Restart Watchdog)
 *  - Dual Engine: Free Default Engine + Optional Gemini API Context-Aware Interpretation
 *  - Anti-Echo TTS Guard, Live Audio Visualizer, Session Persistence, TXT/SRT Export
 */

(() => {
  'use strict';

  const STORAGE_SETTINGS = 'interpreter-settings-v1';
  const STORAGE_HISTORY = 'interpreter-history-v1';
  const STORAGE_THEME = 'interpreter-color-scheme';

  const translator = new window.TranslatorService();
  const SpeechRecognitionCtor = window.SpeechRecognition || window.webkitSpeechRecognition || null;
  const isMobile = /Android|iPhone|iPad|iPod/i.test(navigator.userAgent);

  // =========================================================================
  // Application State
  // =========================================================================
  const defaultSettings = {
    langA: 'ko-KR',
    langB: 'en-US',
    engineMode: 'free', // 'free' | 'gemini'
    geminiApiKey: '',
    geminiModel: 'gemini-2.5-flash',
    contextPreset: 'general',
    ttsEnabled: true,
    subtitleTts: false,
    ttsRate: 1.0,
    liveInterim: true,
    pauseOnTts: true,
    autoTurn: false,
    faceToFace: false,
    subtitleOnly: false,
    subtitleSize: 'md',
    textAutoTranslate: true
  };

  let settings = loadSettings();
  let history = loadHistory(); // Array of { id, mode, side, fromCode, toCode, fromName, toName, source, target, engine, timestamp, durationMs }

  const runtime = {
    activeMode: 'conversation', // 'conversation' | 'subtitle'
    isListening: false,
    listeningSide: null, // 'A' | 'B' | 'SUB'
    pausedForTts: false,
    recognition: null,
    interimTimer: null,
    interimAbort: null,
    textTimer: null,
    textAbort: null,
    lastTextResult: '',
    lastInterimSource: '',
    restartTimer: null,
    sessionStartTime: null,
    segmentStartTime: null,
    audioCtx: null,
    analyser: null,
    micStream: null,
    vizRaf: null,
    ttsSafetyTimer: null,
    lastResultId: { A: null, B: null }
  };

  // =========================================================================
  // DOM References
  // =========================================================================
  const $ = (id) => document.getElementById(id);

  const dom = {
    engineBadge: $('engineBadge'),
    tabConversation: $('tabConversation'),
    tabSubtitle: $('tabSubtitle'),
    tabText: $('tabText'),
    panelConversation: $('panelConversation'),
    panelSubtitle: $('panelSubtitle'),
    panelText: $('panelText'),
    btnTtsToggle: $('btnTtsToggle'),
    ttsToggleLabel: $('ttsToggleLabel'),
    btnExportOpen: $('btnExportOpen'),
    btnSettingsOpen: $('btnSettingsOpen'),
    langA: $('langA'),
    langB: $('langB'),
    btnSwapLang: $('btnSwapLang'),
    noticeBanner: $('noticeBanner'),
    noticeText: $('noticeText'),
    btnNoticeClose: $('btnNoticeClose'),

    // Conversation mode
    btnFaceToFace: $('btnFaceToFace'),
    btnAutoTurn: $('btnAutoTurn'),
    btnTextOnly: $('btnTextOnly'),
    convStatusPill: $('convStatusPill'),
    btnClearHistory: $('btnClearHistory'),
    convChatView: $('convChatView'),
    chatFeed: $('chatFeed'),
    chatEmptyState: $('chatEmptyState'),
    quickPhrases: $('quickPhrases'),
    convLivePreview: $('convLivePreview'),
    convLiveSpeakerLabel: $('convLiveSpeakerLabel'),
    convLiveSource: $('convLiveSource'),
    convLiveTarget: $('convLiveTarget'),
    btnMicA: $('btnMicA'),
    btnMicB: $('btnMicB'),
    micRingA: $('micRingA'),
    micRingB: $('micRingB'),
    micLabelA: $('micLabelA'),
    micLabelB: $('micLabelB'),
    micSubA: $('micSubA'),
    micSubB: $('micSubB'),
    textInputForm: $('textInputForm'),
    textInputSide: $('textInputSide'),
    textInputField: $('textInputField'),

    // Face-to-Face split view
    faceSplitView: $('faceSplitView'),
    splitTagA: $('splitTagA'),
    splitTagB: $('splitTagB'),
    splitPrimaryA: $('splitPrimaryA'),
    splitSecondaryA: $('splitSecondaryA'),
    splitPrimaryB: $('splitPrimaryB'),
    splitSecondaryB: $('splitSecondaryB'),
    btnSplitMicA: $('btnSplitMicA'),
    btnSplitMicB: $('btnSplitMicB'),
    splitMicLabelA: $('splitMicLabelA'),
    splitMicLabelB: $('splitMicLabelB'),
    btnSplitReplayA: $('btnSplitReplayA'),
    btnSplitReplayB: $('btnSplitReplayB'),

    // Subtitle mode
    subtitleDirectionBadge: $('subtitleDirectionBadge'),
    btnSubtitleOnlyToggle: $('btnSubtitleOnlyToggle'),
    subStatusPill: $('subStatusPill'),
    btnFullscreen: $('btnFullscreen'),
    btnClearSubtitles: $('btnClearSubtitles'),
    subtitleStage: $('subtitleStage'),
    subtitleLiveCard: $('subtitleLiveCard'),
    subtitleLiveStateText: $('subtitleLiveStateText'),
    subtitleCurrentSource: $('subtitleCurrentSource'),
    subtitleCurrentTarget: $('subtitleCurrentTarget'),
    subtitleLog: $('subtitleLog'),
    waveformBars: $('waveformBars'),
    btnStreamToggle: $('btnStreamToggle'),
    streamBtnLabel: $('streamBtnLabel'),
    chkSubtitleTts: $('chkSubtitleTts'),

    // Text-only mode
    textDirectionBadge: $('textDirectionBadge'),
    chkTextAutoTranslate: $('chkTextAutoTranslate'),
    textStatusPill: $('textStatusPill'),
    btnTextClear: $('btnTextClear'),
    textSourceLangLabel: $('textSourceLangLabel'),
    textTargetLangLabel: $('textTargetLangLabel'),
    textCharCount: $('textCharCount'),
    textResultEngine: $('textResultEngine'),
    textSourceArea: $('textSourceArea'),
    textTargetArea: $('textTargetArea'),
    btnTextSpeakSource: $('btnTextSpeakSource'),
    btnTextTranslateNow: $('btnTextTranslateNow'),
    btnTextSpeakTarget: $('btnTextSpeakTarget'),
    btnTextCopyTarget: $('btnTextCopyTarget'),

    // Settings dialog
    settingsDialog: $('settingsDialog'),
    geminiSettingsBox: $('geminiSettingsBox'),
    geminiApiKey: $('geminiApiKey'),
    btnToggleKeyVis: $('btnToggleKeyVis'),
    btnTestGemini: $('btnTestGemini'),
    btnClearKey: $('btnClearKey'),
    geminiTestResult: $('geminiTestResult'),
    geminiModel: $('geminiModel'),
    contextPreset: $('contextPreset'),
    ttsRate: $('ttsRate'),
    ttsRateVal: $('ttsRateVal'),
    chkLiveInterim: $('chkLiveInterim'),
    chkPauseOnTts: $('chkPauseOnTts'),
    themeSystemLabel: $('themeSystemLabel'),

    // Export dialog
    exportDialog: $('exportDialog'),
    exportSummaryText: $('exportSummaryText'),
    exportPreview: $('exportPreview'),
    btnCopyAll: $('btnCopyAll'),
    btnDownloadTxt: $('btnDownloadTxt'),
    btnDownloadSrt: $('btnDownloadSrt'),

    toastContainer: $('toastContainer')
  };

  // =========================================================================
  // Initialization
  // =========================================================================
  function init() {
    populateLanguageSelects();
    applySettingsToUI();
    initThemeControls();
    initDialogClosedByFallback();
    checkEnvironmentNotices();
    clearTextTarget();
    renderHistory();
    bindEvents();

    // Warm up speechSynthesis voices list
    if ('speechSynthesis' in window) {
      window.speechSynthesis.getVoices();
      window.speechSynthesis.onvoiceschanged = () => window.speechSynthesis.getVoices();
    }
  }

  function loadSettings() {
    try {
      const raw = localStorage.getItem(STORAGE_SETTINGS);
      if (!raw) return { ...defaultSettings };
      return { ...defaultSettings, ...JSON.parse(raw) };
    } catch (_) {
      return { ...defaultSettings };
    }
  }

  function saveSettings() {
    try {
      localStorage.setItem(STORAGE_SETTINGS, JSON.stringify(settings));
    } catch (_) {}
  }

  function loadHistory() {
    try {
      const raw = localStorage.getItem(STORAGE_HISTORY);
      const parsed = raw ? JSON.parse(raw) : [];
      return Array.isArray(parsed) ? parsed.slice(-150) : [];
    } catch (_) {
      return [];
    }
  }

  function saveHistory() {
    try {
      localStorage.setItem(STORAGE_HISTORY, JSON.stringify(history.slice(-150)));
    } catch (_) {}
  }

  function populateLanguageSelects() {
    const buildOptions = () =>
      window.LANGUAGES.map(
        (l) => `<option value="${l.code}">${l.nameKo} (${l.native})</option>`
      ).join('');
    const html = buildOptions();
    dom.langA.innerHTML = html;
    dom.langB.innerHTML = html;
    dom.langA.value = settings.langA;
    dom.langB.value = settings.langB;
  }

  function applySettingsToUI() {
    const langA = translator.getLangByCode(settings.langA);
    const langB = translator.getLangByCode(settings.langB);

    dom.langA.value = langA.code;
    dom.langB.value = langB.code;

    // Labels
    dom.micLabelA.textContent = langA.nameKo;
    dom.micLabelB.textContent = langB.nameKo;

    dom.splitTagA.textContent = `${langA.nameKo} · ${langA.native}`;
    dom.splitTagB.textContent = `${langB.nameKo} · ${langB.native}`;
    if (!runtime.lastResultId.A) dom.splitPrimaryA.textContent = langA.hint;
    if (!runtime.lastResultId.B) dom.splitPrimaryB.textContent = langB.hint;
    updateListeningUI();

    dom.textInputSide.options[0].textContent = `${langA.nameKo} → ${langB.nameKo}`;
    dom.textInputSide.options[1].textContent = `${langB.nameKo} → ${langA.nameKo}`;
    dom.subtitleDirectionBadge.textContent = `${langA.nameKo} → ${langB.nameKo}`;
    dom.textDirectionBadge.textContent = `${langA.nameKo} → ${langB.nameKo}`;
    dom.textSourceLangLabel.textContent = `${langA.nameKo} (${langA.native})`;
    dom.textTargetLangLabel.textContent = `${langB.nameKo} (${langB.native})`;

    // Engine badge
    const isGeminiActive = settings.engineMode === 'gemini' && Boolean(settings.geminiApiKey.trim());
    dom.engineBadge.textContent = isGeminiActive ? `Gemini AI · ${settings.geminiModel}` : '무료 엔진';
    dom.engineBadge.classList.toggle('is-gemini', isGeminiActive);

    // Toggles
    const isTextOnly = !settings.ttsEnabled;
    dom.btnTtsToggle.setAttribute('aria-pressed', String(settings.ttsEnabled));
    dom.ttsToggleLabel.textContent = isTextOnly ? '글로만' : '음성+글';
    dom.btnTextOnly.setAttribute('aria-pressed', String(isTextOnly));
    dom.btnFaceToFace.setAttribute('aria-pressed', String(settings.faceToFace));
    dom.btnAutoTurn.setAttribute('aria-pressed', String(settings.autoTurn));
    dom.btnSubtitleOnlyToggle.setAttribute('aria-pressed', String(settings.subtitleOnly));
    dom.chkSubtitleTts.checked = settings.subtitleTts;
    dom.chkTextAutoTranslate.checked = settings.textAutoTranslate;

    dom.convChatView.hidden = settings.faceToFace;
    dom.faceSplitView.hidden = !settings.faceToFace;

    dom.subtitleStage.classList.toggle('translation-only', settings.subtitleOnly);
    dom.subtitleStage.classList.remove('size-sm', 'size-md', 'size-lg');
    dom.subtitleStage.classList.add(`size-${settings.subtitleSize}`);
    document.querySelectorAll('.size-btn').forEach((btn) => {
      btn.classList.toggle('is-active', btn.dataset.size === settings.subtitleSize);
    });

    // Settings dialog fields
    const engineRadio = document.querySelector(`input[name="engineMode"][value="${settings.engineMode}"]`);
    if (engineRadio) engineRadio.checked = true;
    dom.geminiSettingsBox.classList.toggle('is-dimmed', settings.engineMode !== 'gemini');
    dom.geminiApiKey.value = settings.geminiApiKey;
    dom.geminiModel.value = settings.geminiModel;
    dom.contextPreset.value = settings.contextPreset;
    dom.ttsRate.value = settings.ttsRate;
    dom.ttsRateVal.textContent = `${Number(settings.ttsRate).toFixed(2).replace(/\.00$/, '.0')}x`;
    dom.chkLiveInterim.checked = settings.liveInterim;
    dom.chkPauseOnTts.checked = settings.pauseOnTts;
  }

  function checkEnvironmentNotices() {
    if (!SpeechRecognitionCtor) {
      showNotice(
        '현재 브라우저는 실시간 음성 인식(Web Speech API)을 지원하지 않습니다. Chrome 또는 Edge 브라우저에서 열어주시거나, 하단 텍스트 입력창으로 통역을 이용해 주세요.'
      );
      return;
    }
    if (window.location.protocol === 'file:') {
      showNotice(
        '파일(file://)로 직접 여셨습니다. 매번 마이크 허용 팝업이 뜰 수 있으니, 폴더 안의 [로컬서버_실행.bat]으로 실행하시면 마이크 권한이 영구 저장됩니다.'
      );
    }
  }

  function showNotice(msg) {
    dom.noticeText.textContent = msg;
    dom.noticeBanner.hidden = false;
  }

  // =========================================================================
  // Theme Controls (Modern Web Guidance 3-state System/Light/Dark)
  // =========================================================================
  function initThemeControls() {
    const meta = document.querySelector('meta[name="color-scheme"]');
    const mq = window.matchMedia('(prefers-color-scheme: dark)');

    const updateSystemLabel = () => {
      dom.themeSystemLabel.textContent = `시스템 (${mq.matches ? '다크' : '라이트'})`;
    };
    updateSystemLabel();
    mq.addEventListener('change', updateSystemLabel);

    const syncRadiosFromMeta = () => {
      const current = meta.content || 'light dark';
      const radio = document.querySelector(`input[name="themeScheme"][value="${current}"]`);
      if (radio) radio.checked = true;
    };
    syncRadiosFromMeta();

    document.querySelectorAll('input[name="themeScheme"]').forEach((radio) => {
      radio.addEventListener('change', (e) => {
        const val = e.target.value;
        meta.content = val;
        try {
          if (val === 'light dark') {
            localStorage.removeItem(STORAGE_THEME);
          } else {
            localStorage.setItem(STORAGE_THEME, val);
          }
        } catch (_) {}
      });
    });

    window.addEventListener('storage', (e) => {
      if (e.key === STORAGE_THEME) {
        meta.content = e.newValue ?? 'light dark';
        syncRadiosFromMeta();
      }
    });
  }

  // Progressive enhancement fallback for <dialog closedby="any"> in Safari
  function initDialogClosedByFallback() {
    if ('closedBy' in HTMLDialogElement.prototype) return;
    const isOutside = (e, dialog) => {
      const r = dialog.getBoundingClientRect();
      return e.clientX < r.left || e.clientX > r.right || e.clientY < r.top || e.clientY > r.bottom;
    };
    for (const dialog of document.querySelectorAll('dialog[closedby="any"]')) {
      let pressedOutside = false;
      dialog.addEventListener('pointerdown', (e) => {
        pressedOutside = isOutside(e, dialog);
      });
      dialog.addEventListener('pointerup', (e) => {
        if (pressedOutside && isOutside(e, dialog)) dialog.close();
      });
    }
  }

  // =========================================================================
  // Event Binding
  // =========================================================================
  function bindEvents() {
    // Tabs
    [dom.tabConversation, dom.tabSubtitle, dom.tabText].forEach((tab) => {
      tab.addEventListener('click', () => switchMode(tab.dataset.mode));
    });

    // Header actions
    const toggleTextOnlyMode = () => {
      settings.ttsEnabled = !settings.ttsEnabled;
      if (!settings.ttsEnabled) {
        settings.subtitleTts = false;
        stopSpeaking();
      }
      saveSettings();
      applySettingsToUI();
      showToast(
        settings.ttsEnabled
          ? '음성+글 모드: 번역 결과를 음성으로도 읽어줍니다.'
          : '글로만 번역 모드: 소리 없이 화면에 글로만 번역합니다.'
      );
    };

    dom.btnTtsToggle.addEventListener('click', toggleTextOnlyMode);
    dom.btnTextOnly.addEventListener('click', toggleTextOnlyMode);

    dom.btnSettingsOpen.addEventListener('click', () => {
      dom.geminiTestResult.textContent = '';
      dom.geminiTestResult.className = 'test-result';
      dom.settingsDialog.showModal();
    });

    dom.settingsDialog.addEventListener('close', () => {
      dom.settingsDialog.returnValue = '';
      if (settings.engineMode === 'gemini' && !settings.geminiApiKey.trim()) {
        showToast('Gemini API 키가 비어 있어 무료 엔진으로 자동 동작합니다.');
      }
      applySettingsToUI();
    });

    dom.btnExportOpen.addEventListener('click', openExportDialog);
    dom.exportDialog.addEventListener('close', () => {
      dom.exportDialog.returnValue = '';
    });

    dom.btnNoticeClose.addEventListener('click', () => {
      dom.noticeBanner.hidden = true;
    });

    // Language selectors & swap
    dom.langA.addEventListener('change', () => {
      if (dom.langA.value === settings.langB) {
        settings.langB = settings.langA;
      }
      settings.langA = dom.langA.value;
      stopRecognition();
      saveSettings();
      applySettingsToUI();
      if (runtime.activeMode === 'text' && dom.textSourceArea.value.trim()) {
        runTextModeTranslation();
      }
    });

    dom.langB.addEventListener('change', () => {
      if (dom.langB.value === settings.langA) {
        settings.langA = settings.langB;
      }
      settings.langB = dom.langB.value;
      stopRecognition();
      saveSettings();
      applySettingsToUI();
      if (runtime.activeMode === 'text' && dom.textSourceArea.value.trim()) {
        runTextModeTranslation();
      }
    });

    dom.btnSwapLang.addEventListener('click', swapLanguages);

    // Conversation sub-toolbar
    dom.btnFaceToFace.addEventListener('click', () => {
      settings.faceToFace = !settings.faceToFace;
      saveSettings();
      applySettingsToUI();
    });

    dom.btnAutoTurn.addEventListener('click', () => {
      settings.autoTurn = !settings.autoTurn;
      saveSettings();
      applySettingsToUI();
      showToast(settings.autoTurn ? '자동 교대 켜짐: 발화 후 상대방 마이크가 자동 켜집니다' : '자동 교대 꺼짐');
    });

    dom.btnClearHistory.addEventListener('click', () => {
      if (!history.some((h) => h.mode === 'conversation')) return;
      if (!confirm('1:1 대화 기록을 모두 비울까요?')) return;
      history = history.filter((h) => h.mode !== 'conversation');
      runtime.lastResultId = { A: null, B: null };
      saveHistory();
      renderHistory();
      applySettingsToUI();
      showToast('대화 기록을 비웠습니다.');
    });

    // Mic buttons (chat + face-to-face)
    dom.btnMicA.addEventListener('click', () => toggleConversationMic('A'));
    dom.btnMicB.addEventListener('click', () => toggleConversationMic('B'));
    dom.btnSplitMicA.addEventListener('click', () => toggleConversationMic('A'));
    dom.btnSplitMicB.addEventListener('click', () => toggleConversationMic('B'));

    dom.btnSplitReplayA.addEventListener('click', () => replayLatestForSide('A'));
    dom.btnSplitReplayB.addEventListener('click', () => replayLatestForSide('B'));

    // Quick phrases & Text input fallback
    dom.quickPhrases.addEventListener('click', (e) => {
      const chip = e.target.closest('.quick-chip');
      if (!chip) return;
      handleManualText('A', chip.dataset.text);
    });

    dom.textInputForm.addEventListener('submit', (e) => {
      e.preventDefault();
      const text = dom.textInputField.value.trim();
      if (!text) return;
      const side = dom.textInputSide.value;
      dom.textInputField.value = '';
      handleManualText(side, text);
    });

    // Subtitle mode controls
    dom.btnStreamToggle.addEventListener('click', toggleSubtitleStream);
    dom.btnSubtitleOnlyToggle.addEventListener('click', () => {
      settings.subtitleOnly = !settings.subtitleOnly;
      saveSettings();
      applySettingsToUI();
    });

    document.querySelectorAll('.size-btn').forEach((btn) => {
      btn.addEventListener('click', () => {
        settings.subtitleSize = btn.dataset.size;
        saveSettings();
        applySettingsToUI();
      });
    });

    dom.btnFullscreen.addEventListener('click', () => {
      if (!document.fullscreenElement) {
        dom.subtitleStage.requestFullscreen?.().catch(() => showToast('전체화면을 지원하지 않는 환경입니다.'));
      } else {
        document.exitFullscreen?.();
      }
    });

    dom.btnClearSubtitles.addEventListener('click', () => {
      history = history.filter((h) => h.mode !== 'subtitle');
      saveHistory();
      dom.subtitleCurrentSource.textContent = '시작 버튼을 누르고 자유롭게 말씀해 주세요...';
      dom.subtitleCurrentTarget.textContent = 'Press Start and speak freely to see live simultaneous translation...';
      renderHistory();
      showToast('자막 기록을 초기화했습니다.');
    });

    dom.chkSubtitleTts.addEventListener('change', () => {
      settings.subtitleTts = dom.chkSubtitleTts.checked;
      saveSettings();
    });

    // Text-only mode bindings
    dom.chkTextAutoTranslate.addEventListener('change', () => {
      settings.textAutoTranslate = dom.chkTextAutoTranslate.checked;
      saveSettings();
    });

    dom.textSourceArea.addEventListener('input', () => {
      const val = dom.textSourceArea.value;
      dom.textCharCount.textContent = `${val.length}자`;
      clearTimeout(runtime.textTimer);
      if (!val.trim()) {
        clearTextTarget();
        return;
      }
      if (settings.textAutoTranslate) {
        runtime.textTimer = setTimeout(runTextModeTranslation, 450);
      }
    });

    dom.textSourceArea.addEventListener('keydown', (e) => {
      if ((e.ctrlKey || e.metaKey) && e.key === 'Enter') {
        e.preventDefault();
        runTextModeTranslation();
      }
    });

    dom.btnTextTranslateNow.addEventListener('click', runTextModeTranslation);

    dom.btnTextClear.addEventListener('click', () => {
      clearTimeout(runtime.textTimer);
      if (runtime.textAbort) runtime.textAbort.abort();
      dom.textSourceArea.value = '';
      dom.textCharCount.textContent = '0자';
      clearTextTarget();
      dom.textSourceArea.focus();
    });

    dom.btnTextSpeakSource.addEventListener('click', () => {
      const txt = dom.textSourceArea.value.trim();
      if (!txt) return;
      speakText(txt, settings.langA);
    });

    dom.btnTextSpeakTarget.addEventListener('click', () => {
      if (!runtime.lastTextResult) return;
      speakText(runtime.lastTextResult, settings.langB);
    });

    dom.btnTextCopyTarget.addEventListener('click', async () => {
      if (!runtime.lastTextResult) {
        showToast('복사할 번역문이 없습니다.');
        return;
      }
      try {
        await navigator.clipboard.writeText(runtime.lastTextResult);
        showToast('번역문을 복사했습니다.');
      } catch (_) {}
    });

    // Settings form bindings
    document.querySelectorAll('input[name="engineMode"]').forEach((r) => {
      r.addEventListener('change', (e) => {
        settings.engineMode = e.target.value;
        saveSettings();
        applySettingsToUI();
      });
    });

    dom.geminiApiKey.addEventListener('input', () => {
      settings.geminiApiKey = dom.geminiApiKey.value.trim();
      saveSettings();
      applySettingsToUI();
    });

    dom.btnToggleKeyVis.addEventListener('click', () => {
      const isPwd = dom.geminiApiKey.type === 'password';
      dom.geminiApiKey.type = isPwd ? 'text' : 'password';
      dom.btnToggleKeyVis.textContent = isPwd ? '숨김' : '보기';
    });

    dom.btnClearKey.addEventListener('click', () => {
      settings.geminiApiKey = '';
      dom.geminiApiKey.value = '';
      saveSettings();
      applySettingsToUI();
      dom.geminiTestResult.textContent = '저장된 키를 삭제했습니다.';
      dom.geminiTestResult.className = 'test-result';
    });

    dom.btnTestGemini.addEventListener('click', testGeminiKey);

    dom.geminiModel.addEventListener('change', () => {
      settings.geminiModel = dom.geminiModel.value;
      saveSettings();
      applySettingsToUI();
    });

    dom.contextPreset.addEventListener('change', () => {
      settings.contextPreset = dom.contextPreset.value;
      saveSettings();
    });

    dom.ttsRate.addEventListener('input', () => {
      settings.ttsRate = parseFloat(dom.ttsRate.value);
      dom.ttsRateVal.textContent = `${settings.ttsRate.toFixed(2).replace(/\.00$/, '.0')}x`;
      saveSettings();
    });

    dom.chkLiveInterim.addEventListener('change', () => {
      settings.liveInterim = dom.chkLiveInterim.checked;
      saveSettings();
    });

    dom.chkPauseOnTts.addEventListener('change', () => {
      settings.pauseOnTts = dom.chkPauseOnTts.checked;
      saveSettings();
    });

    // Export buttons
    dom.btnCopyAll.addEventListener('click', async () => {
      if (!dom.exportPreview.value) return;
      try {
        await navigator.clipboard.writeText(dom.exportPreview.value);
        showToast('전체 통역 기록을 클립보드에 복사했습니다.');
      } catch (_) {
        dom.exportPreview.select();
        document.execCommand('copy');
        showToast('전체 통역 기록을 복사했습니다.');
      }
    });

    dom.btnDownloadTxt.addEventListener('click', () => downloadExport('txt'));
    dom.btnDownloadSrt.addEventListener('click', () => downloadExport('srt'));

    // Global Keyboard Shortcuts
    document.addEventListener('keydown', (e) => {
      const tag = document.activeElement?.tagName;
      if (tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT') return;
      if (dom.settingsDialog.open || dom.exportDialog.open) return;

      if (e.altKey && (e.key === 's' || e.key === 'S')) {
        e.preventDefault();
        swapLanguages();
        return;
      }

      if (runtime.activeMode === 'conversation') {
        if (e.key === '1') {
          e.preventDefault();
          toggleConversationMic('A');
        } else if (e.key === '2') {
          e.preventDefault();
          toggleConversationMic('B');
        }
      } else if (runtime.activeMode === 'subtitle') {
        if (e.code === 'Space') {
          e.preventDefault();
          toggleSubtitleStream();
        }
      }
    });
  }

  function switchMode(mode) {
    if (runtime.activeMode === mode) return;
    stopRecognition();
    stopSpeaking();
    runtime.activeMode = mode;

    const tabs = [
      [dom.tabConversation, dom.panelConversation, 'conversation'],
      [dom.tabSubtitle, dom.panelSubtitle, 'subtitle'],
      [dom.tabText, dom.panelText, 'text']
    ];
    tabs.forEach(([tab, panel, key]) => {
      const active = mode === key;
      tab.classList.toggle('is-active', active);
      tab.setAttribute('aria-selected', String(active));
      panel.hidden = !active;
      panel.classList.toggle('is-active', active);
    });
    if (mode === 'text') {
      dom.textSourceArea.focus();
    }
  }

  function swapLanguages() {
    stopRecognition();
    const tmp = settings.langA;
    settings.langA = settings.langB;
    settings.langB = tmp;
    saveSettings();
    applySettingsToUI();

    if (runtime.activeMode === 'text' && runtime.lastTextResult) {
      dom.textSourceArea.value = runtime.lastTextResult;
      dom.textCharCount.textContent = `${dom.textSourceArea.value.length}자`;
      runTextModeTranslation();
    }
    showToast('언어 방향을 바꿨습니다.');
  }

  function clearTextTarget() {
    runtime.lastTextResult = '';
    dom.textTargetArea.textContent = '번역된 글이 여기에 표시됩니다.';
    dom.textTargetArea.classList.add('is-placeholder');
    dom.textResultEngine.textContent = '대기 중';
    dom.textStatusPill.textContent = '글로만 번역';
  }

  async function runTextModeTranslation() {
    const src = dom.textSourceArea.value.trim();
    if (!src) {
      clearTextTarget();
      return;
    }

    if (runtime.textAbort) runtime.textAbort.abort();
    const controller = new AbortController();
    runtime.textAbort = controller;

    const fromLang = translator.getLangByCode(settings.langA);
    const toLang = translator.getLangByCode(settings.langB);

    dom.textStatusPill.textContent = '번역 중...';
    dom.textResultEngine.textContent = '번역 중...';

    try {
      const res = await translator.translate({
        text: src,
        fromLang,
        toLang,
        engine: settings.engineMode,
        apiKey: settings.geminiApiKey,
        model: settings.geminiModel,
        preset: settings.contextPreset,
        context: [],
        isInterim: false,
        signal: controller.signal
      });
      if (controller.signal.aborted) return;

      runtime.lastTextResult = res.text;
      dom.textTargetArea.textContent = res.text;
      dom.textTargetArea.classList.remove('is-placeholder');
      dom.textResultEngine.textContent = res.usedEngine === 'gemini' ? 'Gemini AI' : '무료 엔진';
      dom.textStatusPill.textContent = '번역 완료';

      if (res.usedEngine === 'free-fallback' && res.error) {
        showToast(`Gemini 오류로 무료 엔진 자동 전환됨: ${res.error.slice(0, 48)}`);
      }
    } catch (err) {
      if (err.name === 'AbortError') return;
      dom.textStatusPill.textContent = '번역 오류';
      dom.textResultEngine.textContent = '오류';
      showToast(`번역 실패: ${err.message || '네트워크를 확인해 주세요'}`);
    }
  }

  async function testGeminiKey() {
    const key = dom.geminiApiKey.value.trim();
    if (!key) {
      dom.geminiTestResult.textContent = 'API 키를 먼저 입력해 주세요.';
      dom.geminiTestResult.className = 'test-result is-err';
      return;
    }
    dom.btnTestGemini.disabled = true;
    dom.geminiTestResult.textContent = 'Gemini API 연결 확인 중...';
    dom.geminiTestResult.className = 'test-result';
    try {
      const res = await translator.testGeminiConnection(key, settings.geminiModel);
      dom.geminiTestResult.textContent = `연결 성공 (${res.ms}ms): "${res.text}"`;
      dom.geminiTestResult.className = 'test-result is-ok';
    } catch (err) {
      dom.geminiTestResult.textContent = `연결 실패: ${err.message}`;
      dom.geminiTestResult.className = 'test-result is-err';
    } finally {
      dom.btnTestGemini.disabled = false;
    }
  }

  // =========================================================================
  // Speech Recognition Engine (Conversation & Continuous Subtitle Stream)
  // =========================================================================
  function toggleConversationMic(side) {
    if (!SpeechRecognitionCtor) {
      showToast('이 브라우저는 음성 인식을 지원하지 않습니다. 아래 입력창을 이용해 주세요.');
      return;
    }
    if (runtime.isListening && runtime.listeningSide === side) {
      stopRecognition();
      return;
    }
    stopSpeaking();
    startRecognition(side);
  }

  function toggleSubtitleStream() {
    if (!SpeechRecognitionCtor) {
      showToast('이 브라우저는 실시간 음성 인식을 지원하지 않습니다.');
      return;
    }
    if (runtime.isListening && runtime.listeningSide === 'SUB') {
      stopRecognition();
    } else {
      stopSpeaking();
      runtime.sessionStartTime = Date.now();
      startRecognition('SUB');
    }
  }

  function startRecognition(side) {
    // Cleanly stop any previous instance first
    teardownRecognitionInstance();

    const fromCode = side === 'B' ? settings.langB : settings.langA;
    const fromLang = translator.getLangByCode(fromCode);

    const rec = new SpeechRecognitionCtor();
    rec.lang = fromLang.code;
    rec.interimResults = true;
    rec.continuous = true; // Stay continuously active until explicitly turned off
    rec.maxAlternatives = 1;

    runtime.recognition = rec;
    runtime.isListening = true;
    runtime.listeningSide = side;
    runtime.pausedForTts = false;
    runtime.lastInterimSource = '';
    runtime.segmentStartTime = Date.now();

    updateListeningUI();
    startAudioVisualizer();

    rec.onresult = (event) => {
      if (runtime.pausedForTts) return;

      let interimText = '';
      let finalText = '';

      for (let i = event.resultIndex; i < event.results.length; i++) {
        const res = event.results[i];
        const transcript = res[0]?.transcript || '';
        if (res.isFinal) {
          finalText += transcript;
        } else {
          interimText += transcript;
        }
      }

      if (interimText.trim()) {
        handleInterimSpeech(side, interimText.trim());
      }

      if (finalText.trim()) {
        clearInterimDebounce();
        runtime.lastInterimSource = '';
        const durationMs = Math.max(1200, Date.now() - (runtime.segmentStartTime || Date.now()));
        runtime.segmentStartTime = Date.now();
        handleFinalSpeech(side, finalText.trim(), durationMs);
      }
    };

    rec.onerror = (event) => {
      const code = event.error;
      if (code === 'no-speech' || code === 'aborted') {
        // Keep listening continuously; onend watchdog will restart silently if needed
        return;
      }

      if (code === 'not-allowed' || code === 'service-not-allowed') {
        showToast('마이크 권한이 차단되었습니다. 브라우저 주소창 왼쪽에서 마이크를 허용해 주세요.');
        stopRecognition();
        return;
      }
      if (code === 'network') {
        showToast('음성 인식 네트워크 오류가 발생했습니다. 인터넷 연결을 확인해 주세요.');
      }
    };

    rec.onend = () => {
      // If user explicitly stopped or switched, do not restart
      if (runtime.recognition !== rec) return;

      if (runtime.isListening && !runtime.pausedForTts) {
        // Seamless auto-restart watchdog so mic stays ON until user clicks to turn OFF
        clearTimeout(runtime.restartTimer);
        runtime.restartTimer = setTimeout(() => {
          if (runtime.isListening && runtime.listeningSide === side && !runtime.pausedForTts) {
            try {
              rec.start();
            } catch (_) {
              startRecognition(side);
            }
          }
        }, 160);
      }
    };

    try {
      rec.start();
    } catch (err) {
      showToast('마이크를 시작하지 못했습니다. 잠시 후 다시 시도해 주세요.');
      stopRecognition();
    }
  }

  function teardownRecognitionInstance() {
    clearTimeout(runtime.restartTimer);
    runtime.restartTimer = null;
    clearInterimDebounce();
    if (runtime.recognition) {
      const old = runtime.recognition;
      runtime.recognition = null;
      old.onresult = null;
      old.onerror = null;
      old.onend = null;
      try {
        old.stop();
      } catch (_) {}
    }
  }

  function stopRecognition() {
    runtime.isListening = false;
    runtime.listeningSide = null;
    runtime.pausedForTts = false;
    teardownRecognitionInstance();
    stopAudioVisualizer();
    hideConvLivePreview();
    updateListeningUI();
  }

  function clearInterimDebounce() {
    if (runtime.interimTimer) {
      clearTimeout(runtime.interimTimer);
      runtime.interimTimer = null;
    }
    if (runtime.interimAbort) {
      runtime.interimAbort.abort();
      runtime.interimAbort = null;
    }
  }

  // =========================================================================
  // Live Interim & Final Translation Pipeline
  // =========================================================================
  function getDirectionForSide(side) {
    if (side === 'B') {
      return {
        fromLang: translator.getLangByCode(settings.langB),
        toLang: translator.getLangByCode(settings.langA)
      };
    }
    return {
      fromLang: translator.getLangByCode(settings.langA),
      toLang: translator.getLangByCode(settings.langB)
    };
  }

  function handleInterimSpeech(side, interimText) {
    const { fromLang, toLang } = getDirectionForSide(side);

    if (side === 'SUB') {
      dom.subtitleCurrentSource.textContent = interimText;
    } else {
      dom.convLivePreview.hidden = false;
      dom.convLiveSpeakerLabel.textContent = `${fromLang.nameKo} 듣는 중...`;
      dom.convLiveSource.textContent = interimText;
      if (settings.faceToFace) {
        if (side === 'A') dom.splitSecondaryA.textContent = interimText;
        else dom.splitSecondaryB.textContent = interimText;
      }
    }

    if (!settings.liveInterim || interimText === runtime.lastInterimSource) return;
    runtime.lastInterimSource = interimText;

    clearInterimDebounce();
    runtime.interimTimer = setTimeout(async () => {
      const controller = new AbortController();
      runtime.interimAbort = controller;
      try {
        const res = await translator.translate({
          text: interimText,
          fromLang,
          toLang,
          engine: 'free', // Always ultra-fast low-latency preview while speaking
          isInterim: true,
          signal: controller.signal
        });
        if (controller.signal.aborted) return;

        if (side === 'SUB') {
          dom.subtitleCurrentTarget.textContent = res.text;
        } else {
          dom.convLiveTarget.textContent = res.text;
          if (settings.faceToFace) {
            if (side === 'A') dom.splitPrimaryB.textContent = res.text;
            else dom.splitPrimaryA.textContent = res.text;
          }
        }
      } catch (err) {
        if (err.name !== 'AbortError') {
          // Silently ignore transient interim errors; final pass will handle it
        }
      }
    }, 420);
  }

  async function handleFinalSpeech(side, sourceText, durationMs = 2500) {
    const isSub = side === 'SUB';
    const { fromLang, toLang } = getDirectionForSide(side);
    const mode = isSub ? 'subtitle' : 'conversation';

    if (isSub) {
      dom.subtitleCurrentSource.textContent = sourceText;
    } else {
      dom.convLivePreview.hidden = false;
      dom.convLiveSpeakerLabel.textContent = '번역 중...';
      dom.convLiveSource.textContent = sourceText;
    }

    // Recent context for Gemini coherent interpretation
    const recentContext = history
      .filter((h) => h.mode === mode)
      .slice(-4)
      .map((h) => ({
        fromName: h.fromName,
        toName: h.toName,
        source: h.source,
        target: h.target
      }));

    try {
      const res = await translator.translate({
        text: sourceText,
        fromLang,
        toLang,
        engine: settings.engineMode,
        apiKey: settings.geminiApiKey,
        model: settings.geminiModel,
        preset: settings.contextPreset,
        context: recentContext,
        isInterim: false
      });

      if (res.usedEngine === 'free-fallback' && res.error) {
        showToast(`Gemini 오류로 무료 엔진 자동 전환됨: ${res.error.slice(0, 48)}`);
      }

      const entry = {
        id: `${Date.now()}-${Math.random().toString(36).slice(2, 7)}`,
        mode,
        side: isSub ? 'A' : side,
        fromCode: fromLang.code,
        toCode: toLang.code,
        fromName: fromLang.nameKo,
        toName: toLang.nameKo,
        source: sourceText,
        target: res.text,
        engine: res.usedEngine,
        timestamp: Date.now(),
        durationMs
      };

      history.push(entry);
      saveHistory();

      if (isSub) {
        dom.subtitleCurrentSource.textContent = entry.source;
        dom.subtitleCurrentTarget.textContent = entry.target;
        appendSubtitleLogItem(entry);
        if (settings.subtitleTts) {
          speakText(entry.target, toLang.code, { resumeSide: runtime.isListening ? 'SUB' : null });
        }
      } else {
        hideConvLivePreview();
        appendChatBubble(entry);
        updateFaceSplitCards(entry);

        const shouldAutoTurn = settings.autoTurn && runtime.activeMode === 'conversation';
        const nextSide = side === 'A' ? 'B' : 'A';
        const targetResumeSide = runtime.isListening ? (shouldAutoTurn ? nextSide : side) : null;

        if (settings.ttsEnabled) {
          speakText(entry.target, toLang.code, { resumeSide: targetResumeSide });
        } else if (shouldAutoTurn && runtime.isListening) {
          setTimeout(() => {
            if (runtime.isListening && runtime.activeMode === 'conversation') {
              startRecognition(nextSide);
            }
          }, 250);
        }
      }
    } catch (err) {
      hideConvLivePreview();
      showToast(`번역 실패: ${err.message || '네트워크를 확인해 주세요'}`);
    }
  }

  async function handleManualText(side, text) {
    stopRecognition();
    await handleFinalSpeech(side, text, 2000);
  }

  function hideConvLivePreview() {
    dom.convLivePreview.hidden = true;
    dom.convLiveSource.textContent = '';
    dom.convLiveTarget.textContent = '';
  }

  // =========================================================================
  // Text-to-Speech (TTS) with Anti-Echo Guard
  // =========================================================================
  function speakText(text, langCode, { resumeSide = null, onComplete } = {}) {
    if (!('speechSynthesis' in window) || !text) {
      if (resumeSide && runtime.isListening) startRecognition(resumeSide);
      onComplete?.();
      return;
    }

    stopSpeaking();

    const shouldPauseStt = settings.pauseOnTts && runtime.isListening;
    if (shouldPauseStt) {
      runtime.pausedForTts = true;
      clearTimeout(runtime.restartTimer);
      if (runtime.recognition) {
        try {
          runtime.recognition.stop();
        } catch (_) {}
      }
    }

    const utter = new SpeechSynthesisUtterance(text);
    utter.lang = langCode;
    utter.rate = settings.ttsRate || 1.0;

    // Pick best matching voice for the target language
    const voices = window.speechSynthesis.getVoices();
    const baseLang = langCode.split('-')[0].toLowerCase();
    const exactVoice = voices.find((v) => v.lang.toLowerCase() === langCode.toLowerCase());
    const nearVoice = voices.find((v) => v.lang.toLowerCase().startsWith(baseLang));
    if (exactVoice || nearVoice) {
      utter.voice = exactVoice || nearVoice;
    }

    let finished = false;
    const finish = () => {
      if (finished) return;
      finished = true;
      clearTimeout(runtime.ttsSafetyTimer);

      if (shouldPauseStt) {
        runtime.pausedForTts = false;
        if (resumeSide && runtime.isListening) {
          clearTimeout(runtime.restartTimer);
          runtime.restartTimer = setTimeout(() => {
            if (runtime.isListening && !runtime.pausedForTts) {
              startRecognition(resumeSide);
            }
          }, 180);
        } else {
          updateListeningUI();
        }
      } else if (resumeSide && runtime.isListening && runtime.listeningSide !== resumeSide) {
        startRecognition(resumeSide);
      } else {
        updateListeningUI();
      }
      onComplete?.();
    };

    utter.onstart = () => {
      setStatusPill(runtime.activeMode === 'subtitle' ? 'SUB' : 'A', '음성 출력 중...', 'is-speaking');
    };
    utter.onend = finish;
    utter.onerror = finish;

    // Safety fallback in case browser speechSynthesis stalls without firing onend
    const estMs = Math.max(4000, Math.min(25000, text.length * 140));
    runtime.ttsSafetyTimer = setTimeout(finish, estMs);

    window.speechSynthesis.speak(utter);
  }

  function stopSpeaking() {
    clearTimeout(runtime.ttsSafetyTimer);
    if ('speechSynthesis' in window) {
      window.speechSynthesis.cancel();
    }
  }

  function replayLatestForSide(side) {
    const id = runtime.lastResultId[side];
    const item = history.find((h) => h.id === id);
    if (!item) {
      showToast('재생할 통역 내용이 아직 없습니다.');
      return;
    }
    speakText(item.target, item.toCode, {
      resumeSide: runtime.isListening ? runtime.listeningSide : null
    });
  }

  // =========================================================================
  // Audio Visualizer (Web Audio API - Safe Desktop Enhancement)
  // =========================================================================
  async function startAudioVisualizer() {
    // Skip simultaneous getUserMedia on mobile to avoid exclusive mic lock conflicts with Web Speech API
    if (isMobile || !navigator.mediaDevices?.getUserMedia) {
      dom.waveformBars.classList.add('is-active');
      return;
    }

    try {
      const stream = await navigator.mediaDevices.getUserMedia({ audio: true });
      if (!runtime.isListening) {
        stream.getTracks().forEach((t) => t.stop());
        return;
      }
      const AudioCtx = window.AudioContext || window.webkitAudioContext;
      const ctx = new AudioCtx();
      const source = ctx.createMediaStreamSource(stream);
      const analyser = ctx.createAnalyser();
      analyser.fftSize = 64;
      source.connect(analyser);

      runtime.micStream = stream;
      runtime.audioCtx = ctx;
      runtime.analyser = analyser;

      const bins = new Uint8Array(analyser.frequencyBinCount);
      const bars = Array.from(dom.waveformBars.querySelectorAll('span'));
      dom.waveformBars.classList.add('is-active');

      const tick = () => {
        if (!runtime.isListening || !runtime.analyser) return;
        analyser.getByteFrequencyData(bins);
        let sum = 0;
        for (let i = 0; i < 12; i++) sum += bins[i];
        const avg = sum / 12 / 255;

        // Animate active mic ring in conversation mode
        const activeRing = runtime.listeningSide === 'A' ? dom.micRingA : runtime.listeningSide === 'B' ? dom.micRingB : null;
        if (activeRing) {
          const scale = 0.78 + avg * 0.65;
          activeRing.style.transform = `scale(${scale.toFixed(2)})`;
        }

        // Animate waveform bars in subtitle mode
        bars.forEach((bar, idx) => {
          const v = bins[(idx * 2) + 1] / 255;
          const h = Math.max(5, Math.round(6 + v * 22));
          bar.style.height = `${h}px`;
        });

        runtime.vizRaf = requestAnimationFrame(tick);
      };
      tick();
    } catch (_) {
      // Gracefully continue without visualizer if mic stream is busy
      dom.waveformBars.classList.add('is-active');
    }
  }

  function stopAudioVisualizer() {
    if (runtime.vizRaf) {
      cancelAnimationFrame(runtime.vizRaf);
      runtime.vizRaf = null;
    }
    if (runtime.micStream) {
      runtime.micStream.getTracks().forEach((t) => t.stop());
      runtime.micStream = null;
    }
    if (runtime.audioCtx) {
      runtime.audioCtx.close().catch(() => {});
      runtime.audioCtx = null;
    }
    runtime.analyser = null;
    dom.waveformBars.classList.remove('is-active');
    dom.waveformBars.querySelectorAll('span').forEach((b) => {
      b.style.height = '6px';
    });
    dom.micRingA.style.transform = '';
    dom.micRingB.style.transform = '';
  }

  // =========================================================================
  // UI Rendering
  // =========================================================================
  function updateListeningUI() {
    const recA = runtime.isListening && runtime.listeningSide === 'A';
    const recB = runtime.isListening && runtime.listeningSide === 'B';
    const recSub = runtime.isListening && runtime.listeningSide === 'SUB';

    const langA = translator.getLangByCode(settings.langA);
    const langB = translator.getLangByCode(settings.langB);

    dom.btnMicA.classList.toggle('is-recording', recA);
    dom.btnMicB.classList.toggle('is-recording', recB);
    dom.btnSplitMicA.classList.toggle('is-recording', recA);
    dom.btnSplitMicB.classList.toggle('is-recording', recB);

    dom.micSubA.textContent = recA ? '마이크 켜짐 · 눌러서 끄기 (1)' : `${langA.prompt} · 눌러서 켜기 (1)`;
    dom.micSubB.textContent = recB ? '마이크 켜짐 · 눌러서 끄기 (2)' : `${langB.prompt} · 눌러서 켜기 (2)`;
    dom.splitMicLabelA.textContent = recA ? '켜짐 · 끄기' : langA.prompt;
    dom.splitMicLabelB.textContent = recB ? '켜짐 · 끄기' : langB.prompt;

    dom.btnStreamToggle.classList.toggle('is-streaming', recSub);
    dom.subtitleLiveCard.classList.toggle('is-live', recSub);
    dom.streamBtnLabel.textContent = recSub
      ? '실시간 동시통역 중지 (Space)'
      : '실시간 동시통역 시작 (Space)';
    dom.subtitleLiveStateText.textContent = recSub
      ? '실시간 동시통역 진행 중 (LIVE)'
      : '실시간 동시통역 대기 중';

    if (recA || recB) {
      const lang = recA ? langA : langB;
      setStatusPill('A', `${lang.nameKo} 연속 입력 중 (다시 눌러 끄기)`, 'is-listening');
    } else if (recSub) {
      setStatusPill('SUB', 'LIVE 통역 중', 'is-listening');
    } else {
      setStatusPill('A', '대기 중');
      setStatusPill('SUB', '대기 중');
    }
  }

  function setStatusPill(side, text, cls = '') {
    const pill = side === 'SUB' ? dom.subStatusPill : dom.convStatusPill;
    pill.textContent = text;
    pill.className = `status-pill ${cls}`.trim();
  }

  function renderHistory() {
    // Conversation feed
    dom.chatFeed.querySelectorAll('.chat-bubble').forEach((el) => el.remove());
    const convItems = history.filter((h) => h.mode === 'conversation');
    dom.chatEmptyState.hidden = convItems.length > 0;
    convItems.forEach((item) => appendChatBubble(item, false));
    if (convItems.length > 0) {
      updateFaceSplitCards(convItems[convItems.length - 1]);
      scrollToBottom(dom.chatFeed);
    }

    // Subtitle log
    dom.subtitleLog.innerHTML = '';
    const subItems = history.filter((h) => h.mode === 'subtitle');
    subItems.forEach((item) => appendSubtitleLogItem(item, false));
    if (subItems.length > 0) {
      const latest = subItems[subItems.length - 1];
      dom.subtitleCurrentSource.textContent = latest.source;
      dom.subtitleCurrentTarget.textContent = latest.target;
    }
  }

  function appendChatBubble(entry, shouldScroll = true) {
    dom.chatEmptyState.hidden = true;
    const el = document.createElement('article');
    el.className = `chat-bubble ${entry.side === 'B' ? 'side-b' : 'side-a'}`;

    const timeStr = formatClock(entry.timestamp);
    const engineTag = entry.engine === 'gemini' ? 'Gemini AI' : '무료';

    el.innerHTML = `
      <div class="bubble-meta">
        <span>${escapeHtml(entry.fromName)} → ${escapeHtml(entry.toName)} · ${engineTag}</span>
        <span>${timeStr}</span>
      </div>
      <p class="bubble-source">${escapeHtml(entry.source)}</p>
      <p class="bubble-target">${escapeHtml(entry.target)}</p>
      <div class="bubble-actions">
        <button type="button" class="mini-action-btn" data-action="speak">🔊 다시 듣기</button>
        <button type="button" class="mini-action-btn" data-action="copy">📋 복사</button>
      </div>
    `;

    el.querySelector('[data-action="speak"]').addEventListener('click', () => {
      speakText(entry.target, entry.toCode, {
        resumeSide: runtime.isListening ? runtime.listeningSide : null
      });
    });
    el.querySelector('[data-action="copy"]').addEventListener('click', async () => {
      try {
        await navigator.clipboard.writeText(entry.target);
        showToast('번역문을 복사했습니다.');
      } catch (_) {}
    });

    dom.chatFeed.appendChild(el);
    if (shouldScroll) scrollToBottom(dom.chatFeed);
  }

  function updateFaceSplitCards(entry) {
    if (entry.side === 'A') {
      // Speaker A spoke -> Partner B reads big translation on top half
      dom.splitPrimaryB.textContent = entry.target;
      dom.splitSecondaryB.textContent = entry.source;
      dom.splitPrimaryA.textContent = entry.source;
      dom.splitSecondaryA.textContent = entry.target;
      runtime.lastResultId.B = entry.id;
    } else {
      // Speaker B spoke -> User A reads big translation on bottom half
      dom.splitPrimaryA.textContent = entry.target;
      dom.splitSecondaryA.textContent = entry.source;
      dom.splitPrimaryB.textContent = entry.source;
      dom.splitSecondaryB.textContent = entry.target;
      runtime.lastResultId.A = entry.id;
    }
  }

  function appendSubtitleLogItem(entry, prepend = true) {
    const el = document.createElement('div');
    el.className = 'sub-log-item';
    const timeStr = formatClock(entry.timestamp);
    const engineTag = entry.engine === 'gemini' ? 'Gemini AI' : '무료';

    el.innerHTML = `
      <div class="sub-log-top">
        <span>${timeStr} · ${engineTag}</span>
        <button type="button" class="mini-action-btn" data-action="speak">🔊</button>
      </div>
      <p class="sub-log-source">${escapeHtml(entry.source)}</p>
      <p class="sub-log-target">${escapeHtml(entry.target)}</p>
    `;

    el.querySelector('[data-action="speak"]').addEventListener('click', () => {
      speakText(entry.target, entry.toCode, {
        resumeSide: runtime.isListening ? runtime.listeningSide : null
      });
    });

    if (prepend) {
      dom.subtitleLog.prepend(el);
    } else {
      dom.subtitleLog.prepend(el); // Keep newest right beneath live card
    }
  }

  // =========================================================================
  // Export (TXT & SRT)
  // =========================================================================
  function openExportDialog() {
    if (runtime.activeMode === 'text') {
      const src = dom.textSourceArea.value.trim();
      const dst = runtime.lastTextResult;
      const fromLang = translator.getLangByCode(settings.langA);
      const toLang = translator.getLangByCode(settings.langB);
      if (src && dst) {
        dom.exportSummaryText.textContent = '[텍스트 번역] 현재 번역 중인 원문과 번역문입니다.';
        dom.exportPreview.value = `(${fromLang.nameKo} → ${toLang.nameKo})\n원문:\n${src}\n\n번역:\n${dst}`;
      } else {
        dom.exportSummaryText.textContent = '[텍스트 번역] 내보낼 번역 내용이 없습니다.';
        dom.exportPreview.value = '';
      }
      dom.exportDialog.showModal();
      return;
    }

    const items = history.filter((h) => h.mode === runtime.activeMode);
    const modeLabel = runtime.activeMode === 'conversation' ? '1:1 대화' : '실시간 자막';
    dom.exportSummaryText.textContent =
      items.length > 0
        ? `[${modeLabel}] 총 ${items.length}개의 통역 문장이 기록되어 있습니다.`
        : `[${modeLabel}] 아직 저장된 통역 문장이 없습니다.`;

    dom.exportPreview.value = buildTxtContent(items);
    dom.exportDialog.showModal();
  }

  function buildTxtContent(items) {
    return items
      .map(
        (it) =>
          `[${formatClock(it.timestamp)}] (${it.fromName} → ${it.toName})\n원문: ${it.source}\n통역: ${it.target}`
      )
      .join('\n\n');
  }

  function buildSrtContent(items) {
    if (!items.length) return '';
    const baseTime = items[0].timestamp;
    return items
      .map((it, idx) => {
        const startMs = Math.max(0, it.timestamp - baseTime);
        const endMs = startMs + (it.durationMs || 3000);
        return `${idx + 1}\n${formatSrtTime(startMs)} --> ${formatSrtTime(endMs)}\n${it.target}\n${it.source}`;
      })
      .join('\n\n');
  }

  function downloadExport(ext) {
    if (runtime.activeMode === 'text') {
      const content = dom.exportPreview.value;
      if (!content) {
        showToast('내보낼 번역 내용이 없습니다.');
        return;
      }
      const blob = new Blob(['\uFEFF' + content], { type: 'text/plain;charset=utf-8' });
      const url = URL.createObjectURL(blob);
      const a = document.createElement('a');
      a.href = url;
      a.download = `interpreter_text_${new Date().toISOString().slice(0, 10)}.txt`;
      a.click();
      URL.revokeObjectURL(url);
      showToast('TXT 파일을 다운로드했습니다.');
      return;
    }

    const items = history.filter((h) => h.mode === runtime.activeMode);
    if (!items.length) {
      showToast('내보낼 통역 기록이 없습니다.');
      return;
    }
    const content = ext === 'srt' ? buildSrtContent(items) : buildTxtContent(items);
    const blob = new Blob(['\uFEFF' + content], { type: 'text/plain;charset=utf-8' });
    const url = URL.createObjectURL(blob);
    const a = document.createElement('a');
    const dateTag = new Date().toISOString().slice(0, 10);
    a.href = url;
    a.download = `interpreter_${runtime.activeMode}_${dateTag}.${ext}`;
    a.click();
    URL.revokeObjectURL(url);
    showToast(`${ext.toUpperCase()} 파일을 다운로드했습니다.`);
  }

  // =========================================================================
  // Utilities
  // =========================================================================
  function scrollToBottom(el) {
    requestAnimationFrame(() => {
      el.scrollTop = el.scrollHeight;
    });
  }

  function formatClock(ts) {
    const d = new Date(ts);
    return d.toLocaleTimeString('ko-KR', { hour: '2-digit', minute: '2-digit', second: '2-digit' });
  }

  function formatSrtTime(ms) {
    const totalSec = Math.floor(ms / 1000);
    const h = String(Math.floor(totalSec / 3600)).padStart(2, '0');
    const m = String(Math.floor((totalSec % 3600) / 60)).padStart(2, '0');
    const s = String(totalSec % 60).padStart(2, '0');
    const milli = String(ms % 1000).padStart(3, '0');
    return `${h}:${m}:${s},${milli}`;
  }

  function escapeHtml(str) {
    return String(str)
      .replace(/&/g, '&amp;')
      .replace(/</g, '&lt;')
      .replace(/>/g, '&gt;')
      .replace(/"/g, '&quot;')
      .replace(/'/g, '&#39;');
  }

  function showToast(msg) {
    const t = document.createElement('div');
    t.className = 'toast';
    t.textContent = msg;
    dom.toastContainer.appendChild(t);
    setTimeout(() => {
      t.style.opacity = '0';
      t.style.transition = 'opacity 0.25s';
      setTimeout(() => t.remove(), 260);
    }, 2800);
  }

  init();
})();
