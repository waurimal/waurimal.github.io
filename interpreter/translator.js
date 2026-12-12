/**
 * Live Simultaneous Interpreter - Language Registry & Translation Engine
 * Supports Free Default Engine (Google GTX + MyMemory fallback)
 * and Optional Gemini API High-Quality Context-Aware Interpretation.
 */

const LANGUAGES = [
  { code: 'ko-KR', tl: 'ko', nameKo: '한국어', native: '한국어', prompt: '말하기', hint: '마이크를 눌러 말씀해 주세요' },
  { code: 'en-US', tl: 'en', nameKo: '영어', native: 'English', prompt: 'Speak', hint: 'Tap the microphone to speak' },
  { code: 'ja-JP', tl: 'ja', nameKo: '일본어', native: '日本語', prompt: '話す', hint: 'マイクを押して話してください' },
  { code: 'zh-CN', tl: 'zh-CN', nameKo: '중국어(간체)', native: '中文 (简体)', prompt: '说话', hint: '点击麦克风开始说话' },
  { code: 'zh-TW', tl: 'zh-TW', nameKo: '중국어(번체)', native: '中文 (繁體)', prompt: '說話', hint: '點擊麥克風開始說話' },
  { code: 'vi-VN', tl: 'vi', nameKo: '베트남어', native: 'Tiếng Việt', prompt: 'Nói', hint: 'Nhấn vào micro để nói' },
  { code: 'ru-RU', tl: 'ru', nameKo: '러시아어', native: 'Русский', prompt: 'Говорить', hint: 'Нажмите микрофон, чтобы говорить' },
  { code: 'es-ES', tl: 'es', nameKo: '스페인어', native: 'Español', prompt: 'Hablar', hint: 'Toca el micrófono para hablar' },
  { code: 'fr-FR', tl: 'fr', nameKo: '프랑스어', native: 'Français', prompt: 'Parler', hint: 'Appuyez sur le micro pour parler' },
  { code: 'de-DE', tl: 'de', nameKo: '독일어', native: 'Deutsch', prompt: 'Sprechen', hint: 'Tippen Sie auf das Mikrofon' },
  { code: 'th-TH', tl: 'th', nameKo: '태국어', native: 'ไทย', prompt: 'พูด', hint: 'แตะไมโครโฟนเพื่อพูด' },
  { code: 'id-ID', tl: 'id', nameKo: '인도네시아어', native: 'Bahasa Indonesia', prompt: 'Bicara', hint: 'Ketuk mikrofon untuk berbicara' },
  { code: 'mn-MN', tl: 'mn', nameKo: '몽골어', native: 'Монгол', prompt: 'Ярих', hint: 'Микрофон дээр дарж ярина уу' },
  { code: 'fil-PH', tl: 'tl', nameKo: '필리핀어', native: 'Filipino', prompt: 'Magsalita', hint: 'Pindutin ang mikropono upang magsalita' },
  { code: 'ar-SA', tl: 'ar', nameKo: '아랍어', native: 'العربية', prompt: 'تحدث', hint: 'اضغط على الميكروفون للتحدث' }
];

const CONTEXT_PRESETS = {
  general: 'Use natural, polite, conversational spoken language appropriate for real-time interpretation.',
  school: 'Context is a Korean school / parent-teacher consultation or classroom. Use warm, respectful, clear educational tone.',
  meeting: 'Context is a professional meeting or presentation. Use concise, accurate, courteous business tone.',
  casual: 'Context is a friendly everyday conversation. Use natural, relaxed spoken expressions.'
};

class TranslatorService {
  constructor() {
    this.cache = new Map();
    this.maxCache = 250;
  }

  getLangByCode(code) {
    return LANGUAGES.find((l) => l.code === code) || LANGUAGES[0];
  }

  _cacheGet(key) {
    if (!this.cache.has(key)) return null;
    const val = this.cache.get(key);
    this.cache.delete(key);
    this.cache.set(key, val);
    return val;
  }

  _cacheSet(key, value) {
    if (this.cache.size >= this.maxCache) {
      const oldestKey = this.cache.keys().next().value;
      this.cache.delete(oldestKey);
    }
    this.cache.set(key, value);
  }

  /**
   * Main translation entry point.
   * @returns {Promise<{text: string, usedEngine: 'free'|'gemini'|'free-fallback', error?: string}>}
   */
  async translate({
    text,
    fromLang,
    toLang,
    engine = 'free',
    apiKey = '',
    model = 'gemini-2.5-flash',
    preset = 'general',
    context = [],
    isInterim = false,
    signal
  }) {
    const cleaned = (text || '').trim();
    if (!cleaned) return { text: '', usedEngine: engine };
    if (fromLang.tl === toLang.tl) return { text: cleaned, usedEngine: engine };

    const useGemini = engine === 'gemini' && Boolean(apiKey.trim()) && !isInterim;
    const cacheKey = `${useGemini ? `gemini:${model}:${preset}` : 'free'}:${fromLang.tl}:${toLang.tl}:${cleaned}`;

    // Skip cache only when Gemini has rich conversational context on short ambiguous utterances
    if (!useGemini || cleaned.length > 18 || context.length === 0) {
      const cached = this._cacheGet(cacheKey);
      if (cached) {
        return { text: cached, usedEngine: useGemini ? 'gemini' : 'free' };
      }
    }

    if (useGemini) {
      try {
        const result = await this._translateWithGemini({
          text: cleaned,
          fromLang,
          toLang,
          apiKey: apiKey.trim(),
          model,
          preset,
          context,
          signal
        });
        this._cacheSet(cacheKey, result);
        return { text: result, usedEngine: 'gemini' };
      } catch (err) {
        if (err.name === 'AbortError') throw err;
        // Seamless fallback to free engine so live interpretation never stalls
        const fallback = await this._translateFree(cleaned, fromLang.tl, toLang.tl, signal);
        return {
          text: fallback,
          usedEngine: 'free-fallback',
          error: err.message || 'Gemini 호출 실패'
        };
      }
    }

    const translated = await this._translateFree(cleaned, fromLang.tl, toLang.tl, signal);
    this._cacheSet(cacheKey, translated);
    return { text: translated, usedEngine: 'free' };
  }

  async _translateFree(text, sl, tl, signal) {
    // 1. Primary: Google Translate public GTX endpoint
    try {
      const url = `https://translate.googleapis.com/translate_a/single?client=gtx&sl=${encodeURIComponent(sl)}&tl=${encodeURIComponent(tl)}&dt=t&q=${encodeURIComponent(text)}`;
      const res = await fetch(url, { signal });
      if (res.ok) {
        const data = await res.json();
        if (Array.isArray(data) && Array.isArray(data[0])) {
          const joined = data[0].map((seg) => (Array.isArray(seg) ? seg[0] : '')).join('').trim();
          if (joined) return joined;
        }
      }
    } catch (err) {
      if (err.name === 'AbortError') throw err;
      // Continue to fallback
    }

    // 2. Fallback: MyMemory API
    const mmSl = sl === 'zh-CN' ? 'zh-CN' : sl === 'zh-TW' ? 'zh-TW' : sl.split('-')[0];
    const mmTl = tl === 'zh-CN' ? 'zh-CN' : tl === 'zh-TW' ? 'zh-TW' : tl.split('-')[0];
    const mmUrl = `https://api.mymemory.translated.net/get?q=${encodeURIComponent(text)}&langpair=${encodeURIComponent(`${mmSl}|${mmTl}`)}`;
    const mmRes = await fetch(mmUrl, { signal });
    if (!mmRes.ok) {
      throw new Error(`무료 번역 서버 오류 (HTTP ${mmRes.status})`);
    }
    const mmData = await mmRes.json();
    const out = mmData?.responseData?.translatedText?.trim();
    if (!out) {
      throw new Error('번역 결과를 가져오지 못했습니다.');
    }
    return out;
  }

  async _translateWithGemini({ text, fromLang, toLang, apiKey, model, preset, context, signal }) {
    const toneGuide = CONTEXT_PRESETS[preset] || CONTEXT_PRESETS.general;
    const contextBlock = context.length
      ? `Recent conversation context (for continuity only, do NOT translate this block):\n${context
          .slice(-4)
          .map((c) => `- [${c.fromName} -> ${c.toName}] "${c.source}" => "${c.target}"`)
          .join('\n')}\n\n`
      : '';

    const systemInstruction = [
      `You are a professional real-time simultaneous interpreter translating spoken ${fromLang.nameKo} (${fromLang.native}) into ${toLang.nameKo} (${toLang.native}).`,
      toneGuide,
      'Rules:',
      '1. Output ONLY the final translated spoken sentence(s) in the target language.',
      '2. Do NOT add explanations, notes, romanization, or quotation marks.',
      '3. Smooth out minor speech recognition filler words or stutters naturally while preserving the exact meaning.'
    ].join('\n');

    const endpoint = `https://generativelanguage.googleapis.com/v1beta/models/${encodeURIComponent(model)}:generateContent?key=${encodeURIComponent(apiKey)}`;
    const payload = {
      systemInstruction: {
        parts: [{ text: systemInstruction }]
      },
      contents: [
        {
          role: 'user',
          parts: [
            {
              text: `${contextBlock}Translate this spoken utterance into ${toLang.native}:\n${text}`
            }
          ]
        }
      ],
      generationConfig: {
        temperature: 0.2,
        maxOutputTokens: 512
      }
    };

    const res = await fetch(endpoint, {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(payload),
      signal
    });

    if (!res.ok) {
      let detail = `HTTP ${res.status}`;
      try {
        const errJson = await res.json();
        if (errJson?.error?.message) detail = errJson.error.message;
      } catch (_) {}
      throw new Error(detail);
    }

    const data = await res.json();
    const translated = data?.candidates?.[0]?.content?.parts
      ?.map((p) => p.text || '')
      .join('')
      .trim();

    if (!translated) {
      throw new Error('Gemini 응답이 비어 있습니다.');
    }
    return translated;
  }

  async testGeminiConnection(apiKey, model) {
    const start = performance.now();
    const out = await this._translateWithGemini({
      text: '안녕하세요, 실시간 동시통역 연결 테스트입니다.',
      fromLang: LANGUAGES[0],
      toLang: LANGUAGES[1],
      apiKey: apiKey.trim(),
      model,
      preset: 'general',
      context: []
    });
    const ms = Math.round(performance.now() - start);
    return { text: out, ms };
  }
}

window.LANGUAGES = LANGUAGES;
window.TranslatorService = TranslatorService;
