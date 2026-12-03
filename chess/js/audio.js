/**
 * 와우리말 영어 체스 (English Chess) - 효과음(Web Audio) & 영어 원어민 발음(TTS) 엔진
 */
(function (global) {
    'use strict';

    class ChessAudioEngine {
        constructor() {
            this.ctx = null;
            this.ttsEnabled = localStorage.getItem('chess_tts_enabled') !== 'false';
        }

        isMuted() {
            if (global.WaurimalAudio && typeof global.WaurimalAudio.muted === 'boolean') {
                return global.WaurimalAudio.muted;
            }
            return localStorage.getItem('waurimal_muted') === 'true';
        }

        toggleTTS() {
            this.ttsEnabled = !this.ttsEnabled;
            try {
                localStorage.setItem('chess_tts_enabled', String(this.ttsEnabled));
            } catch (e) {}
            return this.ttsEnabled;
        }

        ensureContext() {
            if (!this.ctx && (global.AudioContext || global.webkitAudioContext)) {
                this.ctx = new (global.AudioContext || global.webkitAudioContext)();
            }
            if (this.ctx && this.ctx.state === 'suspended') {
                this.ctx.resume().catch(() => {});
            }
            return this.ctx;
        }

        play(type) {
            if (this.isMuted()) return;
            try {
                const ctx = this.ensureContext();
                if (!ctx) return;
                const now = ctx.currentTime;

                if (type === 'click' || type === 'select') {
                    const osc = ctx.createOscillator();
                    const gain = ctx.createGain();
                    osc.type = 'sine';
                    osc.frequency.setValueAtTime(type === 'select' ? 520 : 600, now);
                    osc.frequency.exponentialRampToValueAtTime(760, now + 0.045);
                    gain.gain.setValueAtTime(0.07, now);
                    gain.gain.exponentialRampToValueAtTime(0.001, now + 0.055);
                    osc.connect(gain);
                    gain.connect(ctx.destination);
                    osc.start(now);
                    osc.stop(now + 0.06);
                } else if (type === 'move') {
                    // 나무 체스말 놓는 묵직한 소리
                    const osc = ctx.createOscillator();
                    const gain = ctx.createGain();
                    osc.type = 'triangle';
                    osc.frequency.setValueAtTime(240, now);
                    osc.frequency.exponentialRampToValueAtTime(95, now + 0.08);
                    gain.gain.setValueAtTime(0.16, now);
                    gain.gain.exponentialRampToValueAtTime(0.001, now + 0.09);
                    osc.connect(gain);
                    gain.connect(ctx.destination);
                    osc.start(now);
                    osc.stop(now + 0.095);
                } else if (type === 'castle') {
                    [0, 0.095].forEach(offset => {
                        const osc = ctx.createOscillator();
                        const gain = ctx.createGain();
                        osc.type = 'triangle';
                        osc.frequency.setValueAtTime(260, now + offset);
                        osc.frequency.exponentialRampToValueAtTime(100, now + offset + 0.07);
                        gain.gain.setValueAtTime(0.15, now + offset);
                        gain.gain.exponentialRampToValueAtTime(0.001, now + offset + 0.08);
                        osc.connect(gain);
                        gain.connect(ctx.destination);
                        osc.start(now + offset);
                        osc.stop(now + offset + 0.085);
                    });
                } else if (type === 'capture' || type === 'correct') {
                    const notes = [523.25, 659.25, 783.99, 1046.5];
                    notes.forEach((freq, i) => {
                        const osc = ctx.createOscillator();
                        const gain = ctx.createGain();
                        osc.type = 'triangle';
                        osc.frequency.setValueAtTime(freq, now + i * 0.045);
                        gain.gain.setValueAtTime(0.11, now + i * 0.045);
                        gain.gain.exponentialRampToValueAtTime(0.001, now + i * 0.045 + 0.17);
                        osc.connect(gain);
                        gain.connect(ctx.destination);
                        osc.start(now + i * 0.045);
                        osc.stop(now + i * 0.045 + 0.18);
                    });
                } else if (type === 'quiz_open') {
                    const notes = [587.33, 880];
                    notes.forEach((freq, i) => {
                        const osc = ctx.createOscillator();
                        const gain = ctx.createGain();
                        osc.type = 'sine';
                        osc.frequency.setValueAtTime(freq, now + i * 0.07);
                        gain.gain.setValueAtTime(0.09, now + i * 0.07);
                        gain.gain.exponentialRampToValueAtTime(0.001, now + i * 0.07 + 0.14);
                        osc.connect(gain);
                        gain.connect(ctx.destination);
                        osc.start(now + i * 0.07);
                        osc.stop(now + i * 0.07 + 0.15);
                    });
                } else if (type === 'blocked' || type === 'wrong') {
                    // 방패로 잡기가 막히는 묵직한 오답음
                    const osc = ctx.createOscillator();
                    const gain = ctx.createGain();
                    osc.type = 'sawtooth';
                    osc.frequency.setValueAtTime(210, now);
                    osc.frequency.linearRampToValueAtTime(115, now + 0.24);
                    gain.gain.setValueAtTime(0.1, now);
                    gain.gain.exponentialRampToValueAtTime(0.001, now + 0.25);
                    osc.connect(gain);
                    gain.connect(ctx.destination);
                    osc.start(now);
                    osc.stop(now + 0.26);
                } else if (type === 'check') {
                    [740, 587.33].forEach((freq, i) => {
                        const osc = ctx.createOscillator();
                        const gain = ctx.createGain();
                        osc.type = 'square';
                        osc.frequency.setValueAtTime(freq, now + i * 0.11);
                        gain.gain.setValueAtTime(0.07, now + i * 0.11);
                        gain.gain.exponentialRampToValueAtTime(0.001, now + i * 0.11 + 0.16);
                        osc.connect(gain);
                        gain.connect(ctx.destination);
                        osc.start(now + i * 0.11);
                        osc.stop(now + i * 0.11 + 0.17);
                    });
                } else if (type === 'victory') {
                    const melody = [
                        { f: 523.25, t: 0, d: 0.12 },
                        { f: 659.25, t: 0.11, d: 0.12 },
                        { f: 783.99, t: 0.22, d: 0.12 },
                        { f: 1046.5, t: 0.34, d: 0.36 },
                        { f: 783.99, t: 0.52, d: 0.12 },
                        { f: 1046.5, t: 0.65, d: 0.45 }
                    ];
                    melody.forEach(n => {
                        const osc = ctx.createOscillator();
                        const gain = ctx.createGain();
                        osc.type = 'triangle';
                        osc.frequency.setValueAtTime(n.f, now + n.t);
                        gain.gain.setValueAtTime(0.11, now + n.t);
                        gain.gain.exponentialRampToValueAtTime(0.001, now + n.t + n.d);
                        osc.connect(gain);
                        gain.connect(ctx.destination);
                        osc.start(now + n.t);
                        osc.stop(now + n.t + n.d + 0.02);
                    });
                } else if (type === 'draw') {
                    [440, 392, 349.23].forEach((freq, i) => {
                        const osc = ctx.createOscillator();
                        const gain = ctx.createGain();
                        osc.type = 'sine';
                        osc.frequency.setValueAtTime(freq, now + i * 0.13);
                        gain.gain.setValueAtTime(0.09, now + i * 0.13);
                        gain.gain.exponentialRampToValueAtTime(0.001, now + i * 0.13 + 0.18);
                        osc.connect(gain);
                        gain.connect(ctx.destination);
                        osc.start(now + i * 0.13);
                        osc.stop(now + i * 0.13 + 0.19);
                    });
                }
            } catch (e) {}
        }

        speakEnglish(text, force = false) {
            if (!text || this.isMuted()) return;
            if (!force && !this.ttsEnabled) return;
            if (typeof global.speechSynthesis === 'undefined') return;
            try {
                global.speechSynthesis.cancel();
                const utter = new SpeechSynthesisUtterance(String(text));
                utter.lang = 'en-US';
                utter.rate = 0.94;
                utter.pitch = 1.03;
                const voices = global.speechSynthesis.getVoices();
                if (voices && voices.length) {
                    const preferred = voices.find(v => /en[-_]US/i.test(v.lang) && /Google|Samantha|Microsoft/i.test(v.name))
                        || voices.find(v => /en[-_]US/i.test(v.lang))
                        || voices.find(v => /^en/i.test(v.lang));
                    if (preferred) utter.voice = preferred;
                }
                global.speechSynthesis.speak(utter);
            } catch (e) {}
        }
    }

    global.ChessAudio = new ChessAudioEngine();
})(typeof window !== 'undefined' ? window : globalThis);
