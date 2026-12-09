/**
 * 와우리말 영어 방탈출 - 효과음(Web Audio API) & 영어 원어민 발음(TTS) 엔진
 */
(function (global) {
    'use strict';

    class EscapeAudioEngine {
        constructor() {
            this.ctx = null;
            this.ttsEnabled = localStorage.getItem('escape_tts_enabled') !== 'false';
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
                localStorage.setItem('escape_tts_enabled', String(this.ttsEnabled));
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

                if (type === 'click') {
                    const osc = ctx.createOscillator();
                    const gain = ctx.createGain();
                    osc.type = 'sine';
                    osc.frequency.setValueAtTime(560, now);
                    osc.frequency.exponentialRampToValueAtTime(820, now + 0.045);
                    gain.gain.setValueAtTime(0.07, now);
                    gain.gain.exponentialRampToValueAtTime(0.001, now + 0.055);
                    osc.connect(gain);
                    gain.connect(ctx.destination);
                    osc.start(now);
                    osc.stop(now + 0.06);
                } else if (type === 'step') {
                    const osc = ctx.createOscillator();
                    const gain = ctx.createGain();
                    osc.type = 'triangle';
                    osc.frequency.setValueAtTime(360, now);
                    osc.frequency.exponentialRampToValueAtTime(480, now + 0.05);
                    gain.gain.setValueAtTime(0.08, now);
                    gain.gain.exponentialRampToValueAtTime(0.001, now + 0.06);
                    osc.connect(gain);
                    gain.connect(ctx.destination);
                    osc.start(now);
                    osc.stop(now + 0.065);
                } else if (type === 'unlock') {
                    const notes = [523.25, 659.25, 783.99, 1046.5];
                    notes.forEach((freq, i) => {
                        const osc = ctx.createOscillator();
                        const gain = ctx.createGain();
                        osc.type = 'triangle';
                        osc.frequency.setValueAtTime(freq, now + i * 0.055);
                        gain.gain.setValueAtTime(0.11, now + i * 0.055);
                        gain.gain.exponentialRampToValueAtTime(0.001, now + i * 0.055 + 0.22);
                        osc.connect(gain);
                        gain.connect(ctx.destination);
                        osc.start(now + i * 0.055);
                        osc.stop(now + i * 0.055 + 0.24);
                    });
                } else if (type === 'hint') {
                    const notes = [659.25, 880];
                    notes.forEach((freq, i) => {
                        const osc = ctx.createOscillator();
                        const gain = ctx.createGain();
                        osc.type = 'sine';
                        osc.frequency.setValueAtTime(freq, now + i * 0.09);
                        gain.gain.setValueAtTime(0.09, now + i * 0.09);
                        gain.gain.exponentialRampToValueAtTime(0.001, now + i * 0.09 + 0.24);
                        osc.connect(gain);
                        gain.connect(ctx.destination);
                        osc.start(now + i * 0.09);
                        osc.stop(now + i * 0.09 + 0.25);
                    });
                } else if (type === 'wrong') {
                    const osc = ctx.createOscillator();
                    const gain = ctx.createGain();
                    osc.type = 'sawtooth';
                    osc.frequency.setValueAtTime(190, now);
                    osc.frequency.linearRampToValueAtTime(115, now + 0.22);
                    gain.gain.setValueAtTime(0.09, now);
                    gain.gain.exponentialRampToValueAtTime(0.001, now + 0.24);
                    osc.connect(gain);
                    gain.connect(ctx.destination);
                    osc.start(now);
                    osc.stop(now + 0.25);
                } else if (type === 'escape') {
                    const melody = [
                        { f: 523.25, t: 0.00, d: 0.13 },
                        { f: 659.25, t: 0.12, d: 0.13 },
                        { f: 783.99, t: 0.24, d: 0.13 },
                        { f: 1046.5, t: 0.36, d: 0.25 },
                        { f: 880.00, t: 0.54, d: 0.12 },
                        { f: 1046.5, t: 0.67, d: 0.50 }
                    ];
                    melody.forEach((n) => {
                        const osc = ctx.createOscillator();
                        const gain = ctx.createGain();
                        osc.type = 'triangle';
                        osc.frequency.setValueAtTime(n.f, now + n.t);
                        gain.gain.setValueAtTime(0.12, now + n.t);
                        gain.gain.exponentialRampToValueAtTime(0.001, now + n.t + n.d);
                        osc.connect(gain);
                        gain.connect(ctx.destination);
                        osc.start(now + n.t);
                        osc.stop(now + n.t + n.d + 0.03);
                    });
                }
            } catch (e) {}
        }

        speakEnglish(text) {
            if (!text || this.isMuted() || !this.ttsEnabled) return;
            if (typeof global.speechSynthesis === 'undefined') return;
            try {
                global.speechSynthesis.cancel();
                const utter = new SpeechSynthesisUtterance(String(text));
                utter.lang = 'en-US';
                utter.rate = 0.92;
                utter.pitch = 1.02;
                const voices = global.speechSynthesis.getVoices();
                if (voices && voices.length) {
                    const preferred =
                        voices.find((v) => /en[-_]US/i.test(v.lang) && /Google|Samantha|Jenny|Microsoft/i.test(v.name)) ||
                        voices.find((v) => /en[-_]US/i.test(v.lang)) ||
                        voices.find((v) => /^en/i.test(v.lang));
                    if (preferred) utter.voice = preferred;
                }
                global.speechSynthesis.speak(utter);
            } catch (e) {}
        }
    }

    global.EscapeAudio = new EscapeAudioEngine();
})(typeof window !== 'undefined' ? window : globalThis);
