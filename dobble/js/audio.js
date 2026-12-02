/**
 * 와우리말 영어 도블 (English Dobble) - 효과음(Web Audio) & 영어 원어민 발음(TTS) 엔진
 */
(function (global) {
    'use strict';

    class DobbleAudioEngine {
        constructor() {
            this.ctx = null;
            this.ttsEnabled = localStorage.getItem('dobble_tts_enabled') !== 'false';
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
                localStorage.setItem('dobble_tts_enabled', String(this.ttsEnabled));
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
                    osc.frequency.setValueAtTime(580, now);
                    osc.frequency.exponentialRampToValueAtTime(840, now + 0.05);
                    gain.gain.setValueAtTime(0.08, now);
                    gain.gain.exponentialRampToValueAtTime(0.001, now + 0.06);
                    osc.connect(gain);
                    gain.connect(ctx.destination);
                    osc.start(now);
                    osc.stop(now + 0.06);
                } else if (type === 'match') {
                    // 경쾌한 3화음 정답 팡파르
                    const notes = [523.25, 659.25, 783.99, 1046.5];
                    notes.forEach((freq, i) => {
                        const osc = ctx.createOscillator();
                        const gain = ctx.createGain();
                        osc.type = 'triangle';
                        osc.frequency.setValueAtTime(freq, now + i * 0.045);
                        gain.gain.setValueAtTime(0.11, now + i * 0.045);
                        gain.gain.exponentialRampToValueAtTime(0.001, now + i * 0.045 + 0.18);
                        osc.connect(gain);
                        gain.connect(ctx.destination);
                        osc.start(now + i * 0.045);
                        osc.stop(now + i * 0.045 + 0.19);
                    });
                } else if (type === 'opponent_score') {
                    // 상대방(또는 AI)이 먼저 가져갔을 때 살짝 긴장감 있는 알림음
                    const osc = ctx.createOscillator();
                    const gain = ctx.createGain();
                    osc.type = 'sine';
                    osc.frequency.setValueAtTime(440, now);
                    osc.frequency.exponentialRampToValueAtTime(310, now + 0.16);
                    gain.gain.setValueAtTime(0.09, now);
                    gain.gain.exponentialRampToValueAtTime(0.001, now + 0.17);
                    osc.connect(gain);
                    gain.connect(ctx.destination);
                    osc.start(now);
                    osc.stop(now + 0.18);
                } else if (type === 'wrong') {
                    const osc = ctx.createOscillator();
                    const gain = ctx.createGain();
                    osc.type = 'sawtooth';
                    osc.frequency.setValueAtTime(195, now);
                    osc.frequency.linearRampToValueAtTime(115, now + 0.22);
                    gain.gain.setValueAtTime(0.1, now);
                    gain.gain.exponentialRampToValueAtTime(0.001, now + 0.23);
                    osc.connect(gain);
                    gain.connect(ctx.destination);
                    osc.start(now);
                    osc.stop(now + 0.24);
                } else if (type === 'countdown') {
                    const osc = ctx.createOscillator();
                    const gain = ctx.createGain();
                    osc.type = 'sine';
                    osc.frequency.setValueAtTime(660, now);
                    gain.gain.setValueAtTime(0.1, now);
                    gain.gain.exponentialRampToValueAtTime(0.001, now + 0.14);
                    osc.connect(gain);
                    gain.connect(ctx.destination);
                    osc.start(now);
                    osc.stop(now + 0.15);
                } else if (type === 'go') {
                    const osc = ctx.createOscillator();
                    const gain = ctx.createGain();
                    osc.type = 'triangle';
                    osc.frequency.setValueAtTime(880, now);
                    osc.frequency.exponentialRampToValueAtTime(1320, now + 0.18);
                    gain.gain.setValueAtTime(0.13, now);
                    gain.gain.exponentialRampToValueAtTime(0.001, now + 0.28);
                    osc.connect(gain);
                    gain.connect(ctx.destination);
                    osc.start(now);
                    osc.stop(now + 0.29);
                } else if (type === 'victory') {
                    const melody = [
                        { f: 523.25, t: 0, d: 0.12 },
                        { f: 659.25, t: 0.11, d: 0.12 },
                        { f: 783.99, t: 0.22, d: 0.12 },
                        { f: 1046.5, t: 0.34, d: 0.38 },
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
                }
            } catch (e) {}
        }

        speakEnglish(word) {
            if (!word || this.isMuted() || !this.ttsEnabled) return;
            if (typeof global.speechSynthesis === 'undefined') return;
            try {
                global.speechSynthesis.cancel();
                const utter = new SpeechSynthesisUtterance(String(word));
                utter.lang = 'en-US';
                utter.rate = 0.95;
                utter.pitch = 1.05;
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

    global.DobbleAudio = new DobbleAudioEngine();
})(typeof window !== 'undefined' ? window : globalThis);
