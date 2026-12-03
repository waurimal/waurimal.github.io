/**
 * 와우리말 영어 체스 (English Chess) - 교과서 연동 영어 잡기 퀴즈 출제 엔진
 * 2026 Eui Elementary School - Waurimal Project
 *
 * 특징:
 * - WaurimalCurriculum(초등 3~6학년 48개 단원 교과서 어휘·문장) 직접 연동
 * - 교사 맞춤 단어장(localStorage) 지원
 * - 3가지 출제 유형: 영단어→한글 뜻 / 한글 뜻→영단어 / 종합 믹스(단어+문장)
 * - 중복 없는 4지선다 보기 보장 & 한 경기 내 출제 문제 순환 관리
 */
(function (global) {
    'use strict';

    const CUSTOM_WORDS_KEY = 'waurimal_chess_custom_words_v1';

    // 교과서 모듈 미로드 시 안전 폴백 기본 어휘
    const FALLBACK_WORDS = [
        { en: 'apple', kr: '사과', grade: 3 },
        { en: 'book', kr: '책', grade: 3 },
        { en: 'school', kr: '학교', grade: 3 },
        { en: 'friend', kr: '친구', grade: 3 },
        { en: 'happy', kr: '행복한', grade: 3 },
        { en: 'water', kr: '물', grade: 3 },
        { en: 'family', kr: '가족', grade: 3 },
        { en: 'teacher', kr: '선생님', grade: 3 },
        { en: 'morning', kr: '아침', grade: 4 },
        { en: 'weather', kr: '날씨', grade: 4 },
        { en: 'library', kr: '도서관', grade: 4 },
        { en: 'science', kr: '과학', grade: 5 },
        { en: 'vacation', kr: '방학', grade: 5 },
        { en: 'future', kr: '미래', grade: 6 },
        { en: 'protect', kr: '보호하다', grade: 6 },
        { en: 'adventure', kr: '모험', grade: 6 },
        { en: 'victory', kr: '승리', grade: 6 },
        { en: 'knight', kr: '기사', grade: 5 },
        { en: 'queen', kr: '여왕', grade: 4 },
        { en: 'king', kr: '왕', grade: 4 }
    ];

    function shuffle(arr) {
        const copy = arr.slice();
        for (let i = copy.length - 1; i > 0; i--) {
            const j = Math.floor(Math.random() * (i + 1));
            const t = copy[i];
            copy[i] = copy[j];
            copy[j] = t;
        }
        return copy;
    }

    function cleanMeaning(kr) {
        const raw = String(kr || '').trim();
        if (!raw) return '';
        // 너무 길면 앞 2개 뜻까지만 깔끔하게 정리
        const parts = raw.split(',').map(s => s.trim()).filter(Boolean);
        return parts.slice(0, 2).join(', ');
    }

    function getCustomWords() {
        try {
            const raw = localStorage.getItem(CUSTOM_WORDS_KEY);
            if (!raw) return [];
            const parsed = JSON.parse(raw);
            if (Array.isArray(parsed)) {
                return parsed.filter(w => w && w.en && w.kr);
            }
        } catch (e) {}
        return [];
    }

    function saveCustomWords(list) {
        try {
            localStorage.setItem(CUSTOM_WORDS_KEY, JSON.stringify(list || []));
            return true;
        } catch (e) {
            return false;
        }
    }

    class ChessQuizEngine {
        constructor() {
            this.usedKeys = new Set();
        }

        resetSession() {
            this.usedKeys.clear();
        }

        collectPools(grade = 'all') {
            const gradeStr = String(grade || 'all');
            let words = [];
            let sentences = [];

            if (gradeStr === 'custom') {
                const custom = getCustomWords();
                words = words.concat(custom.map(w => ({
                    en: String(w.en).trim(),
                    kr: cleanMeaning(w.kr),
                    source: '교사 맞춤 단어장'
                })));
            }

            if (global.WaurimalCurriculum) {
                let lessons = [];
                if (gradeStr === 'all' || gradeStr === 'custom') {
                    lessons = global.WaurimalCurriculum.lessons || [];
                } else {
                    const gNum = Number(gradeStr);
                    if (typeof global.WaurimalCurriculum.getLessonsByGrade === 'function') {
                        lessons = global.WaurimalCurriculum.getLessonsByGrade(gNum) || [];
                    } else {
                        lessons = (global.WaurimalCurriculum.lessons || []).filter(l => Number(l.grade) === gNum);
                    }
                }

                const currWords = [];
                const currSentences = [];
                lessons.forEach(lesson => {
                    if (!lesson) return;
                    const label = `${lesson.grade}학년 교과서`;
                    if (Array.isArray(lesson.words)) {
                        lesson.words.forEach(w => {
                            if (w && w.en && w.kr) {
                                currWords.push({
                                    en: String(w.en).trim(),
                                    kr: cleanMeaning(w.kr),
                                    source: label
                                });
                            }
                        });
                    }
                    if (Array.isArray(lesson.sentences)) {
                        lesson.sentences.forEach(s => {
                            if (s && s.en && s.kr) {
                                currSentences.push({
                                    en: String(s.en).trim(),
                                    kr: String(s.kr).trim(),
                                    source: label
                                });
                            }
                        });
                    }
                });

                // custom 모드에서는 맞춤 단어가 최소 4개 이상이면 맞춤 단어만 우선 출제, 부족할 때만 교과서 보충
                if (gradeStr !== 'custom' || words.length < 4) {
                    words = words.concat(shuffle(currWords));
                }
                sentences = sentences.concat(shuffle(currSentences));
            }

            if (words.length < 4) {
                words = words.concat(FALLBACK_WORDS.map(w => ({
                    en: w.en,
                    kr: w.kr,
                    source: '초등 필수 영단어'
                })));
            }

            // 중복 제거 (대소문자 무시)
            const seenEn = new Set();
            const uniqueWords = [];
            words.forEach(w => {
                const key = w.en.toLowerCase();
                if (!key || !w.kr || seenEn.has(key)) return;
                seenEn.add(key);
                uniqueWords.push(w);
            });

            const seenSent = new Set();
            const uniqueSentences = [];
            sentences.forEach(s => {
                const key = s.en.toLowerCase();
                if (!key || !s.kr || seenSent.has(key)) return;
                seenSent.add(key);
                uniqueSentences.push(s);
            });

            return { words: uniqueWords, sentences: uniqueSentences };
        }

        generateQuestion(options = {}) {
            const grade = options.grade || 'all';
            const quizMode = options.quizMode || 'en_to_kr'; // 'en_to_kr' | 'kr_to_en' | 'mixed'
            const { words, sentences } = this.collectPools(grade);

            let effectiveType = quizMode;
            if (quizMode === 'mixed') {
                const roll = Math.random();
                if (roll < 0.42) effectiveType = 'en_to_kr';
                else if (roll < 0.78) effectiveType = 'kr_to_en';
                else if (sentences.length >= 4) effectiveType = 'sentence_en_to_kr';
                else effectiveType = 'en_to_kr';
            }

            // 문장 해석 문제
            if (effectiveType === 'sentence_en_to_kr' && sentences.length >= 4) {
                let candidates = sentences.filter(s => !this.usedKeys.has('s:' + s.en.toLowerCase()));
                if (candidates.length === 0) {
                    candidates = sentences;
                }
                const target = candidates[Math.floor(Math.random() * candidates.length)];
                this.usedKeys.add('s:' + target.en.toLowerCase());

                const distractors = [];
                const usedKr = new Set([target.kr.replace(/\s+/g, '')]);
                for (const item of shuffle(sentences)) {
                    const norm = item.kr.replace(/\s+/g, '');
                    if (usedKr.has(norm)) continue;
                    usedKr.add(norm);
                    distractors.push(item.kr);
                    if (distractors.length >= 3) break;
                }

                const choices = shuffle([target.kr, ...distractors]);
                return {
                    type: 'sentence_en_to_kr',
                    badge: '💬 교과서 문장 해석',
                    instruction: '다음 영어 문장의 알맞은 뜻을 고르세요!',
                    prompt: target.en,
                    speakText: target.en,
                    autoSpeak: true,
                    answer: target.kr,
                    en: target.en,
                    kr: target.kr,
                    source: target.source || '초등 영어 교과서',
                    choices
                };
            }

            // 단어 문제 (en_to_kr 또는 kr_to_en)
            let candidates = words.filter(w => !this.usedKeys.has('w:' + w.en.toLowerCase()));
            if (candidates.length === 0) {
                this.usedKeys.clear();
                candidates = words;
            }
            const target = candidates[Math.floor(Math.random() * candidates.length)];
            this.usedKeys.add('w:' + target.en.toLowerCase());

            if (effectiveType === 'kr_to_en') {
                const distractors = [];
                const usedEn = new Set([target.en.toLowerCase()]);
                const usedKr = new Set([target.kr.replace(/\s+/g, '')]);
                for (const item of shuffle(words)) {
                    const enKey = item.en.toLowerCase();
                    const krKey = item.kr.replace(/\s+/g, '');
                    if (usedEn.has(enKey) || usedKr.has(krKey)) continue;
                    usedEn.add(enKey);
                    usedKr.add(krKey);
                    distractors.push(item.en);
                    if (distractors.length >= 3) break;
                }
                const choices = shuffle([target.en, ...distractors]);
                return {
                    type: 'kr_to_en',
                    badge: '🔤 한글 뜻 → 영단어',
                    instruction: '다음 뜻에 알맞은 영어 단어를 고르세요!',
                    prompt: target.kr,
                    speakText: target.en,
                    autoSpeak: false,
                    answer: target.en,
                    en: target.en,
                    kr: target.kr,
                    source: target.source || '초등 영어 교과서',
                    choices
                };
            }

            // 기본: en_to_kr (영단어 → 한글 뜻)
            const distractors = [];
            const usedKr = new Set([target.kr.replace(/\s+/g, '')]);
            for (const item of shuffle(words)) {
                const krKey = item.kr.replace(/\s+/g, '');
                if (usedKr.has(krKey)) continue;
                usedKr.add(krKey);
                distractors.push(item.kr);
                if (distractors.length >= 3) break;
            }
            const choices = shuffle([target.kr, ...distractors]);
            return {
                type: 'en_to_kr',
                badge: '📖 영단어 → 한글 뜻',
                instruction: '다음 영어 단어의 알맞은 뜻을 고르세요!',
                prompt: target.en,
                speakText: target.en,
                autoSpeak: true,
                answer: target.kr,
                en: target.en,
                kr: target.kr,
                source: target.source || '초등 영어 교과서',
                choices
            };
        }

        getCustomWords() {
            return getCustomWords();
        }

        saveCustomWords(list) {
            return saveCustomWords(list);
        }
    }

    global.ChessQuiz = new ChessQuizEngine();
})(typeof window !== 'undefined' ? window : globalThis);
