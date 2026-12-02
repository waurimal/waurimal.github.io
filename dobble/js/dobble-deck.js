/**
 * 와우리말 영어 도블 (English Dobble) - 유한 사영 평면(PG(2, q)) 덱 생성 & 어휘 엔진
 * 2026 Eui Elementary School - Waurimal Project
 *
 * 수학적 보장:
 * - 임의의 두 카드를 비교해도 공통 심볼은 정확히 1개(Exact Intersection = 1) 존재합니다.
 * - n = 3 -> 카드당 4개 심볼, 총 13장 / 13심볼 (쉬움)
 * - n = 5 -> 카드당 6개 심볼, 총 31장 / 31심볼 (표준)
 * - n = 7 -> 카드당 8개 심볼, 총 57장 / 57심볼 (도전 · 오리지널 도블 규격)
 */
(function (global) {
    'use strict';

    // 시각적으로 서로 겹치지 않는 고유 이모지 + 초등 필수 영단어 72종 (그림+영단어 클래식 모드용)
    const ILLUSTRATED_WORD_BANK = [
        // 동물 & 자연
        { en: 'apple', kr: '사과', emoji: '🍎', grade: 3 },
        { en: 'banana', kr: '바나나', emoji: '🍌', grade: 3 },
        { en: 'dog', kr: '강아지', emoji: '🐶', grade: 3 },
        { en: 'cat', kr: '고양이', emoji: '🐱', grade: 3 },
        { en: 'rabbit', kr: '토끼', emoji: '🐰', grade: 3 },
        { en: 'bear', kr: '곰', emoji: '🐻', grade: 3 },
        { en: 'tiger', kr: '호랑이', emoji: '🐯', grade: 3 },
        { en: 'lion', kr: '사자', emoji: '🦁', grade: 3 },
        { en: 'monkey', kr: '원숭이', emoji: '🐵', grade: 3 },
        { en: 'elephant', kr: '코끼리', emoji: '🐘', grade: 4 },
        { en: 'frog', kr: '개구리', emoji: '🐸', grade: 3 },
        { en: 'penguin', kr: '펭귄', emoji: '🐧', grade: 4 },
        { en: 'whale', kr: '고래', emoji: '🐳', grade: 4 },
        { en: 'butterfly', kr: '나비', emoji: '🦋', grade: 4 },
        { en: 'bee', kr: '꿀벌', emoji: '🐝', grade: 3 },
        { en: 'turtle', kr: '거북이', emoji: '🐢', grade: 4 },
        { en: 'owl', kr: '부엉이', emoji: '🦉', grade: 5 },
        { en: 'fox', kr: '여우', emoji: '🦊', grade: 3 },
        { en: 'panda', kr: '판다', emoji: '🐼', grade: 3 },
        { en: 'dolphin', kr: '돌고래', emoji: '🐬', grade: 5 },
        // 음식 & 음료
        { en: 'pizza', kr: '피자', emoji: '🍕', grade: 3 },
        { en: 'cake', kr: '케이크', emoji: '🎂', grade: 3 },
        { en: 'milk', kr: '우유', emoji: '🥛', grade: 3 },
        { en: 'bread', kr: '빵', emoji: '🍞', grade: 3 },
        { en: 'hamburger', kr: '햄버거', emoji: '🍔', grade: 4 },
        { en: 'strawberry', kr: '딸기', emoji: '🍓', grade: 3 },
        { en: 'watermelon', kr: '수박', emoji: '🍉', grade: 4 },
        { en: 'grape', kr: '포도', emoji: '🍇', grade: 3 },
        { en: 'ice cream', kr: '아이스크림', emoji: '🍦', grade: 3 },
        { en: 'cookie', kr: '쿠키', emoji: '🍪', grade: 3 },
        { en: 'carrot', kr: '당근', emoji: '🥕', grade: 4 },
        { en: 'egg', kr: '달걀', emoji: '🥚', grade: 3 },
        { en: 'cheese', kr: '치즈', emoji: '🧀', grade: 4 },
        { en: 'donut', kr: '도넛', emoji: '🍩', grade: 4 },
        // 날씨 & 자연물
        { en: 'sun', kr: '태양', emoji: '☀️', grade: 3 },
        { en: 'moon', kr: '달', emoji: '🌙', grade: 3 },
        { en: 'star', kr: '별', emoji: '⭐', grade: 3 },
        { en: 'cloud', kr: '구름', emoji: '☁️', grade: 4 },
        { en: 'rainbow', kr: '무지개', emoji: '🌈', grade: 4 },
        { en: 'snowman', kr: '눈사람', emoji: '⛄', grade: 4 },
        { en: 'flower', kr: '꽃', emoji: '🌸', grade: 3 },
        { en: 'tree', kr: '나무', emoji: '🌳', grade: 3 },
        { en: 'fire', kr: '불', emoji: '🔥', grade: 5 },
        { en: 'umbrella', kr: '우산', emoji: '☂️', grade: 4 },
        // 학교 & 사물
        { en: 'book', kr: '책', emoji: '📚', grade: 3 },
        { en: 'pencil', kr: '연필', emoji: '✏️', grade: 3 },
        { en: 'clock', kr: '시계', emoji: '⏰', grade: 4 },
        { en: 'key', kr: '열쇠', emoji: '🔑', grade: 4 },
        { en: 'camera', kr: '카메라', emoji: '📷', grade: 5 },
        { en: 'gift', kr: '선물', emoji: '🎁', grade: 4 },
        { en: 'crown', kr: '왕관', emoji: '👑', grade: 5 },
        { en: 'balloon', kr: '풍선', emoji: '🎈', grade: 3 },
        { en: 'glasses', kr: '안경', emoji: '👓', grade: 4 },
        { en: 'backpack', kr: '배낭', emoji: '🎒', grade: 4 },
        { en: 'guitar', kr: '기타', emoji: '🎸', grade: 5 },
        { en: 'violin', kr: '바이올린', emoji: '🎻', grade: 6 },
        { en: 'trophy', kr: '트로피', emoji: '🏆', grade: 5 },
        { en: 'diamond', kr: '보석', emoji: '💎', grade: 6 },
        { en: 'magnet', kr: '자석', emoji: '🧲', grade: 6 },
        { en: 'compass', kr: '나침반', emoji: '🧭', grade: 6 },
        // 탈것 & 스포츠 & 장소
        { en: 'rocket', kr: '로켓', emoji: '🚀', grade: 5 },
        { en: 'airplane', kr: '비행기', emoji: '✈️', grade: 5 },
        { en: 'bicycle', kr: '자전거', emoji: '🚲', grade: 4 },
        { en: 'bus', kr: '버스', emoji: '🚌', grade: 3 },
        { en: 'train', kr: '기차', emoji: '🚆', grade: 4 },
        { en: 'ship', kr: '배', emoji: '🚢', grade: 4 },
        { en: 'soccer', kr: '축구', emoji: '⚽', grade: 3 },
        { en: 'basketball', kr: '농구', emoji: '🏀', grade: 4 },
        { en: 'baseball', kr: '야구', emoji: '⚾', grade: 4 },
        { en: 'house', kr: '집', emoji: '🏠', grade: 3 },
        { en: 'school', kr: '학교', emoji: '🏫', grade: 3 },
        { en: 'hospital', kr: '병원', emoji: '🏥', grade: 5 },
        { en: 'earth', kr: '지구', emoji: '🌍', grade: 6 },
        { en: 'robot', kr: '로봇', emoji: '🤖', grade: 4 },
        { en: 'ghost', kr: '유령', emoji: '👻', grade: 5 },
        { en: 'cactus', kr: '선인장', emoji: '🌵', grade: 6 }
    ];

    // 교과서 단어용 이모지 매핑 (영어 단어 -> 대표 이모지)
    const WORD_EMOJI_MAP = {};
    ILLUSTRATED_WORD_BANK.forEach(item => {
        WORD_EMOJI_MAP[item.en.toLowerCase()] = item.emoji;
    });
    Object.assign(WORD_EMOJI_MAP, {
        'hello': '👋', 'hi': '🙌', 'bye': '👋', 'goodbye': '👋', 'friend': '🤝', 'name': '🏷️',
        'family': '👨‍👩‍👧‍👦', 'mother': '👩', 'mom': '👩', 'father': '👨', 'dad': '👨', 'sister': '👧', 'brother': '👦', 'baby': '👶',
        'teacher': '👩‍🏫', 'student': '🧑‍🎓', 'doctor': '🩺', 'pilot': '👨‍✈️', 'cook': '👨‍🍳', 'chef': '👨‍🍳', 'singer': '🎤', 'artist': '🎨', 'police': '👮', 'firefighter': '🧑‍🚒',
        'happy': '😊', 'sad': '😢', 'angry': '😠', 'tired': '🥱', 'hungry': '🍽️', 'excited': '🤩', 'great': '👍', 'good': '👌', 'love': '❤️', 'like': '💖',
        'run': '🏃', 'jump': '🦘', 'swim': '🏊', 'dance': '💃', 'sing': '🎵', 'play': '🎮', 'read': '📖', 'write': '✍️', 'study': '📝', 'sleep': '😴', 'eat': '🍴', 'drink': '🥤', 'walk': '🚶', 'fly': '🕊️', 'cook': '🍳',
        'red': '🔴', 'blue': '🔵', 'green': '🟢', 'yellow': '🟡', 'orange': '🟠', 'purple': '🟣', 'pink': '🩷', 'black': '⚫', 'white': '⚪', 'brown': '🟤',
        'spring': '🌷', 'summer': '🏖️', 'fall': '🍁', 'autumn': '🍂', 'winter': '❄️', 'snow': '❄️', 'rain': '🌧️', 'wind': '💨', 'sunny': '☀️', 'cloudy': '☁️', 'hot': '🥵', 'cold': '🥶', 'warm': '🌤️', 'cool': '🌬️',
        'morning': '🌅', 'afternoon': '☀️', 'evening': '🌆', 'night': '🌃', 'time': '⏱️', 'today': '📅', 'tomorrow': '📆', 'birthday': '🎉', 'party': '🥳', 'holiday': '🎊',
        'water': '💧', 'juice': '🧃', 'tea': '🍵', 'coffee': '☕', 'rice': '🍚', 'noodle': '🍜', 'soup': '🍲', 'salad': '🥗', 'meat': '🥩', 'chicken': '🍗', 'fish': '🐟', 'candy': '🍬', 'chocolate': '🍫', 'peach': '🍑', 'pear': '🍐', 'lemon': '🍋', 'cherry': '🍒', 'tomato': '🍅', 'potato': '🥔', 'corn': '🌽',
        'desk': '🪑', 'chair': '🪑', 'bag': '👜', 'ruler': '📏', 'eraser': '🧽', 'notebook': '📓', 'crayon': '🖍️', 'scissors': '✂️', 'computer': '💻', 'phone': '📱', 'watch': '⌚', 'hat': '🧢', 'cap': '🧢', 'shoes': '👟', 'coat': '🧥', 'shirt': '👕', 'pants': '👖', 'dress': '👗', 'socks': '🧦', 'gloves': '🧤',
        'car': '🚗', 'taxi': '🚕', 'truck': '🚚', 'subway': '🚇', 'boat': '⛵',
        'park': '🏞️', 'zoo': '🦒', 'library': '🏛️', 'museum': '🏺', 'bank': '🏦', 'bakery': '🥐', 'market': '🛒', 'store': '🏪', 'shop': '🛍️', 'restaurant': '🍽️', 'post office': '📮', 'station': '🚉', 'airport': '🛫', 'beach': '🏖️', 'mountain': '⛰️', 'river': '🏞️', 'sea': '🌊', 'ocean': '🌊', 'forest': '🌲', 'farm': '🚜', 'city': '🏙️', 'world': '🌐', 'korea': '🇰🇷',
        'head': '🗣️', 'eye': '👁️', 'nose': '👃', 'mouth': '👄', 'ear': '👂', 'hand': '✋', 'foot': '🦶', 'leg': '🦵', 'arm': '💪', 'tooth': '🦷', 'heart': '💗',
        'bird': '🐦', 'duck': '🦆', 'pig': '🐷', 'cow': '🐮', 'horse': '🐴', 'sheep': '🐑', 'chicken': '🐔', 'snake': '🐍', 'shark': '🦈', 'octopus': '🐙', 'crab': '🦀', 'spider': '🕷️', 'ant': '🐜', 'dinosaur': '🦖', 'dragon': '🐉', 'unicorn': '🦄',
        'music': '🎶', 'art': '🎨', 'math': '➗', 'science': '🔬', 'english': '🔤', 'korean': '🇰🇷', 'sports': '🏅', 'movie': '🎬', 'game': '🕹️', 'piano': '🎹', 'drum': '🥁', 'tennis': '🎾', 'badminton': '🏸', 'ski': '⛷️', 'skate': '⛸️', 'camping': '⛺', 'hiking': '🥾', 'travel': '🧳', 'trip': '🗺️',
        'money': '💰', 'dollar': '💵', 'won': '🪙', 'ticket': '🎫', 'letter': '✉️', 'card': '🃏', 'map': '🗺️', 'flag': '🚩', 'light': '💡', 'lamp': '🛋️', 'bed': '🛏️', 'door': '🚪', 'window': '🪟', 'mirror': '🪞', 'soap': '🧼', 'toothbrush': '🪥', 'medicine': '💊', 'fever': '🤒', 'headache': '🤕',
        'star': '⭐', 'dream': '💭', 'hope': '✨', 'peace': '🕊️', 'victory': '🏆', 'champion': '🥇', 'hero': '🦸', 'magic': '🪄', 'treasure': '🏴‍☠️', 'secret': '🤫', 'idea': '💡', 'question': '❓', 'answer': '✅', 'help': '🆘', 'stop': '🛑', 'go': '🟢', 'left': '⬅️', 'right': '➡️', 'up': '⬆️', 'down': '⬇️', 'straight': '⬆️'
    });

    // 텍스트/매칭 모드에서 시각적 구분을 도와주는 선명한 팔레트
    const SYMBOL_COLORS = [
        '#dc2626', '#ea580c', '#d97706', '#059669', '#0d9488',
        '#0284c7', '#2563eb', '#4f46e5', '#7c3aed', '#c026d3',
        '#db2777', '#e11d48', '#15803d', '#0369a1', '#6d28d9'
    ];

    // 커스텀 교사 단어장 스토리지 키
    const CUSTOM_WORDS_KEY = 'waurimal_dobble_custom_words_v1';

    function shuffleArray(arr) {
        const copy = arr.slice();
        for (let i = copy.length - 1; i > 0; i--) {
            const j = Math.floor(Math.random() * (i + 1));
            const tmp = copy[i];
            copy[i] = copy[j];
            copy[j] = tmp;
        }
        return copy;
    }

    /**
     * 유한 사영 평면 PG(2, n) 기반 도블 덱 생성
     * @param {number} symbolsPerCard 4 (n=3), 6 (n=5), 8 (n=7)
     * @returns {{ n: number, totalSymbols: number, cards: number[][] }}
     */
    function generateProjectivePlaneDeck(symbolsPerCard) {
        const orderMap = { 4: 3, 6: 5, 8: 7 };
        const n = orderMap[Number(symbolsPerCard)] || 5;
        const cards = [];

        // 1) 무한원 직선 (Line at infinity): [0, 1, ..., n]
        const firstCard = [];
        for (let i = 0; i <= n; i++) {
            firstCard.push(i);
        }
        cards.push(firstCard);

        // 2) 수직선 n개 (점 0을 통과)
        for (let i = 0; i < n; i++) {
            const card = [0];
            for (let j = 0; j < n; j++) {
                card.push(n + 1 + i * n + j);
            }
            cards.push(card);
        }

        // 3) 기울기 i, y절편 j인 직선 n^2개 (점 1+i를 통과)
        for (let i = 0; i < n; i++) {
            for (let j = 0; j < n; j++) {
                const card = [1 + i];
                for (let k = 0; k < n; k++) {
                    const y = (i * k + j) % n;
                    card.push(n + 1 + k * n + y);
                }
                cards.push(card);
            }
        }

        // 심볼 번호 셔플 및 각 카드 내부 심볼 순서 셔플 + 카드 순서 셔플
        const totalSymbols = n * n + n + 1;
        const symPerm = shuffleArray(Array.from({ length: totalSymbols }, (_, idx) => idx));
        const mappedCards = cards.map(card => shuffleArray(card.map(symId => symPerm[symId])));

        return {
            n,
            symbolsPerCard: n + 1,
            totalSymbols,
            cards: shuffleArray(mappedCards)
        };
    }

    /**
     * 두 카드 사이의 정확히 1개인 공통 심볼 ID 반환
     */
    function findCommonSymbol(cardA, cardB) {
        if (!Array.isArray(cardA) || !Array.isArray(cardB)) return null;
        const setB = new Set(cardB);
        for (let i = 0; i < cardA.length; i++) {
            if (setB.has(cardA[i])) return cardA[i];
        }
        return null;
    }

    /**
     * 교사 커스텀 단어장 불러오기/저장하기
     */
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

    /**
     * 학년 및 출제 유형에 맞는 중복 없는 심볼 목록(totalSymbols개) 추출
     * @param {Object} options { count, displayMode: 'picture'|'en_kr'|'word', grade: 'all'|'3'|'4'|'5'|'6'|'custom' }
     */
    function buildSymbolPool(options) {
        const count = options.count || 31;
        const displayMode = options.displayMode || 'picture';
        const grade = String(options.grade || 'all');

        // 1) 그림+영단어 클래식 모드: 고유 이모지가 100% 보장되어야 혼동 없음!
        if (displayMode === 'picture') {
            let candidates = [];

            // 커스텀 단어 우선 포함 (이모지 지정된 경우)
            if (grade === 'custom') {
                const custom = getCustomWords();
                custom.forEach(w => {
                    if (w.emoji) candidates.push({ en: w.en.trim(), kr: w.kr.trim(), emoji: w.emoji.trim() });
                });
            }

            // 선택한 학년에 해당하는 그림 단어 우선, 부족하면 전체 그림 단어에서 보충
            const gradeFiltered = (grade !== 'all' && grade !== 'custom')
                ? ILLUSTRATED_WORD_BANK.filter(w => String(w.grade) === grade)
                : ILLUSTRATED_WORD_BANK.slice();

            const restBank = ILLUSTRATED_WORD_BANK.filter(w => String(w.grade) !== grade);

            // 교과서 단어 중 고유 이모지 매핑이 있는 단어도 우선 혼합 (교과 연계 강화!)
            const currExtra = [];
            if (typeof window !== 'undefined' && window.WaurimalCurriculum && grade !== 'custom') {
                let rawWords = [];
                if (grade === 'all') {
                    rawWords = window.WaurimalCurriculum.getAllWords() || [];
                } else {
                    const lessons = window.WaurimalCurriculum.getLessonsByGrade(Number(grade)) || [];
                    lessons.forEach(l => {
                        if (l && Array.isArray(l.words)) rawWords = rawWords.concat(l.words);
                    });
                }
                shuffleArray(rawWords).forEach(w => {
                    if (!w || !w.en || !w.kr) return;
                    const cleanEn = String(w.en).trim();
                    const em = WORD_EMOJI_MAP[cleanEn.toLowerCase()];
                    if (em && cleanEn.length <= 12) {
                        currExtra.push({ en: cleanEn, kr: String(w.kr).trim().split(',')[0].trim(), emoji: em });
                    }
                });
            }

            const merged = [...candidates, ...currExtra, ...shuffleArray(gradeFiltered), ...shuffleArray(restBank)];
            const usedEn = new Set();
            const usedEmoji = new Set();
            const picked = [];

            for (const item of merged) {
                const enKey = item.en.toLowerCase();
                if (usedEn.has(enKey) || usedEmoji.has(item.emoji)) continue;
                usedEn.add(enKey);
                usedEmoji.add(item.emoji);
                picked.push({
                    id: picked.length,
                    en: item.en,
                    kr: item.kr,
                    emoji: item.emoji,
                    color: SYMBOL_COLORS[picked.length % SYMBOL_COLORS.length]
                });
                if (picked.length >= count) break;
            }
            return picked;
        }

        // 2) 영어↔뜻 매칭(en_kr) 또는 영단어 스피드(word) 모드: WaurimalCurriculum 3~6학년 교과서 단어 직접 연동!
        let sourceWords = [];
        if (grade === 'custom') {
            sourceWords = getCustomWords().map(w => ({ en: w.en, kr: w.kr, emoji: w.emoji || '' }));
        }

        if (typeof window !== 'undefined' && window.WaurimalCurriculum) {
            let currWords = [];
            if (grade === 'all' || grade === 'custom') {
                currWords = window.WaurimalCurriculum.getAllWords() || [];
            } else {
                const lessons = window.WaurimalCurriculum.getLessonsByGrade(Number(grade)) || [];
                lessons.forEach(l => {
                    if (l && Array.isArray(l.words)) currWords = currWords.concat(l.words);
                });
            }
            sourceWords = sourceWords.concat(shuffleArray(currWords));
        }

        // 폴백으로 ILLUSTRATED_WORD_BANK 추가
        sourceWords = sourceWords.concat(shuffleArray(ILLUSTRATED_WORD_BANK));

        const usedEn = new Set();
        const usedKr = new Set();
        const picked = [];

        for (const w of sourceWords) {
            if (!w || !w.en || !w.kr) continue;
            const enClean = String(w.en).trim();
            // 너무 긴 구문 제외 (원형 카드 가독성 유지)
            if (!enClean || enClean.length > 14) continue;
            // 대표 뜻 1개 깔끔하게 정리
            const krClean = String(w.kr).split(',')[0].split('/')[0].trim();
            if (!krClean || krClean.length > 10) continue;

            const enKey = enClean.toLowerCase();
            const krKey = krClean.replace(/\s+/g, '');

            // 영어↔뜻 모드에서는 뜻도 중복되면 안 됨 (유일한 정답 보장!)
            if (usedEn.has(enKey)) continue;
            if (displayMode === 'en_kr' && usedKr.has(krKey)) continue;

            usedEn.add(enKey);
            usedKr.add(krKey);
            picked.push({
                id: picked.length,
                en: enClean,
                kr: krClean,
                emoji: w.emoji || WORD_EMOJI_MAP[enKey] || '✨',
                color: SYMBOL_COLORS[picked.length % SYMBOL_COLORS.length]
            });
            if (picked.length >= count) break;
        }

        return picked;
    }

    /**
     * 원형 카드 내부 심볼의 겹치지 않는 극좌표 배치 계산
     * 결정론적 시드(cardHash)를 사용해 온라인 멀티에서도 같은 카드는 안정적인 예쁜 레이아웃 유지
     */
    function computeCardLayout(symbolIds) {
        const k = symbolIds.length;
        // 카드별 고유 시드 생성
        let seed = 17;
        for (let i = 0; i < k; i++) {
            seed = (seed * 31 + (symbolIds[i] + 1) * 13) % 100000;
        }
        const pseudoRand = () => {
            seed = (seed * 16807) % 2147483647;
            return (seed - 1) / 2147483646;
        };

        const baseAngle = pseudoRand() * Math.PI * 2;
        const slots = [];

        if (k === 4) {
            // 4심볼: 균형 잡힌 다이아몬드 링 (반지름 25.5%)
            const radius = 25.5;
            for (let i = 0; i < 4; i++) {
                const angle = baseAngle + (i * Math.PI * 2) / 4;
                slots.push({
                    x: 50 + radius * Math.cos(angle),
                    y: 50 + radius * Math.sin(angle),
                    rotate: Math.round((pseudoRand() - 0.5) * 34),
                    scale: Number((0.92 + pseudoRand() * 0.18).toFixed(2))
                });
            }
        } else if (k === 6) {
            // 6심볼: 중앙 1개 + 외곽 오각형 5개 (반지름 32%)
            slots.push({
                x: 50 + (pseudoRand() - 0.5) * 3,
                y: 50 + (pseudoRand() - 0.5) * 3,
                rotate: Math.round((pseudoRand() - 0.5) * 28),
                scale: Number((0.96 + pseudoRand() * 0.14).toFixed(2))
            });
            const radius = 32;
            for (let i = 0; i < 5; i++) {
                const angle = baseAngle + (i * Math.PI * 2) / 5;
                slots.push({
                    x: 50 + radius * Math.cos(angle),
                    y: 50 + radius * Math.sin(angle),
                    rotate: Math.round((pseudoRand() - 0.5) * 38),
                    scale: Number((0.88 + pseudoRand() * 0.2).toFixed(2))
                });
            }
        } else {
            // 8심볼: 중앙 1개 + 외곽 칠각형 7개 (반지름 34%)
            slots.push({
                x: 50,
                y: 50,
                rotate: Math.round((pseudoRand() - 0.5) * 24),
                scale: Number((0.94 + pseudoRand() * 0.12).toFixed(2))
            });
            const radius = 34;
            for (let i = 0; i < k - 1; i++) {
                const angle = baseAngle + (i * Math.PI * 2) / (k - 1);
                slots.push({
                    x: 50 + radius * Math.cos(angle),
                    y: 50 + radius * Math.sin(angle),
                    rotate: Math.round((pseudoRand() - 0.5) * 40),
                    scale: Number((0.86 + pseudoRand() * 0.18).toFixed(2))
                });
            }
        }

        return symbolIds.map((symId, idx) => ({
            symId,
            x: Number(slots[idx].x.toFixed(1)),
            y: Number(slots[idx].y.toFixed(1)),
            rotate: slots[idx].rotate,
            scale: slots[idx].scale
        }));
    }

    global.DobbleDeck = {
        ILLUSTRATED_WORD_BANK,
        generateProjectivePlaneDeck,
        findCommonSymbol,
        buildSymbolPool,
        computeCardLayout,
        getCustomWords,
        saveCustomWords,
        shuffleArray
    };
})(typeof window !== 'undefined' ? window : globalThis);
