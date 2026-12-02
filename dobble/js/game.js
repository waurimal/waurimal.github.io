/**
 * 와우리말 영어 도블 (English Dobble) - 메인 게임 컨트롤러
 * 2026 Eui Elementary School - Waurimal Project
 *
 * 지원 모드:
 * - ai: 컴퓨터 AI 대전 (나 vs AI 1~3명, 총 2~4인)
 * - online: 실시간 온라인 멀티플레이 (최대 4인, 4자리 방 코드, 빈자리 AI 채우기 지원)
 * - local: 한 화면 2~4인 동시 터치 대결 (태블릿·전자칠판 최적화)
 */
(function (global) {
    'use strict';

    const SEAT_RING_CLASSES = ['ring-p0', 'ring-p1', 'ring-p2', 'ring-p3'];
    const SEAT_COLORS = [
        { badge: 'bg-blue-500 text-white', border: 'border-blue-500/60', text: 'text-blue-300', dot: 'bg-blue-400', label: '1P 파랑' },
        { badge: 'bg-rose-500 text-white', border: 'border-rose-500/60', text: 'text-rose-300', dot: 'bg-rose-400', label: '2P 빨강' },
        { badge: 'bg-emerald-500 text-slate-950', border: 'border-emerald-500/60', text: 'text-emerald-300', dot: 'bg-emerald-400', label: '3P 초록' },
        { badge: 'bg-purple-500 text-white', border: 'border-purple-500/60', text: 'text-purple-300', dot: 'bg-purple-400', label: '4P 보라' }
    ];
    const SEAT_AVATARS = ['🦊', '🐼', '🦁', '🐸'];
    const AI_BOT_PROFILES = [
        { name: 'AI 버디', avatar: '🤖' },
        { name: 'AI 루나', avatar: '🛸' },
        { name: 'AI 코코', avatar: '👾' }
    ];

    const DISPLAY_MODE_LABELS = {
        picture: '🎯 그림+영단어',
        en_kr: '🔄 영어↔뜻 매칭',
        word: '⚡ 영단어 스피드'
    };

    const DIFFICULTY_LABELS = {
        easy: '순한맛(쉬움)',
        normal: '보통맛(표준)',
        hard: '매운맛(고수)'
    };

    const state = {
        selectedMode: 'ai', // 'ai' | 'online' | 'local'
        localPlayerCount: 4,
        hofFilter: 'all',
        hofRecords: [],
        hofCloudConnected: false,

        // 인게임 상태 (ai & local 공용)
        activeMode: null, // 'ai' | 'online' | 'local'
        isPlaying: false,
        roundLocked: false,
        settings: null,
        deckSymbols: [],
        players: [], // [{ id, name, avatar, seatIndex, isAI, isHuman, card, cardsWon, score, combo, bestCombo, wrongCount, totalReactionMs }]
        centerCard: [],
        remainingDeck: [],
        roundNum: 0,
        totalRoundsActual: 0,
        roundStartedAt: 0,
        matchedWords: [],
        lockouts: {}, // { [playerId]: expiryTs }
        aiTimers: [],

        // 온라인 동기화 보조 상태
        lastProcessedOnlineRound: -1,
        lastProcessedOnlineEventAt: 0,
        onlineHofSubmitted: false
    };

    // DOM 헬퍼
    const $ = (id) => document.getElementById(id);

    function escapeHtml(str) {
        if (global.WaurimalSanitize) return global.WaurimalSanitize(str);
        return String(str == null ? '' : str)
            .replace(/&/g, '&amp;')
            .replace(/</g, '&lt;')
            .replace(/>/g, '&gt;')
            .replace(/"/g, '&quot;')
            .replace(/'/g, '&#39;');
    }

    function toast(msg, icon = '🎯') {
        if (global.WaurimalToast) {
            global.WaurimalToast(msg, icon);
        } else {
            console.log(`[Toast] ${icon} ${msg}`);
        }
    }

    // ───────────────────────────────────────────────────────────
    // 1. 화면 전환 & 학생 SSO 프로필 동기화
    // ───────────────────────────────────────────────────────────
    function showScreen(name) {
        ['screen-home', 'screen-waiting', 'screen-game', 'screen-result'].forEach(id => {
            const el = $(id);
            if (el) el.classList.toggle('hidden', id !== name);
        });
        window.scrollTo({ top: 0, behavior: 'smooth' });
    }

    function getStudentProfile() {
        const stored = (global.WaurimalStudent && global.WaurimalStudent.get()) || {};
        const nameInput = $('globalStudentNameInput');
        const gradeSel = $('studentGradeSelect');
        const classSel = $('studentClassSelect');
        const numInput = $('studentNumInput');

        const rawName = (nameInput && nameInput.value.trim()) || stored.name || '';
        return {
            school: stored.school || '이의초등학교',
            grade: (gradeSel && gradeSel.value) || stored.grade || '6',
            classNum: (classSel && classSel.value) || stored.classNum || '1',
            studentNum: (numInput && numInput.value.trim()) || stored.studentNum || '',
            name: rawName
        };
    }

    function syncProfileInputsFromSSO() {
        if (!global.WaurimalStudent) return;
        const p = global.WaurimalStudent.get();
        if (!p) return;
        if ($('studentGradeSelect') && p.grade) $('studentGradeSelect').value = String(p.grade);
        if ($('studentClassSelect') && p.classNum) $('studentClassSelect').value = String(p.classNum);
        if ($('studentNumInput') && p.studentNum !== undefined) $('studentNumInput').value = String(p.studentNum || '');
        if ($('globalStudentNameInput') && p.name) $('globalStudentNameInput').value = p.name;
        renderLocalPlayerNameInputs();
    }

    function saveTopStudentProfile() {
        const profile = getStudentProfile();
        if (!profile.name) {
            toast('학생 이름을 먼저 입력해 주세요!', '✏️');
            if ($('globalStudentNameInput')) $('globalStudentNameInput').focus();
            return false;
        }
        if (global.WaurimalProfanity && global.WaurimalProfanity.check(profile.name)) {
            alert('바르고 고운 말을 사용해 주세요! 부적절한 단어는 등록할 수 없습니다.');
            return false;
        }
        if (global.WaurimalStudent && global.WaurimalStudent.save) {
            global.WaurimalStudent.save(profile);
        }
        // GNB 칩 갱신
        const chip = document.getElementById('w-btn-student-profile');
        const chipName = document.getElementById('w-student-chip-name');
        if (chip && chipName && global.WaurimalStudent) {
            chip.classList.remove('empty');
            chipName.innerText = global.WaurimalStudent.getDisplayText(profile);
        }
        renderLocalPlayerNameInputs();
        global.DobbleAudio.play('click');
        toast(`${profile.grade}학년 ${profile.classNum}반 ${profile.name} 학생 로그인 완료!`, '✨');
        return true;
    }

    function ensureStudentNameOrDefault() {
        const p = getStudentProfile();
        if (p.name && !(global.WaurimalProfanity && global.WaurimalProfanity.check(p.name))) {
            return p;
        }
        return Object.assign({}, p, { name: '도전자' });
    }

    // ───────────────────────────────────────────────────────────
    // 2. 로비 모드 탭 & 로컬 이름 입력 렌더링
    // ───────────────────────────────────────────────────────────
    function selectLobbyMode(mode) {
        state.selectedMode = mode;
        global.DobbleAudio.play('click');

        document.querySelectorAll('.mode-tab-btn').forEach(btn => {
            const active = btn.dataset.mode === mode;
            if (active) {
                btn.className = 'mode-tab-btn py-3 px-3 rounded-2xl border-2 flex flex-col items-center gap-1 transition-all cursor-pointer relative bg-gradient-to-br from-amber-300 via-amber-400 to-amber-500 border-amber-200 text-slate-950 shadow-lg ring-4 ring-amber-400/30';
            } else {
                btn.className = 'mode-tab-btn py-3 px-3 rounded-2xl border-2 flex flex-col items-center gap-1 transition-all cursor-pointer relative border-slate-700 bg-slate-900/80 text-slate-300 hover:border-slate-500';
            }
        });

        $('sectionAiOptions').classList.toggle('hidden', mode !== 'ai');
        $('sectionOnlineOptions').classList.toggle('hidden', mode !== 'online');
        $('sectionLocalOptions').classList.toggle('hidden', mode !== 'local');

        const mainBtn = $('btnStartMainGame');
        if (mode === 'online') {
            mainBtn.classList.add('hidden');
        } else {
            mainBtn.classList.remove('hidden');
            $('startMainBtnText').textContent = mode === 'ai'
                ? '컴퓨터(AI)와 영어 도블 시작하기 🚀'
                : `한 화면 ${state.localPlayerCount}인 동시 대결 시작하기 🚀`;
        }
    }

    function renderLocalPlayerNameInputs() {
        const grid = $('localPlayerNamesGrid');
        if (!grid) return;
        const loggedName = getStudentProfile().name;
        const existingValues = [];
        grid.querySelectorAll('input').forEach(inp => existingValues.push(inp.value));

        grid.innerHTML = '';
        for (let i = 0; i < state.localPlayerCount; i++) {
            const sc = SEAT_COLORS[i];
            const defaultVal = existingValues[i] || (i === 0 && loggedName ? loggedName : `플레이어 ${i + 1}`);
            const wrap = document.createElement('div');
            wrap.className = 'flex items-center gap-1.5 bg-slate-950/90 border border-slate-700 rounded-xl px-2.5 py-1.5';
            wrap.innerHTML = `
                <span class="w-5 h-5 rounded-full ${sc.badge} text-[10px] font-black flex items-center justify-center shrink-0">${i + 1}</span>
                <input type="text" data-local-seat="${i}" value="${escapeHtml(defaultVal)}" maxlength="10" class="w-full bg-transparent text-xs font-bold text-white outline-none" placeholder="이름 ${i + 1}">
            `;
            grid.appendChild(wrap);
        }
    }

    function readCommonSettings() {
        return {
            displayMode: $('displayModeSelect').value || 'picture',
            cardSize: Number($('cardSizeSelect').value) || 6,
            grade: $('gradeSelect').value || 'all',
            totalRounds: Number($('totalRoundsSelect').value),
            aiDifficulty: $('aiDifficultySelect').value || 'normal',
            aiOpponentCount: Number($('aiOpponentCount').value) || 3
        };
    }

    // ───────────────────────────────────────────────────────────
    // 3. 원형 도블 카드 DOM 렌더링 (공용)
    // ───────────────────────────────────────────────────────────
    function renderDobbleCard(containerEl, symbolIds, deckSymbols, options = {}) {
        if (!containerEl || !Array.isArray(symbolIds)) return;

        const displayMode = options.displayMode || 'picture';
        const cardRole = options.cardRole || 'center'; // 'center' | 'player'
        const ownerId = options.ownerId || '';
        const clickable = options.clickable !== false;
        const animatePop = Boolean(options.animatePop);

        containerEl.dataset.size = String(symbolIds.length);
        containerEl.innerHTML = '';

        if (animatePop) {
            containerEl.classList.remove('card-pop-in');
            void containerEl.offsetWidth;
            containerEl.classList.add('card-pop-in');
        }

        const layout = global.DobbleDeck.computeCardLayout(symbolIds);
        const symMap = new Map(deckSymbols.map(s => [s.id, s]));

        layout.forEach(item => {
            const sym = symMap.get(item.symId);
            if (!sym) return;

            const btn = document.createElement('button');
            btn.type = 'button';
            btn.className = 'dobble-symbol-btn';
            btn.dataset.symId = String(sym.id);
            if (ownerId) btn.dataset.ownerId = ownerId;
            btn.style.setProperty('--sym-x', `${item.x}%`);
            btn.style.setProperty('--sym-y', `${item.y}%`);
            btn.style.setProperty('--sym-rot', `${item.rotate}deg`);
            btn.style.setProperty('--sym-scale', String(item.scale));
            btn.style.setProperty('--sym-color', sym.color || '#0f172a');

            if (displayMode === 'picture') {
                btn.innerHTML = `
                    <span class="sym-emoji" aria-hidden="true">${sym.emoji}</span>
                    <span class="sym-word">${escapeHtml(sym.en)}</span>
                `;
                btn.setAttribute('aria-label', `${sym.en} (${sym.kr})`);
            } else if (displayMode === 'en_kr') {
                const label = (cardRole === 'center') ? sym.en : sym.kr;
                btn.innerHTML = `<span class="sym-text-only">${escapeHtml(label)}</span>`;
                btn.setAttribute('aria-label', label);
            } else {
                btn.innerHTML = `<span class="sym-text-only">${escapeHtml(sym.en)}</span>`;
                btn.setAttribute('aria-label', sym.en);
            }

            if (clickable && typeof options.onSymbolTap === 'function') {
                let handledByPointer = false;
                btn.addEventListener('pointerdown', (e) => {
                    if (e.button && e.button !== 0) return;
                    handledByPointer = true;
                    e.preventDefault();
                    options.onSymbolTap(sym.id, btn, ownerId);
                });
                btn.addEventListener('click', (e) => {
                    if (handledByPointer) {
                        handledByPointer = false;
                        return;
                    }
                    options.onSymbolTap(sym.id, btn, ownerId);
                });
            }

            containerEl.appendChild(btn);
        });
    }

    // ───────────────────────────────────────────────────────────
    // 4. 카운트다운 유틸리티
    // ───────────────────────────────────────────────────────────
    function runCountdown(callback) {
        const overlay = $('countdownOverlay');
        const numEl = $('countdownNumber');
        overlay.classList.remove('hidden');

        let count = 3;
        numEl.textContent = String(count);
        global.DobbleAudio.play('countdown');

        const timer = setInterval(() => {
            count--;
            if (count > 0) {
                numEl.textContent = String(count);
                global.DobbleAudio.play('countdown');
            } else if (count === 0) {
                numEl.textContent = 'START!';
                global.DobbleAudio.play('go');
            } else {
                clearInterval(timer);
                overlay.classList.add('hidden');
                callback();
            }
        }, 620);
    }

    // ───────────────────────────────────────────────────────────
    // 5. AI 반응 타이머 엔진 (AI 단독 모드 & 온라인 방 AI 봇 공용)
    // ───────────────────────────────────────────────────────────
    function clearAllAiTimers() {
        state.aiTimers.forEach(id => clearTimeout(id));
        state.aiTimers = [];
    }

    function computeAiReactionMs(difficulty, cardSize, displayMode) {
        let minMs = 2800;
        let maxMs = 5600;
        if (difficulty === 'easy') {
            minMs = 4800;
            maxMs = 8800;
        } else if (difficulty === 'hard') {
            minMs = 1550;
            maxMs = 3250;
        }
        const sizeFactor = cardSize === 4 ? 0.82 : (cardSize === 8 ? 1.24 : 1.0);
        const modeFactor = displayMode === 'en_kr' ? 1.22 : (displayMode === 'word' ? 1.1 : 1.0);
        const raw = minMs + Math.random() * (maxMs - minMs);
        return Math.round(raw * sizeFactor * modeFactor);
    }

    function scheduleLocalAiBotsForRound() {
        clearAllAiTimers();
        if (!state.isPlaying || state.activeMode !== 'ai') return;

        const targetRound = state.roundNum;
        const diff = state.settings.aiDifficulty || 'normal';
        const size = state.settings.cardSize || 6;
        const dMode = state.settings.displayMode || 'picture';

        state.players.filter(p => p.isAI).forEach(ai => {
            const delay = computeAiReactionMs(diff, size, dMode);
            const tid = setTimeout(() => {
                if (!state.isPlaying || state.roundLocked || state.roundNum !== targetRound) return;
                const common = global.DobbleDeck.findCommonSymbol(state.centerCard, ai.card);
                if (common !== null) {
                    resolveLocalOrAiMatch(ai.id, common);
                }
            }, delay);
            state.aiTimers.push(tid);
        });
    }

    function scheduleOnlineAiBotsForRound(room) {
        clearAllAiTimers();
        if (!global.DobbleMultiplayer.isHost) return;
        if (!room || room.status !== 'playing') return;

        const targetRound = room.roundNum;
        const settings = room.settings || {};
        const diff = settings.aiDifficulty || 'normal';
        const size = Number(settings.cardSize) || 6;
        const dMode = settings.displayMode || 'picture';
        const players = Object.values(room.players || {});

        players.filter(p => p.isAI).forEach(ai => {
            const delay = computeAiReactionMs(diff, size, dMode);
            const tid = setTimeout(async () => {
                const cur = global.DobbleMultiplayer.roomData;
                if (!cur || cur.status !== 'playing' || cur.roundNum !== targetRound) return;
                const liveAi = cur.players && cur.players[ai.id];
                if (!liveAi) return;
                const common = global.DobbleDeck.findCommonSymbol(cur.centerCard, liveAi.card);
                if (common !== null) {
                    await global.DobbleMultiplayer.claimMatchOnline(ai.id, common, targetRound);
                }
            }, delay);
            state.aiTimers.push(tid);
        });
    }

    // ───────────────────────────────────────────────────────────
    // 6. AI 대전 & 한 화면 2~4인 로컬 대결 시작/진행
    // ───────────────────────────────────────────────────────────
    function startOfflineGame(mode) {
        const settings = readCommonSettings();
        const deckInfo = global.DobbleDeck.generateProjectivePlaneDeck(settings.cardSize);
        const symbols = global.DobbleDeck.buildSymbolPool({
            count: deckInfo.totalSymbols,
            displayMode: settings.displayMode,
            grade: settings.grade
        });

        const cards = deckInfo.cards.slice();
        const players = [];

        if (mode === 'ai') {
            const me = ensureStudentNameOrDefault();
            players.push({
                id: 'human_0',
                name: me.name,
                school: me.school,
                grade: me.grade,
                classNum: me.classNum,
                studentNum: me.studentNum,
                avatar: SEAT_AVATARS[0],
                seatIndex: 0,
                isAI: false,
                card: cards.pop(),
                cardsWon: 0,
                score: 0,
                combo: 0,
                bestCombo: 0,
                wrongCount: 0,
                totalReactionMs: 0
            });

            const aiCount = Math.min(3, Math.max(1, settings.aiOpponentCount || 3));
            for (let i = 0; i < aiCount; i++) {
                const bot = AI_BOT_PROFILES[i % AI_BOT_PROFILES.length];
                players.push({
                    id: `ai_${i + 1}`,
                    name: bot.name,
                    avatar: bot.avatar,
                    seatIndex: i + 1,
                    isAI: true,
                    card: cards.pop(),
                    cardsWon: 0,
                    score: 0,
                    combo: 0,
                    bestCombo: 0,
                    wrongCount: 0,
                    totalReactionMs: 0
                });
            }
        } else {
            // 한 화면 2~4인 로컬 대결
            const inputs = Array.from(document.querySelectorAll('#localPlayerNamesGrid input'));
            const count = Math.min(4, Math.max(2, state.localPlayerCount));
            for (let i = 0; i < count; i++) {
                const nm = (inputs[i] && inputs[i].value.trim()) || `플레이어 ${i + 1}`;
                players.push({
                    id: `local_${i}`,
                    name: nm,
                    avatar: SEAT_AVATARS[i],
                    seatIndex: i,
                    isAI: false,
                    card: cards.pop(),
                    cardsWon: 0,
                    score: 0,
                    combo: 0,
                    bestCombo: 0,
                    wrongCount: 0,
                    totalReactionMs: 0
                });
            }
        }

        const maxAvailable = cards.length;
        const totalRoundsActual = settings.totalRounds === 0
            ? maxAvailable
            : Math.min(settings.totalRounds, maxAvailable);

        const playable = cards.slice(0, totalRoundsActual);
        const centerCard = playable.shift();

        state.activeMode = mode;
        state.isPlaying = true;
        state.roundLocked = true;
        state.settings = settings;
        state.deckSymbols = symbols;
        state.players = players;
        state.centerCard = centerCard;
        state.remainingDeck = playable;
        state.roundNum = 1;
        state.totalRoundsActual = totalRoundsActual;
        state.matchedWords = [];
        state.lockouts = {};

        showScreen('screen-game');
        setupArenaVisibility(mode);
        renderHudAndScoreboard();
        renderCurrentBoard(true);
        setFeedbackHtml('곧 시작합니다! 눈을 크게 뜨고 준비하세요 👀');

        runCountdown(() => {
            if (!state.isPlaying) return;
            state.roundLocked = false;
            state.roundStartedAt = Date.now();
            setFeedbackHtml('중앙 카드와 내 카드에서 <strong class="text-amber-300">똑같은 심볼 1개</strong>를 찾으세요!');
            if (mode === 'ai') {
                scheduleLocalAiBotsForRound();
            }
        });
    }

    function setupArenaVisibility(mode) {
        const isLocal = (mode === 'local');
        $('arenaSingleView').classList.toggle('hidden', isLocal);
        $('arenaLocalView').classList.toggle('hidden', !isLocal);

        const dMode = state.settings ? state.settings.displayMode : 'picture';
        $('enKrHelperStrip').classList.toggle('hidden', dMode !== 'en_kr');
        if (dMode === 'en_kr') {
            $('centerCardTypeTag').textContent = '🔤 영어 단어';
            $('myCardTypeTag').textContent = '🇰🇷 한글 뜻';
        } else if (dMode === 'word') {
            $('centerCardTypeTag').textContent = '⚡ 영단어';
            $('myCardTypeTag').textContent = '⚡ 영단어';
        } else {
            $('centerCardTypeTag').textContent = '🎯 그림+단어';
            $('myCardTypeTag').textContent = '🎯 그림+단어';
        }
    }

    function setFeedbackHtml(html) {
        const el = $('hudMatchFeedback');
        if (!el) return;
        el.innerHTML = `<div class="match-banner-pop text-xs sm:text-sm font-bold text-slate-100">${html}</div>`;
    }

    function renderHudAndScoreboard() {
        const modeLabel = DISPLAY_MODE_LABELS[state.settings.displayMode] || '🎯 그림+영단어';
        $('hudRoundBadge').textContent = `라운드 ${state.roundNum} / ${state.totalRoundsActual}`;
        $('hudModeBadge').textContent = modeLabel;
        $('hudDeckLeftBadge').textContent = `🃏 남은 카드 ${state.remainingDeck.length}장`;

        const board = $('scoreboardGrid');
        board.innerHTML = '';

        const myId = (state.activeMode === 'online') ? global.DobbleMultiplayer.myPlayerId : 'human_0';

        // 카드 수 기준 1위 표시
        const maxCards = Math.max(...state.players.map(p => p.cardsWon || 0));

        state.players.forEach(p => {
            const sc = SEAT_COLORS[p.seatIndex % SEAT_COLORS.length];
            const isMe = (state.activeMode !== 'local' && p.id === myId);
            const isLeader = maxCards > 0 && p.cardsWon === maxCards;

            const cardEl = document.createElement('div');
            cardEl.className = `p-2.5 rounded-2xl bg-slate-900/90 border-2 ${isMe ? 'border-amber-400 shadow-lg shadow-amber-500/15' : sc.border} flex items-center justify-between gap-2 transition`;
            cardEl.innerHTML = `
                <div class="flex items-center gap-2 min-w-0">
                    <div class="w-9 h-9 rounded-xl bg-slate-800 flex items-center justify-center text-lg shrink-0 relative">
                        <span>${p.avatar || '🙂'}</span>
                        ${isLeader ? '<span class="absolute -top-1.5 -right-1.5 text-xs">👑</span>' : ''}
                    </div>
                    <div class="min-w-0">
                        <div class="text-xs font-black text-white truncate flex items-center gap-1">
                            <span>${escapeHtml(p.name)}</span>
                            ${isMe ? '<span class="px-1.5 py-0.2 rounded bg-amber-400 text-slate-950 text-[9px] font-black">나</span>' : ''}
                            ${p.isAI ? '<span class="px-1 py-0.2 rounded bg-indigo-500/30 text-indigo-200 text-[9px] font-bold">AI</span>' : ''}
                        </div>
                        <div class="text-[11px] font-bold ${sc.text} flex items-center gap-1.5">
                            <span>${p.score.toLocaleString()}점</span>
                            ${p.combo >= 2 ? `<span class="text-amber-300">🔥${p.combo}콤보</span>` : ''}
                        </div>
                    </div>
                </div>
                <div class="text-right shrink-0">
                    <div class="text-lg font-black text-amber-300 leading-none">${p.cardsWon}</div>
                    <div class="text-[10px] text-slate-400 font-bold">카드</div>
                </div>
            `;
            board.appendChild(cardEl);
        });
    }

    function renderCurrentBoard(animateCenter = false, animateWinnerId = null) {
        const dMode = state.settings.displayMode;

        if (state.activeMode === 'local') {
            renderLocalMultiBoard(animateCenter, animateWinnerId);
            return;
        }

        // 1인 시점 (AI 대전 또는 온라인 멀티플레이)
        const myId = (state.activeMode === 'online') ? global.DobbleMultiplayer.myPlayerId : 'human_0';
        const me = state.players.find(p => p.id === myId) || state.players[0];
        if (!me) return;

        const sc = SEAT_COLORS[me.seatIndex % SEAT_COLORS.length];
        $('myCardOwnerTag').className = `px-3 py-1 rounded-full ${sc.badge} font-black text-xs shadow`;
        $('myCardOwnerTag').textContent = `${me.avatar} ${me.name}의 카드`;
        $('myCardEl').className = `dobble-card ${SEAT_RING_CLASSES[me.seatIndex % 4]}`;

        const onTap = (symId, btnEl) => handleSingleViewTap(me.id, symId, btnEl);

        renderDobbleCard($('centerCardEl'), state.centerCard, state.deckSymbols, {
            displayMode: dMode,
            cardRole: 'center',
            ownerId: me.id,
            clickable: true,
            animatePop: animateCenter,
            onSymbolTap: onTap
        });

        renderDobbleCard($('myCardEl'), me.card, state.deckSymbols, {
            displayMode: dMode,
            cardRole: 'player',
            ownerId: me.id,
            clickable: true,
            animatePop: animateWinnerId === me.id || animateCenter,
            onSymbolTap: onTap
        });
    }

    function renderLocalMultiBoard(animateCenter = false, animateWinnerId = null) {
        const grid = $('localArenaGrid');
        const count = state.players.length;
        const dMode = state.settings.displayMode;

        grid.className = `local-arena-grid players-${count}`;
        grid.innerHTML = '';

        const makePlayerPanel = (p) => {
            const sc = SEAT_COLORS[p.seatIndex % SEAT_COLORS.length];
            const wrap = document.createElement('div');
            wrap.className = 'local-player-card-wrap dobble-card-slot space-y-2';
            wrap.innerHTML = `
                <div class="flex items-center gap-1.5">
                    <span class="px-2.5 py-0.5 rounded-full ${sc.badge} font-black text-[11px] shadow">
                        ${p.avatar} ${escapeHtml(p.name)}
                    </span>
                    <span class="text-xs font-black text-amber-300">${p.cardsWon}장</span>
                </div>
                <div id="localCard_${p.id}" class="dobble-card ${SEAT_RING_CLASSES[p.seatIndex % 4]}"></div>
            `;
            const cardEl = wrap.querySelector(`#localCard_${p.id}`);
            renderDobbleCard(cardEl, p.card, state.deckSymbols, {
                displayMode: dMode,
                cardRole: 'player',
                ownerId: p.id,
                clickable: true,
                animatePop: animateWinnerId === p.id || animateCenter,
                onSymbolTap: (symId, btnEl, ownerId) => handleLocalPlayerTap(ownerId, symId, btnEl, cardEl)
            });
            return wrap;
        };

        const makeCenterPanel = () => {
            const wrap = document.createElement('div');
            wrap.className = 'local-center-col dobble-card-slot space-y-2';
            wrap.innerHTML = `
                <span class="px-3 py-1 rounded-full bg-amber-500 text-slate-950 font-black text-xs shadow">
                    👑 중앙 카드
                </span>
                <div id="localCenterCardEl" class="dobble-card ring-center"></div>
            `;
            const centerEl = wrap.querySelector('#localCenterCardEl');
            renderDobbleCard(centerEl, state.centerCard, state.deckSymbols, {
                displayMode: dMode,
                cardRole: 'center',
                clickable: false,
                animatePop: animateCenter
            });
            return wrap;
        };

        if (count === 2) {
            grid.appendChild(makePlayerPanel(state.players[0]));
            grid.appendChild(makeCenterPanel());
            grid.appendChild(makePlayerPanel(state.players[1]));
        } else {
            // 3~4인: 좌측 컬럼(P1, P3) | 중앙 컬럼(중앙 카드) | 우측 컬럼(P2, P4)
            const leftCol = document.createElement('div');
            leftCol.className = 'w-full flex flex-col gap-4 items-center';
            leftCol.appendChild(makePlayerPanel(state.players[0]));
            if (state.players[2]) leftCol.appendChild(makePlayerPanel(state.players[2]));

            const rightCol = document.createElement('div');
            rightCol.className = 'w-full flex flex-col gap-4 items-center';
            rightCol.appendChild(makePlayerPanel(state.players[1]));
            if (state.players[3]) rightCol.appendChild(makePlayerPanel(state.players[3]));

            grid.appendChild(leftCol);
            grid.appendChild(makeCenterPanel());
            grid.appendChild(rightCol);
        }
    }

    // ───────────────────────────────────────────────────────────
    // 7. 터치 판정 & 오답 쿨다운
    // ───────────────────────────────────────────────────────────
    function isPlayerLockedOut(playerId) {
        return (state.lockouts[playerId] || 0) > Date.now();
    }

    function applyWrongTapPenalty(playerId, btnEl, cardContainerEl) {
        const LOCK_MS = 1200;
        state.lockouts[playerId] = Date.now() + LOCK_MS;
        global.DobbleAudio.play('wrong');

        const player = state.players.find(p => p.id === playerId);
        if (player) player.wrongCount = (player.wrongCount || 0) + 1;

        if (btnEl) {
            btnEl.classList.add('is-wrong');
            setTimeout(() => btnEl.classList.remove('is-wrong'), 350);
        }

        if (cardContainerEl) {
            cardContainerEl.classList.remove('card-shake');
            void cardContainerEl.offsetWidth;
            cardContainerEl.classList.add('card-shake');

            let ov = cardContainerEl.querySelector('.dobble-lockout-overlay');
            if (!ov) {
                ov = document.createElement('div');
                ov.className = 'dobble-lockout-overlay';
                ov.innerHTML = `<span class="text-2xl">❌</span><span class="text-xs mt-1">잠시 잠금!</span>`;
                cardContainerEl.appendChild(ov);
            }
            setTimeout(() => {
                if (ov && ov.parentNode) ov.remove();
            }, LOCK_MS);
        }
    }

    async function handleSingleViewTap(playerId, symId, btnEl) {
        if (!state.isPlaying || state.roundLocked) return;
        if (isPlayerLockedOut(playerId)) return;

        const me = state.players.find(p => p.id === playerId);
        if (!me) return;

        const isMatch = state.centerCard.includes(symId) && me.card.includes(symId);
        if (!isMatch) {
            applyWrongTapPenalty(playerId, btnEl, $('myCardEl'));
            setFeedbackHtml(`<span class="text-rose-400">❌ 틀렸어요! 1.2초 동안 카드가 잠깁니다.</span>`);
            return;
        }

        // 정답!
        if (state.activeMode === 'ai') {
            resolveLocalOrAiMatch(playerId, symId);
        } else if (state.activeMode === 'online') {
            state.roundLocked = true;
            highlightMatchedSymbolOnSingleView(symId);
            const expectedRound = state.roundNum;
            const res = await global.DobbleMultiplayer.claimMatchOnline(playerId, symId, expectedRound);
            if (!res.claimed) {
                // 다른 사람이 0.05초 먼저 가져갔거나 방 상태가 바뀐 경우 -> onSnapshot이 곧 갱신
                state.roundLocked = false;
            }
        }
    }

    function handleLocalPlayerTap(playerId, symId, btnEl, cardEl) {
        if (!state.isPlaying || state.roundLocked) return;
        if (isPlayerLockedOut(playerId)) return;

        const player = state.players.find(p => p.id === playerId);
        if (!player) return;

        const isMatch = state.centerCard.includes(symId) && player.card.includes(symId);
        if (!isMatch) {
            applyWrongTapPenalty(playerId, btnEl, cardEl);
            setFeedbackHtml(`<span class="text-rose-400">❌ ${escapeHtml(player.name)} 오답! 1.2초 잠금</span>`);
            return;
        }

        resolveLocalOrAiMatch(playerId, symId);
    }

    function highlightMatchedSymbolOnSingleView(symId) {
        document.querySelectorAll(`#centerCardEl [data-sym-id="${symId}"], #myCardEl [data-sym-id="${symId}"]`)
            .forEach(el => el.classList.add('is-matched'));
    }

    function resolveLocalOrAiMatch(winnerId, symId) {
        if (!state.isPlaying || state.roundLocked) return;
        state.roundLocked = true;
        clearAllAiTimers();

        const winner = state.players.find(p => p.id === winnerId);
        if (!winner) {
            state.roundLocked = false;
            return;
        }

        const now = Date.now();
        const reactionMs = Math.max(250, now - (state.roundStartedAt || now));
        const speedBonus = Math.max(0, Math.round(80 - (reactionMs / 1000) * 10));
        const nextCombo = (winner.combo || 0) + 1;
        const comboBonus = Math.min(125, (nextCombo - 1) * 25);
        const points = 100 + speedBonus + comboBonus;

        // 점수 & 카드 갱신
        state.players.forEach(p => {
            if (p.id === winnerId) {
                p.cardsWon += 1;
                p.score += points;
                p.combo = nextCombo;
                p.bestCombo = Math.max(p.bestCombo || 0, nextCombo);
                p.totalReactionMs += reactionMs;
            } else {
                p.combo = 0;
            }
        });

        const symObj = state.deckSymbols.find(s => s.id === symId) || { en: '', kr: '', emoji: '✨' };
        if (symObj.en && !state.matchedWords.some(m => m.en === symObj.en)) {
            state.matchedWords.push({ en: symObj.en, kr: symObj.kr, emoji: symObj.emoji || '✨' });
        }

        // 효과음 & 원어민 발음
        if (state.activeMode === 'ai' && winner.isAI) {
            global.DobbleAudio.play('opponent_score');
        } else {
            global.DobbleAudio.play('match');
        }
        if (symObj.en) {
            global.DobbleAudio.speakEnglish(symObj.en);
        }

        // 매칭 심볼 하이라이트
        if (state.activeMode === 'local') {
            document.querySelectorAll(`#localCenterCardEl [data-sym-id="${symId}"], #localCard_${winnerId} [data-sym-id="${symId}"]`)
                .forEach(el => el.classList.add('is-matched'));
        } else {
            highlightMatchedSymbolOnSingleView(symId);
        }

        const comboText = nextCombo >= 2 ? ` <span class="text-amber-300">🔥${nextCombo}콤보!</span>` : '';
        const whoColor = winner.isAI ? 'text-rose-300' : 'text-emerald-300';
        setFeedbackHtml(`
            <span class="${whoColor}">${winner.avatar} ${escapeHtml(winner.name)} 획득!</span>
            <span class="mx-1.5 px-2 py-0.5 rounded-lg bg-amber-400/20 border border-amber-400/50 text-amber-200">
                ${symObj.emoji || '✨'} ${escapeHtml(symObj.en)} (${escapeHtml(symObj.kr)})
            </span>
            <span class="text-sky-300">+${points}점</span>${comboText}
        `);

        // 480ms 후 다음 라운드 또는 종료
        setTimeout(() => {
            if (!state.isPlaying) return;

            winner.card = state.centerCard.slice();

            if (state.remainingDeck.length === 0) {
                finishGame(state.players, state.matchedWords, state.activeMode);
                return;
            }

            state.centerCard = state.remainingDeck.shift();
            state.roundNum += 1;
            state.roundStartedAt = Date.now();
            state.roundLocked = false;

            renderHudAndScoreboard();
            renderCurrentBoard(true, winnerId);

            if (state.activeMode === 'ai') {
                scheduleLocalAiBotsForRound();
            }
        }, 480);
    }

    // ───────────────────────────────────────────────────────────
    // 8. 온라인 멀티플레이 방 생성 / 입장 / 실시간 동기화
    // ───────────────────────────────────────────────────────────
    async function handleCreateOnlineRoom() {
        const profile = ensureStudentNameOrDefault();
        const settings = readCommonSettings();

        const btn = $('btnCreateOnlineRoom');
        btn.disabled = true;
        btn.innerHTML = '<i class="fa-solid fa-spinner fa-spin"></i> 방 생성 중...';

        try {
            const roomId = await global.DobbleMultiplayer.createRoom(profile, settings);
            state.activeMode = 'online';
            state.lastProcessedOnlineRound = -1;
            state.lastProcessedOnlineEventAt = 0;
            state.onlineHofSubmitted = false;
            global.DobbleAudio.play('click');
            toast(`방 코드 [${roomId}]가 생성되었습니다! 친구들에게 공유하세요.`, '📡');
            showScreen('screen-waiting');
        } catch (err) {
            alert(err.message || '방 생성에 실패했습니다.');
        } finally {
            btn.disabled = false;
            btn.innerHTML = '<i class="fa-solid fa-tower-broadcast"></i> 4자리 방 코드 발급 & 대기방 열기';
        }
    }

    async function handleJoinOnlineRoom() {
        const code = ($('joinRoomCodeInput').value || '').trim();
        const profile = ensureStudentNameOrDefault();

        const btn = $('btnJoinOnlineRoom');
        btn.disabled = true;
        btn.textContent = '입장 중...';

        try {
            const roomId = await global.DobbleMultiplayer.joinRoom(code, profile);
            state.activeMode = 'online';
            state.lastProcessedOnlineRound = -1;
            state.lastProcessedOnlineEventAt = 0;
            state.onlineHofSubmitted = false;
            global.DobbleAudio.play('click');
            toast(`방 [${roomId}]에 입장했습니다!`, '🎉');
            showScreen('screen-waiting');
        } catch (err) {
            alert(err.message || '방 입장에 실패했습니다.');
        } finally {
            btn.disabled = false;
            btn.textContent = '입장하기';
        }
    }

    function onOnlineRoomStateUpdate(room) {
        if (!room || room.deleted) {
            clearAllAiTimers();
            state.isPlaying = false;
            state.activeMode = null;
            toast('방이 종료되어 로비로 이동합니다.', 'ℹ️');
            showScreen('screen-home');
            return;
        }

        const players = Object.values(room.players || {}).sort((a, b) => a.seatIndex - b.seatIndex);
        state.settings = room.settings || readCommonSettings();
        state.players = players;

        if (room.status === 'waiting') {
            clearAllAiTimers();
            state.isPlaying = false;
            state.lastProcessedOnlineRound = -1;
            state.lastProcessedOnlineEventAt = 0;
            state.onlineHofSubmitted = false;
            showScreen('screen-waiting');
            renderWaitingRoom(room, players);
            return;
        }

        if (room.status === 'playing') {
            state.activeMode = 'online';
            state.isPlaying = true;
            state.deckSymbols = room.deckSymbols || [];
            state.centerCard = room.centerCard || [];
            state.remainingDeck = (room.remainingDeck || []).map(item => item.c || item);
            state.roundNum = room.roundNum || 1;
            state.totalRoundsActual = room.totalRoundsActual || 15;
            state.roundStartedAt = room.roundStartedAt || Date.now();
            state.matchedWords = room.matchedWords || [];

            showScreen('screen-game');
            setupArenaVisibility('online');

            const isNewRound = (state.lastProcessedOnlineRound !== state.roundNum);
            const ev = room.lastEvent;
            let animateWinnerId = null;

            if (ev && ev.at && ev.at !== state.lastProcessedOnlineEventAt) {
                state.lastProcessedOnlineEventAt = ev.at;
                animateWinnerId = ev.winnerId;

                const isMyWin = (ev.winnerId === global.DobbleMultiplayer.myPlayerId);
                global.DobbleAudio.play(isMyWin ? 'match' : 'opponent_score');
                if (ev.en) global.DobbleAudio.speakEnglish(ev.en);

                const comboStr = ev.combo >= 2 ? ` <span class="text-amber-300">🔥${ev.combo}콤보!</span>` : '';
                setFeedbackHtml(`
                    <span class="${isMyWin ? 'text-emerald-300' : 'text-sky-300'}">${ev.winnerAvatar || '🎉'} ${escapeHtml(ev.winnerName)} 획득!</span>
                    <span class="mx-1.5 px-2 py-0.5 rounded-lg bg-amber-400/20 border border-amber-400/50 text-amber-200">
                        ${ev.emoji || '✨'} ${escapeHtml(ev.en)} (${escapeHtml(ev.kr)})
                    </span>
                    <span class="text-amber-300">+${ev.points}점</span>${comboStr}
                `);
            } else if (state.lastProcessedOnlineRound === -1) {
                global.DobbleAudio.play('go');
                setFeedbackHtml('게임 시작! 중앙 카드와 내 카드의 <strong class="text-amber-300">공통 심볼 1개</strong>를 찾으세요!');
            }

            renderHudAndScoreboard();

            if (isNewRound) {
                state.lastProcessedOnlineRound = state.roundNum;
                state.roundLocked = false;
                renderCurrentBoard(true, animateWinnerId);
                // 호스트라면 방에 있는 AI 봇 반응 타이머 가동!
                if (global.DobbleMultiplayer.isHost) {
                    scheduleOnlineAiBotsForRound(room);
                }
            }
            return;
        }

        if (room.status === 'ended') {
            clearAllAiTimers();
            state.isPlaying = false;
            const ev = room.lastEvent;
            if (ev && ev.at && ev.at !== state.lastProcessedOnlineEventAt) {
                state.lastProcessedOnlineEventAt = ev.at;
                if (ev.en) global.DobbleAudio.speakEnglish(ev.en);
            }
            finishGame(players, room.matchedWords || [], 'online');
        }
    }

    function renderWaitingRoom(room, players) {
        $('waitingRoomCode').textContent = room.roomId || '----';
        $('waitingPlayerCountBadge').textContent = `${players.length} / 4명`;

        const s = room.settings || {};
        const gradeLabel = s.grade === 'all' ? '3~6학년 전체' : (s.grade === 'custom' ? '교사 맞춤 단어장' : `${s.grade}학년`);
        const roundsLabel = Number(s.totalRounds) === 0 ? '전체 덱' : `${s.totalRounds}장`;
        $('waitingRoomSettingsSummary').innerHTML = `
            <span class="px-3 py-1 rounded-full bg-slate-800 border border-slate-700 text-amber-300 font-bold">${DISPLAY_MODE_LABELS[s.displayMode] || '🎯 그림+영단어'}</span>
            <span class="px-3 py-1 rounded-full bg-slate-800 border border-slate-700 text-sky-300 font-bold">🔵 ${s.cardSize || 6}개 심볼</span>
            <span class="px-3 py-1 rounded-full bg-slate-800 border border-slate-700 text-emerald-300 font-bold">📚 ${gradeLabel}</span>
            <span class="px-3 py-1 rounded-full bg-slate-800 border border-slate-700 text-purple-300 font-bold">🃏 ${roundsLabel}</span>
        `;

        const isHost = global.DobbleMultiplayer.isHost;
        $('hostWaitingAiControls').classList.toggle('hidden', !isHost);
        $('waitingHostStartWrap').classList.toggle('hidden', !isHost);
        $('waitingGuestHint').classList.toggle('hidden', isHost);

        if (isHost) {
            $('waitingAiDifficultySelect').value = s.aiDifficulty || 'normal';
            $('btnAddAiToWaitingRoom').disabled = (players.length >= 4);
            $('btnStartOnlineGame').disabled = (players.length < 2);
        }

        const grid = $('waitingSeatsGrid');
        grid.innerHTML = '';

        for (let seat = 0; seat < 4; seat++) {
            const occupant = players.find(p => p.seatIndex === seat);
            const sc = SEAT_COLORS[seat];
            const card = document.createElement('div');

            if (occupant) {
                const isMe = (occupant.id === global.DobbleMultiplayer.myPlayerId);
                card.className = `p-4 rounded-2xl bg-slate-900 border-2 ${isMe ? 'border-amber-400' : sc.border} flex flex-col items-center text-center gap-2 relative`;
                card.innerHTML = `
                    ${isHost && !occupant.isHost ? `<button type="button" data-kick-id="${occupant.id}" class="absolute top-2 right-2 w-6 h-6 rounded-full bg-slate-800 hover:bg-rose-500 text-slate-400 hover:text-white text-xs font-black flex items-center justify-center cursor-pointer" title="내보내기/제거">&times;</button>` : ''}
                    <div class="text-4xl">${occupant.avatar || SEAT_AVATARS[seat]}</div>
                    <div class="font-black text-sm text-white truncate max-w-full">${escapeHtml(occupant.name)}</div>
                    <div class="flex items-center gap-1 flex-wrap justify-center">
                        ${occupant.isHost ? '<span class="px-2 py-0.5 rounded-full bg-amber-400 text-slate-950 text-[10px] font-black">👑 방장</span>' : ''}
                        ${occupant.isAI ? '<span class="px-2 py-0.5 rounded-full bg-indigo-500/30 text-indigo-200 border border-indigo-400/40 text-[10px] font-black">🤖 컴퓨터 AI</span>' : ''}
                        ${!occupant.isHost && !occupant.isAI ? '<span class="px-2 py-0.5 rounded-full bg-emerald-500/20 text-emerald-300 text-[10px] font-bold">준비 완료</span>' : ''}
                    </div>
                `;
                const kickBtn = card.querySelector('[data-kick-id]');
                if (kickBtn) {
                    kickBtn.addEventListener('click', () => {
                        global.DobbleMultiplayer.removePlayerFromRoom(occupant.id);
                    });
                }
            } else {
                card.className = 'p-4 rounded-2xl bg-slate-950/60 border-2 border-dashed border-slate-700 flex flex-col items-center justify-center text-center gap-1.5 min-h-[136px] text-slate-500';
                card.innerHTML = `
                    <span class="text-2xl opacity-50">🪑</span>
                    <span class="text-xs font-bold">좌석 ${seat + 1} (빈 자리)</span>
                    <span class="text-[10px]">친구 대기 중 또는 AI 추가</span>
                `;
            }

            grid.appendChild(card);
        }
    }

    // ───────────────────────────────────────────────────────────
    // 9. 결과 시상식, 단어 복습 & 명예의 전당 등록
    // ───────────────────────────────────────────────────────────
    async function finishGame(players, matchedWords, mode) {
        clearAllAiTimers();
        state.isPlaying = false;
        showScreen('screen-result');
        global.DobbleAudio.play('victory');

        if (typeof global.confetti === 'function') {
            try {
                global.confetti({ particleCount: 90, spread: 75, origin: { y: 0.6 } });
                setTimeout(() => global.confetti({ particleCount: 55, spread: 95, origin: { y: 0.55 } }), 350);
            } catch (e) {}
        }

        // 카드 획득 수 우선, 동률 시 총점 순으로 정렬
        const ranked = players.slice().sort((a, b) => {
            if ((b.cardsWon || 0) !== (a.cardsWon || 0)) return (b.cardsWon || 0) - (a.cardsWon || 0);
            return (b.score || 0) - (a.score || 0);
        });

        const winner = ranked[0];
        const myId = (mode === 'online') ? global.DobbleMultiplayer.myPlayerId : 'human_0';
        const me = ranked.find(p => p.id === myId);
        const didIWin = (mode !== 'local' && me && winner && winner.id === me.id);

        $('resultTrophyEmoji').textContent = (mode === 'local' || didIWin) ? '🏆' : '👏';
        $('resultHeadline').textContent = winner
            ? `${winner.avatar || '🥇'} ${winner.name} 우승!`
            : '경기 종료!';
        $('resultSubtext').textContent = mode === 'local'
            ? `총 ${state.totalRoundsActual}라운드 한 화면 대결 완료! 모두 수고했어요!`
            : (didIWin
                ? `축하합니다! ${winner.cardsWon}장 획득 · ${winner.score.toLocaleString()}점으로 1위를 차지했어요!`
                : `아쉬워요! ${me ? `${me.cardsWon}장 · ${me.score.toLocaleString()}점` : ''} 기록을 세웠습니다. 다시 도전해 보세요!`);

        const medals = ['🥇 1위', '🥈 2위', '🥉 3위', '4위'];
        const listEl = $('resultRankingsList');
        listEl.innerHTML = '';

        ranked.forEach((p, idx) => {
            const avgSec = p.cardsWon > 0 ? ((p.totalReactionMs || 0) / p.cardsWon / 1000).toFixed(2) : '-';
            const isFirst = idx === 0;
            const row = document.createElement('div');
            row.className = `p-3.5 rounded-2xl border-2 flex items-center justify-between gap-2 ${isFirst ? 'bg-amber-500/15 border-amber-400' : 'bg-slate-900/90 border-slate-700'}`;
            row.innerHTML = `
                <div class="flex items-center gap-2.5 min-w-0">
                    <span class="px-2 py-1 rounded-lg ${isFirst ? 'bg-amber-400 text-slate-950' : 'bg-slate-800 text-slate-300'} font-black text-xs shrink-0">${medals[idx] || (idx + 1) + '위'}</span>
                    <span class="text-2xl shrink-0">${p.avatar || '🙂'}</span>
                    <div class="min-w-0">
                        <div class="font-black text-sm text-white truncate">${escapeHtml(p.name)}</div>
                        <div class="text-[11px] text-slate-400">평균 ${avgSec}초 · 최고 ${p.bestCombo || 0}콤보</div>
                    </div>
                </div>
                <div class="text-right shrink-0">
                    <div class="text-base font-black text-amber-300">${p.cardsWon}장</div>
                    <div class="text-xs font-bold text-sky-300">${(p.score || 0).toLocaleString()}점</div>
                </div>
            `;
            listEl.appendChild(row);
        });

        // 단어 복습 칩 렌더링
        const reviewGrid = $('resultWordReviewGrid');
        reviewGrid.innerHTML = '';
        const uniqueWords = Array.isArray(matchedWords) ? matchedWords : [];
        $('reviewWordCount').textContent = `${uniqueWords.length}개 단어`;

        if (uniqueWords.length === 0) {
            reviewGrid.innerHTML = '<span class="text-xs text-slate-500">기록된 단어가 없습니다.</span>';
        } else {
            uniqueWords.forEach(w => {
                const chip = document.createElement('button');
                chip.type = 'button';
                chip.className = 'px-3 py-1.5 rounded-xl bg-slate-900 hover:bg-slate-800 border border-slate-700 hover:border-sky-400 text-xs font-bold text-slate-100 flex items-center gap-1.5 transition cursor-pointer';
                chip.innerHTML = `<span>${w.emoji || '✨'}</span><span class="text-amber-300 font-black">${escapeHtml(w.en)}</span><span class="text-slate-400">${escapeHtml(w.kr)}</span><i class="fa-solid fa-volume-high text-sky-400 text-[10px]"></i>`;
                chip.addEventListener('click', () => global.DobbleAudio.speakEnglish(w.en));
                reviewGrid.appendChild(chip);
            });
        }

        // 다시 하기 버튼 라벨 조정 (온라인 게스트는 호스트 대기 안내)
        const playAgainBtn = $('btnPlayAgain');
        if (mode === 'online' && !global.DobbleMultiplayer.isHost) {
            playAgainBtn.classList.add('hidden');
        } else {
            playAgainBtn.classList.remove('hidden');
            playAgainBtn.innerHTML = mode === 'online'
                ? '<i class="fa-solid fa-rotate-right"></i> 대기방으로 돌아가 재대결'
                : '<i class="fa-solid fa-rotate-right"></i> 다시 대결하기';
        }

        // 명예의 전당 자동 등록 (AI 대전 또는 온라인 대전에서 점수를 얻은 본인 기록)
        const hofNotice = $('resultHofNotice');
        hofNotice.classList.add('hidden');
        if ((mode === 'ai' || (mode === 'online' && !state.onlineHofSubmitted)) && me && !me.isAI && me.score > 0) {
            if (mode === 'online') state.onlineHofSubmitted = true;
            const profile = getStudentProfile();
            const submitName = profile.name || me.name;
            if (submitName && submitName !== '도전자') {
                const avgReactionMs = me.cardsWon > 0 ? Math.round((me.totalReactionMs || 0) / me.cardsWon) : 0;
                const saved = await global.DobbleMultiplayer.submitHallOfFame({
                    name: submitName,
                    school: profile.school,
                    grade: profile.grade,
                    classNum: profile.classNum,
                    studentNum: profile.studentNum,
                    mode,
                    cardSize: state.settings.cardSize,
                    displayMode: state.settings.displayMode,
                    cardsWon: me.cardsWon,
                    score: me.score,
                    bestCombo: me.bestCombo || 0,
                    avgReactionMs,
                    wonMatch: didIWin
                });
                if (saved) hofNotice.classList.remove('hidden');
            }
        }
    }

    // ───────────────────────────────────────────────────────────
    // 10. 명예의 전당 렌더링 (로비 + 교사 모드)
    // ───────────────────────────────────────────────────────────
    function renderHallOfFame() {
        const badge = $('hofSyncBadge');
        if (badge) {
            badge.innerHTML = state.hofCloudConnected
                ? '<span class="w-1.5 h-1.5 rounded-full bg-emerald-400 animate-pulse"></span> LIVE'
                : '<span class="w-1.5 h-1.5 rounded-full bg-amber-400"></span> 로컬';
        }

        const filtered = state.hofRecords.filter(r => {
            if (state.hofFilter === 'all') return true;
            return r.displayMode === state.hofFilter;
        });

        const ranked = global.WaurimalRank
            ? global.WaurimalRank.compute(filtered, 'score').slice(0, 10)
            : filtered.slice().sort((a, b) => (b.score || 0) - (a.score || 0)).slice(0, 10);

        const container = $('hofListContainer');
        if (!container) return;

        if (ranked.length === 0) {
            container.innerHTML = `
                <div class="text-center py-10 px-4 rounded-2xl bg-slate-900/70 border border-dashed border-slate-700 space-y-2">
                    <div class="text-3xl">🎯</div>
                    <div class="text-xs font-bold text-slate-300">아직 등록된 기록이 없습니다!</div>
                    <div class="text-[11px] text-slate-500">상단에서 이름을 저장하고 도블 첫 1위에 도전해 보세요!</div>
                </div>
            `;
            return;
        }

        container.innerHTML = '';
        ranked.forEach((rec, idx) => {
            const rankNum = rec.rank || (idx + 1);
            const masked = global.WaurimalMask ? global.WaurimalMask.maskName(rec.name) : rec.name;
            const medal = rankNum === 1 ? '🥇' : (rankNum === 2 ? '🥈' : (rankNum === 3 ? '🥉' : `${rankNum}위`));
            const gradeTag = rec.grade ? `${rec.grade}-${rec.classNum || 1}` : '';
            const modeIcon = rec.displayMode === 'en_kr' ? '🔄' : (rec.displayMode === 'word' ? '⚡' : '🎯');

            const item = document.createElement('div');
            item.className = `p-2.5 rounded-2xl border flex items-center justify-between gap-2 ${rankNum <= 3 ? 'bg-amber-500/10 border-amber-500/40' : 'bg-slate-900/80 border-slate-800'}`;
            item.innerHTML = `
                <div class="flex items-center gap-2.5 min-w-0">
                    <span class="w-8 text-center font-black text-sm shrink-0 ${rankNum === 1 ? 'text-amber-300' : 'text-slate-300'}">${medal}</span>
                    <div class="min-w-0">
                        <div class="text-xs font-black text-white truncate flex items-center gap-1.5">
                            <span>${gradeTag ? `[${escapeHtml(gradeTag)}] ` : ''}${escapeHtml(masked)}</span>
                            <span class="text-[10px] px-1.5 py-0.2 rounded bg-slate-800 text-slate-300 font-bold">${modeIcon} ${rec.cardSize || 6}심볼</span>
                        </div>
                        <div class="text-[10px] text-slate-400">
                            ${rec.cardsWon || 0}장 획득 · 최고 ${rec.bestCombo || 0}콤보 ${rec.avgReactionMs ? `· ${(rec.avgReactionMs / 1000).toFixed(2)}초` : ''}
                        </div>
                    </div>
                </div>
                <div class="text-right shrink-0">
                    <div class="text-sm font-black text-amber-300">${Number(rec.score || 0).toLocaleString()}점</div>
                </div>
            `;
            container.appendChild(item);
        });
    }

    // ───────────────────────────────────────────────────────────
    // 11. 교사 전용 관리 모달 (WaurimalAuth 연동)
    // ───────────────────────────────────────────────────────────
    function openTeacherDialog() {
        const dialog = $('teacherDialog');
        const isAuthed = global.WaurimalAuth && global.WaurimalAuth.isAuthenticated();
        $('teacherAuthView').classList.toggle('hidden', isAuthed);
        $('teacherPanelView').classList.toggle('hidden', !isAuthed);
        if (isAuthed) {
            renderTeacherPanelData();
        } else {
            $('teacherPwInput').value = '';
        }
        dialog.showModal();
        if (!isAuthed) setTimeout(() => $('teacherPwInput').focus(), 80);
    }

    function renderTeacherPanelData() {
        // 1) 명예의 전당 기록 목록 (실명 조회 + 개별 삭제)
        const listEl = $('teacherHofList');
        listEl.innerHTML = '';
        if (state.hofRecords.length === 0) {
            listEl.innerHTML = '<div class="text-center py-4 text-slate-500">저장된 기록이 없습니다.</div>';
        } else {
            state.hofRecords.slice(0, 40).forEach((r, idx) => {
                const row = document.createElement('div');
                row.className = 'flex items-center justify-between gap-2 p-2 rounded-xl bg-slate-900 border border-slate-800';
                row.innerHTML = `
                    <div class="truncate">
                        <span class="text-amber-300 font-black mr-1">${idx + 1}.</span>
                        <span class="text-white font-bold">${escapeHtml(r.grade || '')}-${escapeHtml(r.classNum || '')} ${escapeHtml(r.name)}</span>
                        <span class="text-slate-400 ml-1">${Number(r.score || 0).toLocaleString()}점 (${r.cardsWon || 0}장)</span>
                    </div>
                    <button type="button" class="px-2 py-1 rounded-lg bg-rose-500/20 hover:bg-rose-500 text-rose-300 hover:text-white text-[11px] font-bold cursor-pointer shrink-0">삭제</button>
                `;
                row.querySelector('button').addEventListener('click', async () => {
                    if (confirm(`"${r.name}" 학생의 기록을 삭제할까요?`)) {
                        await global.DobbleMultiplayer.deleteHofRecord(r.docId);
                        renderTeacherPanelData();
                        toast('기록이 삭제되었습니다.', '🗑️');
                    }
                });
                listEl.appendChild(row);
            });
        }

        // 2) 교사 맞춤 단어장 불러오기
        const custom = global.DobbleDeck.getCustomWords();
        $('teacherCustomWordsInput').value = custom
            .map(w => `${w.en},${w.kr}${w.emoji ? ',' + w.emoji : ''}`)
            .join('\n');
    }

    function exportHofCsv() {
        if (!state.hofRecords.length) {
            toast('내보낼 기록이 없습니다.', 'ℹ️');
            return;
        }
        const header = ['순위', '학교', '학년', '반', '번호', '이름', '유형', '심볼수', '획득카드', '점수', '최고콤보', '평균반응(초)'];
        const rows = state.hofRecords.map((r, i) => [
            i + 1,
            r.school || '',
            r.grade || '',
            r.classNum || '',
            r.studentNum || '',
            r.name || '',
            r.displayMode || '',
            r.cardSize || 6,
            r.cardsWon || 0,
            r.score || 0,
            r.bestCombo || 0,
            r.avgReactionMs ? (r.avgReactionMs / 1000).toFixed(2) : ''
        ]);
        const csv = '\uFEFF' + [header, ...rows].map(line => line.map(v => `"${String(v).replace(/"/g, '""')}"`).join(',')).join('\n');
        const blob = new Blob([csv], { type: 'text/csv;charset=utf-8;' });
        const url = URL.createObjectURL(blob);
        const a = document.createElement('a');
        a.href = url;
        a.download = `waurimal_dobble_records_${new Date().toISOString().slice(0, 10)}.csv`;
        a.click();
        URL.revokeObjectURL(url);
        toast('명예의 전당 CSV 파일이 저장되었습니다.', '📥');
    }

    // ───────────────────────────────────────────────────────────
    // 12. 이벤트 바인딩 & 초기화
    // ───────────────────────────────────────────────────────────
    function quitToLobby() {
        clearAllAiTimers();
        state.isPlaying = false;
        if (state.activeMode === 'online' || global.DobbleMultiplayer.currentRoomId) {
            global.DobbleMultiplayer.leaveRoom();
        }
        state.activeMode = null;
        showScreen('screen-home');
    }

    function bindEvents() {
        // 학생 로그인 바
        $('btnSaveStudentProfile').addEventListener('click', saveTopStudentProfile);
        $('globalStudentNameInput').addEventListener('keydown', (e) => {
            if (e.key === 'Enter') saveTopStudentProfile();
        });
        window.addEventListener('waurimal_student_updated', syncProfileInputsFromSSO);

        // 상단 헤더 버튼
        $('btnHeaderHome').addEventListener('click', () => {
            global.DobbleAudio.play('click');
            if (state.isPlaying && !confirm('진행 중인 게임을 종료하고 로비로 돌아갈까요?')) return;
            quitToLobby();
        });

        $('btnToggleTTS').addEventListener('click', () => {
            const on = global.DobbleAudio.toggleTTS();
            $('ttsStatusLabel').textContent = on ? '발음 ON' : '발음 OFF';
            toast(on ? '영어 원어민 발음이 켜졌습니다.' : '영어 원어민 발음이 꺼졌습니다.', on ? '🔊' : '🔇');
        });
        $('ttsStatusLabel').textContent = global.DobbleAudio.ttsEnabled ? '발음 ON' : '발음 OFF';

        const openRules = () => {
            global.DobbleAudio.play('click');
            $('ruleDialog').showModal();
        };
        $('btnOpenRules').addEventListener('click', openRules);
        $('btnHomeRules').addEventListener('click', openRules);

        $('btnOpenTeacherHeader').addEventListener('click', openTeacherDialog);
        $('btnHomeTeacher').addEventListener('click', openTeacherDialog);

        // Dialog 닫기 & 배경 클릭 닫기
        document.querySelectorAll('[data-close-dialog]').forEach(btn => {
            btn.addEventListener('click', () => {
                const dlg = $(btn.dataset.closeDialog);
                if (dlg && dlg.open) dlg.close();
            });
        });
        ['ruleDialog', 'teacherDialog'].forEach(id => {
            const dlg = $(id);
            dlg.addEventListener('click', (e) => {
                if (e.target === dlg) dlg.close();
            });
        });

        // 모드 탭 전환
        document.querySelectorAll('.mode-tab-btn').forEach(btn => {
            btn.addEventListener('click', () => selectLobbyMode(btn.dataset.mode));
        });

        // 로컬 인원 선택 (2 / 3 / 4인)
        document.querySelectorAll('.local-cnt-btn').forEach(btn => {
            btn.addEventListener('click', () => {
                state.localPlayerCount = Number(btn.dataset.count) || 4;
                document.querySelectorAll('.local-cnt-btn').forEach(b => {
                    const active = Number(b.dataset.count) === state.localPlayerCount;
                    b.className = active
                        ? 'local-cnt-btn px-3 py-1 rounded-lg bg-sky-500 text-slate-950 text-xs font-black border border-sky-300 cursor-pointer'
                        : 'local-cnt-btn px-3 py-1 rounded-lg bg-slate-800 text-slate-300 text-xs font-bold border border-slate-700 cursor-pointer';
                });
                renderLocalPlayerNameInputs();
                if (state.selectedMode === 'local') {
                    $('startMainBtnText').textContent = `한 화면 ${state.localPlayerCount}인 동시 대결 시작하기 🚀`;
                }
            });
        });

        // 메인 시작 버튼 (AI / 한 화면 로컬)
        $('btnStartMainGame').addEventListener('click', () => {
            global.DobbleAudio.play('click');
            if (state.selectedMode === 'ai') {
                startOfflineGame('ai');
            } else if (state.selectedMode === 'local') {
                startOfflineGame('local');
            }
        });

        // 온라인 방 생성 / 입장
        $('btnCreateOnlineRoom').addEventListener('click', handleCreateOnlineRoom);
        $('btnJoinOnlineRoom').addEventListener('click', handleJoinOnlineRoom);
        $('joinRoomCodeInput').addEventListener('keydown', (e) => {
            if (e.key === 'Enter') handleJoinOnlineRoom();
        });

        // 대기방 컨트롤
        $('btnCopyCode').addEventListener('click', async () => {
            const code = $('waitingRoomCode').textContent.trim();
            try {
                await navigator.clipboard.writeText(code);
                toast(`방 코드 [${code}]가 복사되었습니다!`, '📋');
            } catch (e) {
                toast(`방 코드: ${code}`, '📋');
            }
        });

        $('btnAddAiToWaitingRoom').addEventListener('click', async () => {
            global.DobbleAudio.play('click');
            const ok = await global.DobbleMultiplayer.addAiBotToRoom();
            if (ok) toast('빈 자리에 컴퓨터 AI 선수가 참가했습니다!', '🤖');
        });

        $('waitingAiDifficultySelect').addEventListener('change', (e) => {
            global.DobbleMultiplayer.updateRoomAiDifficulty(e.target.value);
        });

        $('btnStartOnlineGame').addEventListener('click', async () => {
            try {
                await global.DobbleMultiplayer.startOnlineGame();
            } catch (err) {
                alert(err.message || '게임을 시작할 수 없습니다.');
            }
        });

        $('btnLeaveWaitingRoom').addEventListener('click', () => {
            global.DobbleAudio.play('click');
            quitToLobby();
        });

        // 인게임 나가기
        $('btnQuitGame').addEventListener('click', () => {
            if (confirm('현재 게임을 종료하고 로비로 돌아갈까요?')) {
                quitToLobby();
            }
        });

        // 결과 화면 버튼
        $('btnPlayAgain').addEventListener('click', async () => {
            global.DobbleAudio.play('click');
            if (state.activeMode === 'online') {
                await global.DobbleMultiplayer.returnToWaitingRoom();
            } else if (state.activeMode === 'ai' || state.activeMode === 'local') {
                startOfflineGame(state.activeMode);
            }
        });

        $('btnBackToLobby').addEventListener('click', () => {
            global.DobbleAudio.play('click');
            quitToLobby();
        });

        // 명예의 전당 필터
        document.querySelectorAll('.hof-filter-btn').forEach(btn => {
            btn.addEventListener('click', () => {
                state.hofFilter = btn.dataset.hofFilter || 'all';
                document.querySelectorAll('.hof-filter-btn').forEach(b => {
                    const active = b.dataset.hofFilter === state.hofFilter;
                    b.className = active
                        ? 'hof-filter-btn px-2.5 py-1 rounded-full bg-amber-400 text-slate-950 font-black cursor-pointer'
                        : 'hof-filter-btn px-2.5 py-1 rounded-full bg-slate-800 text-slate-300 font-bold cursor-pointer';
                });
                renderHallOfFame();
            });
        });

        // 교사 모드 이벤트
        const doTeacherLogin = () => {
            const pw = $('teacherPwInput').value.trim();
            const ok = global.WaurimalAuth ? global.WaurimalAuth.authenticate(pw) : (pw === '4657');
            if (ok) {
                $('teacherAuthView').classList.add('hidden');
                $('teacherPanelView').classList.remove('hidden');
                renderTeacherPanelData();
                toast('교사 모드로 인증되었습니다.', '🔓');
            } else {
                alert('비밀번호가 올바르지 않습니다.');
                $('teacherPwInput').value = '';
                $('teacherPwInput').focus();
            }
        };
        $('btnTeacherLogin').addEventListener('click', doTeacherLogin);
        $('teacherPwInput').addEventListener('keydown', (e) => {
            if (e.key === 'Enter') doTeacherLogin();
        });

        $('btnExportHofCsv').addEventListener('click', exportHofCsv);

        $('btnResetAllHof').addEventListener('click', async () => {
            if (!confirm('명예의 전당에 저장된 모든 기록을 영구 삭제할까요?')) return;
            await global.DobbleMultiplayer.resetAllHofRecords();
            renderTeacherPanelData();
            toast('명예의 전당 기록이 초기화되었습니다.', '🗑️');
        });

        $('btnSaveCustomWords').addEventListener('click', () => {
            const raw = $('teacherCustomWordsInput').value || '';
            const parsed = [];
            raw.split(/\r?\n/).forEach(line => {
                const parts = line.split(',').map(s => s.trim());
                if (parts.length >= 2 && parts[0] && parts[1]) {
                    parsed.push({ en: parts[0], kr: parts[1], emoji: parts[2] || '' });
                }
            });
            global.DobbleDeck.saveCustomWords(parsed);
            toast(`교사 맞춤 단어장 ${parsed.length}개 단어가 저장되었습니다!`, '📝');
        });
    }

    function init() {
        // Waurimal GNB 교사 모드 전역 훅 등록
        global.openCurriculumAdmin = openTeacherDialog;
        global.openTeacherMode = openTeacherDialog;

        bindEvents();
        syncProfileInputsFromSSO();
        renderLocalPlayerNameInputs();

        // 멀티플레이 방 콜백 및 명예의 전당 구독
        global.DobbleMultiplayer.onRoomChange = onOnlineRoomStateUpdate;
        global.DobbleMultiplayer.subscribeHallOfFame((records, isCloud) => {
            state.hofRecords = records || [];
            state.hofCloudConnected = Boolean(isCloud);
            renderHallOfFame();
        });

        // URL ?room=1234 파라미터 감지 시 온라인 탭 자동 선택
        const params = new URLSearchParams(window.location.search);
        const roomParam = params.get('room');
        if (roomParam && /^\d{4}$/.test(roomParam)) {
            selectLobbyMode('online');
            $('joinRoomCodeInput').value = roomParam;
        }
    }

    if (document.readyState === 'loading') {
        document.addEventListener('DOMContentLoaded', init);
    } else {
        init();
    }
})(window);
