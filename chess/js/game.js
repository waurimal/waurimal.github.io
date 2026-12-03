/**
 * 와우리말 영어 체스 (English Chess) - 메인 게임 컨트롤러
 * 2026 Eui Elementary School - Waurimal Project
 *
 * 핵심 규칙:
 * - 일반 빈 칸 이동은 체스 그대로 바로 이동
 * - 상대 말을 잡을 때(앙파상 포함)에만 영어 퀴즈 출제
 * - 정답 시 잡기 성공 + 원어민 발음 재생 + 점수 획득
 * - 오답/시간 초과 시 해당 칸 방어막(🛡️) 활성화 → 이번 턴엔 다른 곳에 말을 놓아야 함!
 */
(function (global) {
    'use strict';

    const QUIZ_MODE_LABELS = {
        en_to_kr: '영단어→뜻',
        kr_to_en: '뜻→영단어',
        mixed: '종합 믹스'
    };

    const DIFFICULTY_LABELS = {
        easy: '순한맛(입문)',
        normal: '보통맛(표준)',
        hard: '매운맛(고수)'
    };

    const GRADE_LABELS = {
        all: '전체(3~6학년)',
        '3': '3학년',
        '4': '4학년',
        '5': '5학년',
        '6': '6학년',
        custom: '교사 맞춤'
    };

    const state = {
        selectedMode: 'ai', // 'ai' | 'online' | 'local'
        hofFilter: 'all',
        hofRecords: [],
        hofCloudConnected: false,

        // 인게임 상태
        activeMode: null, // 'ai' | 'online' | 'local'
        isPlaying: false,
        gameOver: false,
        engine: null,
        settings: null,
        humanColor: 'w', // AI/Online 모드에서 내 색깔
        boardFlipped: false,
        players: {
            w: { name: '백 플레이어', avatar: '♔', isAI: false, quizCorrect: 0, quizWrong: 0, streak: 0, bestStreak: 0 },
            b: { name: '흑 플레이어', avatar: '♚', isAI: false, quizCorrect: 0, quizWrong: 0, streak: 0, bestStreak: 0 }
        },
        selectedSq: null, // { r, c }
        legalMovesForSelected: [],
        blockedTargetSquares: new Set(), // 이번 턴에 오답으로 잡기가 막힌 타깃 칸 키 ("r,c")
        moveLog: [], // [{ num, color, san, quizWord, isCapture }]
        reviewWords: [], // [{ en, kr, correct }]

        // 퀴즈 상태
        quizActive: false,
        quizTimerId: null,
        quizDeadline: 0,
        quizPendingMove: null,
        quizCurrentQuestion: null,
        quizAnswered: false,

        // 프로모션 대기 상태
        promoPendingMove: null,
        promoPendingQuizMeta: null,

        // AI & 온라인 보조 상태
        aiThinking: false,
        aiTimerId: null,
        lastOnlineMoveCount: -1,
        lastOnlineEventAt: 0,
        onlineHofSubmitted: false
    };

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

    function toast(msg, icon = '♟️') {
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
        if ($('globalStudentNameInput') && p.name) {
            $('globalStudentNameInput').value = p.name;
            if ($('localWhiteNameInput') && $('localWhiteNameInput').value === '백 플레이어') {
                $('localWhiteNameInput').value = p.name;
            }
        }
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
        const chip = document.getElementById('w-btn-student-profile');
        const chipName = document.getElementById('w-student-chip-name');
        if (chip && chipName && global.WaurimalStudent) {
            chip.classList.remove('empty');
            chipName.innerText = global.WaurimalStudent.getDisplayText(profile);
        }
        if ($('localWhiteNameInput')) {
            $('localWhiteNameInput').value = profile.name;
        }
        global.ChessAudio.play('click');
        toast(`${profile.grade}학년 ${profile.classNum}반 ${profile.name} 학생 로그인 완료!`, '✨');
        return true;
    }

    function ensureStudentProfile() {
        const p = getStudentProfile();
        if (p.name && !(global.WaurimalProfanity && global.WaurimalProfanity.check(p.name))) {
            return p;
        }
        return Object.assign({}, p, { name: '도전자' });
    }

    // ───────────────────────────────────────────────────────────
    // 2. 로비 모드 탭 & 설정 읽기
    // ───────────────────────────────────────────────────────────
    function selectLobbyMode(mode) {
        state.selectedMode = mode;
        global.ChessAudio.play('click');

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
                ? '컴퓨터(AI)와 영어 체스 시작하기 ♟️'
                : '한 화면 1:1 영어 체스 시작하기 ♟️';
        }
    }

    function readCommonSettings() {
        return {
            quizMode: $('quizModeSelect').value || 'en_to_kr',
            grade: $('gradeSelect').value || 'all',
            boardTheme: $('boardThemeSelect').value || 'classic',
            quizTimeLimit: Number($('quizTimeLimitSelect').value) || 20,
            aiDifficulty: $('aiDifficultySelect').value || 'normal',
            playerColorChoice: $('playerColorSelect').value || 'w',
            localAutoFlip: Boolean($('localAutoFlipCheck') && $('localAutoFlipCheck').checked)
        };
    }

    // ───────────────────────────────────────────────────────────
    // 3. 오프라인 대국 시작 (컴퓨터 AI / 한 화면 로컬 1:1)
    // ───────────────────────────────────────────────────────────
    function clearTimers() {
        if (state.aiTimerId) {
            clearTimeout(state.aiTimerId);
            state.aiTimerId = null;
        }
        if (state.quizTimerId) {
            clearInterval(state.quizTimerId);
            state.quizTimerId = null;
        }
    }

    function startOfflineGame(mode) {
        clearTimers();
        const settings = readCommonSettings();
        const profile = ensureStudentProfile();

        state.activeMode = mode;
        state.settings = settings;
        state.engine = new global.ChessEngine();
        global.ChessQuiz.resetSession();

        state.isPlaying = true;
        state.gameOver = false;
        state.selectedSq = null;
        state.legalMovesForSelected = [];
        state.blockedTargetSquares = new Set();
        state.moveLog = [];
        state.reviewWords = [];
        state.quizActive = false;
        state.aiThinking = false;
        state.onlineHofSubmitted = false;

        if (mode === 'ai') {
            let myCol = settings.playerColorChoice;
            if (myCol === 'random') myCol = Math.random() < 0.5 ? 'w' : 'b';
            state.humanColor = myCol;
            state.boardFlipped = (myCol === 'b');

            const aiName = `AI 체스봇 (${DIFFICULTY_LABELS[settings.aiDifficulty] || '보통맛'})`;
            state.players = {
                w: myCol === 'w'
                    ? { name: profile.name, avatar: '♔', isAI: false, quizCorrect: 0, quizWrong: 0, streak: 0, bestStreak: 0 }
                    : { name: aiName, avatar: '🤖', isAI: true, quizCorrect: 0, quizWrong: 0, streak: 0, bestStreak: 0 },
                b: myCol === 'b'
                    ? { name: profile.name, avatar: '♚', isAI: false, quizCorrect: 0, quizWrong: 0, streak: 0, bestStreak: 0 }
                    : { name: aiName, avatar: '🤖', isAI: true, quizCorrect: 0, quizWrong: 0, streak: 0, bestStreak: 0 }
            };
        } else {
            // 한 화면 1:1 로컬 대결
            const wName = ($('localWhiteNameInput').value || '').trim() || profile.name || '백 플레이어';
            const bName = ($('localBlackNameInput').value || '').trim() || '흑 플레이어';
            state.humanColor = 'w';
            state.boardFlipped = false;
            state.players = {
                w: { name: wName, avatar: '♔', isAI: false, quizCorrect: 0, quizWrong: 0, streak: 0, bestStreak: 0 },
                b: { name: bName, avatar: '♚', isAI: false, quizCorrect: 0, quizWrong: 0, streak: 0, bestStreak: 0 }
            };
        }

        $('chessBoardShell').dataset.theme = settings.boardTheme;
        $('btnUndoMove').classList.remove('hidden');
        $('blockedTurnAlert').classList.add('hidden');
        $('hudQuizSettingBadge').textContent = `${GRADE_LABELS[settings.grade] || '전체'} · ${QUIZ_MODE_LABELS[settings.quizMode] || '영단어→뜻'}`;

        showScreen('screen-game');
        renderAllInGame();
        global.ChessAudio.play('move');

        if (mode === 'ai' && state.engine.turn !== state.humanColor) {
            scheduleAiTurn();
        }
    }

    // ───────────────────────────────────────────────────────────
    // 4. 체스판 & 플레이어 UI 렌더링
    // ───────────────────────────────────────────────────────────
    function isHumanTurnNow() {
        if (!state.isPlaying || state.gameOver || state.quizActive || state.aiThinking) return false;
        if (state.activeMode === 'local') return true;
        if (state.activeMode === 'ai') return state.engine.turn === state.humanColor;
        if (state.activeMode === 'online') return state.engine.turn === global.ChessMultiplayer.myColor;
        return false;
    }

    function renderAllInGame() {
        if (!state.engine) return;
        renderBoard();
        renderHudAndPlayers();
        renderMoveLog();
        renderQuizStats();
    }

    function renderBoard() {
        const boardEl = $('chessBoard');
        if (!boardEl || !state.engine) return;
        boardEl.innerHTML = '';

        const flipped = state.boardFlipped;
        const turn = state.engine.turn;
        const inCheck = state.engine.isInCheck(turn);
        const kingInCheck = inCheck ? state.engine.findKing(turn) : null;
        const lastMove = state.engine.lastMove;

        // 선택된 기물의 합법 이동 맵 생성
        const legalMap = new Map();
        state.legalMovesForSelected.forEach(m => {
            legalMap.set(`${m.to.r},${m.to.c}`, m);
        });

        for (let visualR = 0; visualR < 8; visualR++) {
            for (let visualC = 0; visualC < 8; visualC++) {
                const r = flipped ? (7 - visualR) : visualR;
                const c = flipped ? (7 - visualC) : visualC;
                const key = `${r},${c}`;
                const piece = state.engine.board[r][c];
                const isLight = (r + c) % 2 === 0;

                const sqBtn = document.createElement('button');
                sqBtn.type = 'button';
                sqBtn.className = `chess-square ${isLight ? 'sq-light' : 'sq-dark'}`;
                sqBtn.dataset.r = String(r);
                sqBtn.dataset.c = String(c);
                sqBtn.setAttribute('aria-label', `${global.ChessMeta.sqToCoord(r, c)}${piece ? ` ${piece.color === 'w' ? '백' : '흑'} ${global.ChessMeta.PIECE_META[piece.type].kr}` : ''}`);

                if (lastMove && ((lastMove.from.r === r && lastMove.from.c === c) || (lastMove.to.r === r && lastMove.to.c === c))) {
                    sqBtn.classList.add('sq-last-move');
                }
                if (lastMove && lastMove.to.r === r && lastMove.to.c === c) {
                    sqBtn.classList.add('sq-move-pop');
                }
                if (state.selectedSq && state.selectedSq.r === r && state.selectedSq.c === c) {
                    sqBtn.classList.add('sq-selected');
                }
                if (kingInCheck && kingInCheck.r === r && kingInCheck.c === c) {
                    sqBtn.classList.add('sq-in-check');
                }

                const isBlocked = state.blockedTargetSquares.has(key);
                if (isBlocked) {
                    sqBtn.classList.add('sq-blocked-capture');
                }

                const legalMove = legalMap.get(key);
                if (legalMove) {
                    if (isBlocked) {
                        // 차단된 칸은 잡기 링 대신 방패 유지
                    } else if (legalMove.isCapture) {
                        sqBtn.classList.add('sq-legal-capture');
                    } else {
                        sqBtn.classList.add('sq-legal-empty');
                    }
                }

                // 좌표 라벨 (좌측 끝 열: 랭크 숫자, 하단 끝 행: 파일 알파벳)
                if (visualC === 0) {
                    const rankSpan = document.createElement('span');
                    rankSpan.className = 'sq-coord-rank';
                    rankSpan.textContent = String(8 - r);
                    sqBtn.appendChild(rankSpan);
                }
                if (visualR === 7) {
                    const fileSpan = document.createElement('span');
                    fileSpan.className = 'sq-coord-file';
                    fileSpan.textContent = global.ChessMeta.FILES[c];
                    sqBtn.appendChild(fileSpan);
                }

                // 체스 기물 SVG
                if (piece) {
                    sqBtn.insertAdjacentHTML('beforeend', global.ChessMeta.getPieceSvg(piece.type, piece.color));
                }

                // 잡기 퀴즈 뱃지 또는 방패 뱃지
                if (isBlocked) {
                    const shield = document.createElement('span');
                    shield.className = 'sq-shield-badge';
                    shield.textContent = '🛡️';
                    shield.title = '이번 턴 잡기 실패(다른 곳에 놓으세요)';
                    sqBtn.appendChild(shield);
                } else if (legalMove && legalMove.isCapture) {
                    const qBadge = document.createElement('span');
                    qBadge.className = 'sq-quiz-badge';
                    qBadge.textContent = '?';
                    qBadge.title = '상대 말 잡기 영어 퀴즈!';
                    sqBtn.appendChild(qBadge);
                }

                sqBtn.addEventListener('click', () => handleSquareClick(r, c, sqBtn));
                boardEl.appendChild(sqBtn);
            }
        }
    }

    function renderCapturedPieces(containerEl, capturedTypes, capturedPieceColor) {
        if (!containerEl) return;
        const order = { q: 1, r: 2, b: 3, n: 4, p: 5 };
        const sorted = (capturedTypes || []).slice().sort((a, b) => (order[a] || 9) - (order[b] || 9));
        if (!sorted.length) {
            containerEl.innerHTML = '<span class="text-[10px] text-slate-500">잡은 말 없음</span>';
            return;
        }
        containerEl.innerHTML = sorted
            .map(t => `<span class="captured-mini-svg inline-flex">${global.ChessMeta.getPieceSvg(t, capturedPieceColor)}</span>`)
            .join('');
    }

    function renderHudAndPlayers() {
        const turn = state.engine.turn;
        const inCheck = state.engine.isInCheck(turn);
        const turnPlayer = state.players[turn];

        $('hudTurnBadge').innerHTML = turn === 'w'
            ? `♔ 백(White) 차례 · ${escapeHtml(turnPlayer.name)}`
            : `♚ 흑(Black) 차례 · ${escapeHtml(turnPlayer.name)}`;
        $('hudTurnBadge').className = turn === 'w'
            ? 'px-3 py-1.5 rounded-xl bg-amber-500/20 border border-amber-500/50 text-amber-300 font-black text-xs sm:text-sm flex items-center gap-1.5'
            : 'px-3 py-1.5 rounded-xl bg-indigo-500/20 border border-indigo-400/50 text-indigo-200 font-black text-xs sm:text-sm flex items-center gap-1.5';

        $('hudMoveCountBadge').textContent = `${state.engine.fullMoveNumber}수째`;
        $('hudCheckBadge').classList.toggle('hidden', !inCheck);

        // 상단/하단 플레이어 매핑 (보드 방향 기준)
        const bottomColor = state.boardFlipped ? 'b' : 'w';
        const topColor = bottomColor === 'w' ? 'b' : 'w';
        const topP = state.players[topColor];
        const botP = state.players[bottomColor];
        const mat = state.engine.getMaterialAdvantage();

        $('topPlayerAvatar').textContent = topP.avatar || (topColor === 'w' ? '♔' : '♚');
        $('topPlayerName').textContent = topP.name;
        $('topPlayerRoleBadge').textContent = topColor === 'w' ? '백(White)' : '흑(Black)';
        renderCapturedPieces($('topCapturedTray'), state.engine.captured[topColor], bottomColor);
        const topAdv = topColor === 'w' ? mat.diff : -mat.diff;
        $('topMaterialAdv').textContent = topAdv > 0 ? `+${topAdv}` : '';
        $('topQuizStat').textContent = topP.isAI ? '체스 AI' : `영어 퀴즈 ${topP.quizCorrect}성공 / ${topP.quizWrong}실패`;

        $('bottomPlayerAvatar').textContent = botP.avatar || (bottomColor === 'w' ? '♔' : '♚');
        $('bottomPlayerName').textContent = botP.name;
        $('bottomPlayerRoleBadge').textContent = bottomColor === 'w' ? '백(White)' : '흑(Black)';
        renderCapturedPieces($('bottomCapturedTray'), state.engine.captured[bottomColor], topColor);
        const botAdv = bottomColor === 'w' ? mat.diff : -mat.diff;
        $('bottomMaterialAdv').textContent = botAdv > 0 ? `+${botAdv}` : '';
        $('bottomQuizStat').textContent = botP.isAI ? '체스 AI' : `영어 퀴즈 ${botP.quizCorrect}성공 / ${botP.quizWrong}실패`;

        // 현재 차례인 쪽 바 강조
        const topActive = (turn === topColor);
        $('topPlayerBar').className = `max-w-[560px] mx-auto bg-slate-900/90 border-2 rounded-2xl px-3.5 py-2.5 flex items-center justify-between gap-2 transition-all ${topActive ? 'border-amber-400 shadow-lg shadow-amber-900/25' : 'border-slate-700/80 opacity-80'}`;
        $('bottomPlayerBar').className = `max-w-[560px] mx-auto bg-slate-900/90 border-2 rounded-2xl px-3.5 py-2.5 flex items-center justify-between gap-2 transition-all ${!topActive ? 'border-amber-400 shadow-lg shadow-amber-900/25' : 'border-slate-700/80 opacity-80'}`;

        // 기본 상태 안내 배너 갱신
        if (state.aiThinking) {
            $('hudStatusBanner').innerHTML = `<span class="text-amber-300 animate-pulse">🤖 컴퓨터 AI가 다음 수를 생각하고 있습니다...</span>`;
        } else if (state.blockedTargetSquares.size > 0) {
            $('hudStatusBanner').innerHTML = `<span class="text-rose-300">🛡️ 방어막(🛡️) 칸은 이번 턴에 잡을 수 없어요! 다른 칸으로 말을 이동하세요.</span>`;
        } else if (state.activeMode === 'online' && !isHumanTurnNow()) {
            $('hudStatusBanner').innerHTML = `<span class="text-sky-300 animate-pulse">⏳ 상대방(${escapeHtml(turnPlayer.name)})의 차례입니다...</span>`;
        } else if (inCheck) {
            $('hudStatusBanner').innerHTML = `<span class="text-rose-400 font-black">⚠️ 체크! 킹을 안전한 곳으로 피하거나 공격 말을 막아내세요!</span>`;
        } else {
            $('hudStatusBanner').innerHTML = `말을 선택해 이동하세요! <span class="text-rose-300">빨간 링(❓)</span>은 상대 말을 잡는 영어 퀴즈 도전 칸입니다.`;
        }
    }

    function renderQuizStats() {
        let correct = 0;
        let wrong = 0;
        let streak = 0;
        if (state.activeMode === 'ai' || state.activeMode === 'online') {
            const myCol = state.activeMode === 'online' ? global.ChessMultiplayer.myColor : state.humanColor;
            const me = state.players[myCol];
            correct = me.quizCorrect;
            wrong = me.quizWrong;
            streak = me.streak;
        } else {
            correct = state.players.w.quizCorrect + state.players.b.quizCorrect;
            wrong = state.players.w.quizWrong + state.players.b.quizWrong;
            streak = Math.max(state.players.w.streak, state.players.b.streak);
        }
        $('statQuizCorrect').textContent = String(correct);
        $('statQuizWrong').textContent = String(wrong);
        $('statQuizStreak').textContent = `${streak}🔥`;
    }

    function renderMoveLog() {
        const listEl = $('moveLogList');
        $('moveLogCount').textContent = `${state.moveLog.length}수`;
        if (!state.moveLog.length) {
            listEl.innerHTML = '<div class="text-center py-8 text-slate-500 text-xs">백(White)이 첫 수를 두면 기보가 기록됩니다.</div>';
            return;
        }

        // 2수(백+흑)씩 1턴 행으로 깔끔하게 묶기
        listEl.innerHTML = '';
        for (let i = 0; i < state.moveLog.length; i += 2) {
            const turnNum = Math.floor(i / 2) + 1;
            const wMove = state.moveLog[i];
            const bMove = state.moveLog[i + 1];

            const formatEntry = (m) => {
                if (!m) return '<span class="text-slate-600">-</span>';
                const quizTag = m.quizWord
                    ? `<span class="ml-1 px-1.5 py-0.5 rounded bg-emerald-500/20 text-emerald-300 text-[10px] font-bold">⚔️ ${escapeHtml(m.quizWord)}</span>`
                    : '';
                return `<span class="font-mono font-black text-slate-100">${escapeHtml(m.san)}</span>${quizTag}`;
            };

            const row = document.createElement('div');
            row.className = 'grid grid-cols-12 items-center gap-1 px-2.5 py-1.5 rounded-xl bg-slate-900/80 border border-slate-800';
            row.innerHTML = `
                <span class="col-span-2 text-slate-500 font-mono font-bold">${turnNum}.</span>
                <div class="col-span-5 truncate">${formatEntry(wMove)}</div>
                <div class="col-span-5 truncate">${formatEntry(bMove)}</div>
            `;
            listEl.appendChild(row);
        }
        listEl.scrollTop = listEl.scrollHeight;
    }

    // ───────────────────────────────────────────────────────────
    // 5. 말 클릭, 잡기 영어 퀴즈 인터셉트 & 오답 시 다른 곳 놓기
    // ───────────────────────────────────────────────────────────
    function handleSquareClick(r, c, sqBtn) {
        if (!isHumanTurnNow()) return;

        const key = `${r},${c}`;
        const clickedPiece = state.engine.board[r][c];
        const turn = state.engine.turn;

        // 1) 이미 말이 선택된 상태에서 목적지 칸 클릭 시
        if (state.selectedSq) {
            if (state.selectedSq.r === r && state.selectedSq.c === c) {
                // 같은 말 다시 클릭 -> 선택 해제
                state.selectedSq = null;
                state.legalMovesForSelected = [];
                renderBoard();
                return;
            }

            const matchedMove = state.legalMovesForSelected.find(m => m.to.r === r && m.to.c === c);
            if (matchedMove) {
                // 이번 턴에 오답으로 방어막이 쳐진 칸이면 이동 불가!
                if (state.blockedTargetSquares.has(key)) {
                    global.ChessAudio.play('blocked');
                    if (sqBtn) {
                        sqBtn.classList.remove('sq-shake');
                        void sqBtn.offsetWidth;
                        sqBtn.classList.add('sq-shake');
                    }
                    toast('이번 턴에 영어 문제를 틀려 잡기가 막혔어요! 다른 곳에 말을 놓아주세요.', '🛡️');
                    return;
                }

                // ★ 핵심 규칙: 상대 말을 잡을 때에만 영어 퀴즈 출제!
                if (matchedMove.isCapture) {
                    openCaptureQuiz(matchedMove);
                    return;
                }

                // 일반 이동(빈 칸)은 영어 문제 없이 즉시 이동!
                if (matchedMove.isPromotion) {
                    openPromotionDialog(matchedMove, null);
                } else {
                    commitMove(matchedMove, null, null);
                }
                return;
            }
        }

        // 2) 내 차례의 말을 새로 선택
        if (clickedPiece && clickedPiece.color === turn) {
            state.selectedSq = { r, c };
            state.legalMovesForSelected = state.engine.getLegalMovesFrom(r, c);
            global.ChessAudio.play('select');
            renderBoard();
        } else {
            // 빈 칸이나 이동 불가능한 상대 말 클릭 -> 선택 해제
            if (state.selectedSq) {
                state.selectedSq = null;
                state.legalMovesForSelected = [];
                renderBoard();
            }
        }
    }

    function openCaptureQuiz(move) {
        state.quizActive = true;
        state.quizAnswered = false;
        state.quizPendingMove = move;

        const q = global.ChessQuiz.generateQuestion({
            grade: state.settings.grade,
            quizMode: state.settings.quizMode
        });
        state.quizCurrentQuestion = q;

        const attMeta = global.ChessMeta.PIECE_META[move.piece.type];
        const capMeta = global.ChessMeta.PIECE_META[move.captured.type];
        const attColorKr = move.piece.color === 'w' ? '백' : '흑';
        const capColorKr = move.captured.color === 'w' ? '백' : '흑';
        const targetCoord = global.ChessMeta.sqToCoord(move.to.r, move.to.c);

        $('quizMatchupTitle').textContent = `${attColorKr} ${attMeta.kr} → ${capColorKr} ${capMeta.kr}(${targetCoord}) 잡기 도전!`;
        $('quizMatchupSub').textContent = move.isEnPassant
            ? '앙파상 잡기! 영어 정답을 맞혀야 상대 폰을 잡을 수 있어요!'
            : '정답을 맞히면 상대 말을 잡아요! 틀리면 다른 곳에 말을 놓아야 해요.';

        $('quizTypeBadge').textContent = q.badge;
        $('quizSourceBadge').textContent = q.source || '초등 영어 교과서';
        $('quizInstruction').textContent = q.instruction;
        $('quizPromptText').textContent = q.prompt;
        $('quizSpeakWrap').classList.toggle('hidden', q.type === 'kr_to_en');

        $('quizFeedbackBox').classList.add('hidden');
        $('btnQuizGiveUp').disabled = false;

        const grid = $('quizChoicesGrid');
        grid.innerHTML = '';
        q.choices.forEach((choiceText, idx) => {
            const btn = document.createElement('button');
            btn.type = 'button';
            btn.className = 'quiz-choice-btn';
            btn.dataset.choiceIndex = String(idx);
            btn.innerHTML = `
                <span class="quiz-keycap">${idx + 1}</span>
                <span class="flex-1 break-keep">${escapeHtml(choiceText)}</span>
            `;
            btn.addEventListener('click', () => resolveCaptureQuiz(choiceText, btn));
            grid.appendChild(btn);
        });

        const totalSec = state.settings.quizTimeLimit || 20;
        const startTs = Date.now();
        state.quizDeadline = startTs + totalSec * 1000;
        $('quizTimerSec').textContent = String(totalSec);
        $('quizTimerBar').style.width = '100%';

        if (state.quizTimerId) clearInterval(state.quizTimerId);
        state.quizTimerId = setInterval(() => {
            if (state.quizAnswered) {
                clearInterval(state.quizTimerId);
                state.quizTimerId = null;
                return;
            }
            const remainMs = Math.max(0, state.quizDeadline - Date.now());
            const remainSec = Math.ceil(remainMs / 1000);
            const pct = Math.max(0, (remainMs / (totalSec * 1000)) * 100);
            $('quizTimerSec').textContent = String(remainSec);
            $('quizTimerBar').style.width = `${pct}%`;

            if (remainMs <= 0) {
                clearInterval(state.quizTimerId);
                state.quizTimerId = null;
                resolveCaptureQuiz(null, null, 'timeout');
            }
        }, 100);

        const dlg = $('captureQuizDialog');
        if (!dlg.open) dlg.showModal();
        global.ChessAudio.play('quiz_open');

        if (q.autoSpeak && q.speakText) {
            setTimeout(() => global.ChessAudio.speakEnglish(q.speakText), 180);
        }
    }

    function resolveCaptureQuiz(selectedText, clickedBtn, failReason = '') {
        if (state.quizAnswered || !state.quizActive) return;
        state.quizAnswered = true;

        if (state.quizTimerId) {
            clearInterval(state.quizTimerId);
            state.quizTimerId = null;
        }

        const q = state.quizCurrentQuestion;
        const move = state.quizPendingMove;
        const isCorrect = (selectedText !== null && selectedText === q.answer);
        const activeColor = move.piece.color;
        const player = state.players[activeColor];

        // 모든 선택지 잠금 및 정답/오답 시각화
        const buttons = $('quizChoicesGrid').querySelectorAll('button');
        buttons.forEach((b, idx) => {
            b.disabled = true;
            const txt = q.choices[idx];
            if (txt === q.answer) {
                b.classList.add('is-correct');
            } else if (b === clickedBtn && !isCorrect) {
                b.classList.add('is-wrong');
            }
        });
        $('btnQuizGiveUp').disabled = true;

        // 복습 단어 기록
        state.reviewWords.push({ en: q.en, kr: q.kr, correct: isCorrect });

        const fb = $('quizFeedbackBox');
        fb.classList.remove('hidden');

        if (isCorrect) {
            player.quizCorrect++;
            player.streak++;
            if (player.streak > player.bestStreak) player.bestStreak = player.streak;

            fb.className = 'p-3.5 rounded-2xl text-center text-xs sm:text-sm font-black bg-emerald-500/20 border border-emerald-400/50 text-emerald-200';
            fb.innerHTML = `✅ 정답! <strong>${escapeHtml(q.en)}</strong> (${escapeHtml(q.kr)}) — 상대 말을 잡아냅니다! ⚔️`;
            global.ChessAudio.play('correct');
            if (q.speakText) global.ChessAudio.speakEnglish(q.speakText);

            setTimeout(() => {
                const dlg = $('captureQuizDialog');
                if (dlg.open) dlg.close();
                state.quizActive = false;
                state.quizPendingMove = null;
                state.quizCurrentQuestion = null;

                const quizMeta = { quizWord: q.en, quizKr: q.kr };
                if (move.isPromotion) {
                    openPromotionDialog(move, quizMeta);
                } else {
                    commitMove(move, null, quizMeta);
                }
            }, 700);
        } else {
            // ★ 오답 / 시간초과 / 포기: 이번 턴 해당 칸 잡기 차단 -> 다른 곳에 말을 놓게 함!
            player.quizWrong++;
            player.streak = 0;

            const reasonPrefix = failReason === 'timeout'
                ? '⏱️ 시간 초과!'
                : (failReason === 'giveup' ? '🛡️ 잡기 포기!' : '❌ 아쉽네요! 오답입니다.');

            fb.className = 'p-3.5 rounded-2xl text-center text-xs sm:text-sm font-black bg-rose-500/20 border border-rose-400/50 text-rose-200';
            fb.innerHTML = `${reasonPrefix} 정답은 <strong class="text-amber-300">${escapeHtml(q.answer)}</strong> (${escapeHtml(q.en)})입니다.<br>이번 턴에는 <strong>다른 곳에 말을 놓아주세요!</strong>`;
            global.ChessAudio.play('blocked');

            const targetKey = `${move.to.r},${move.to.c}`;
            state.blockedTargetSquares.add(targetKey);

            // 체크 상황에서 다른 합법 수가 단 하나도 없는 극히 드문 경우 교착 방지
            const remainingMoves = state.engine.getAllLegalMoves(activeColor)
                .filter(m => !state.blockedTargetSquares.has(`${m.to.r},${m.to.c}`));
            const isForcedCheckEscape = (remainingMoves.length === 0);

            if (isForcedCheckEscape) {
                state.blockedTargetSquares.clear();
            }

            const capMeta = global.ChessMeta.PIECE_META[move.captured.type];
            const targetCoord = global.ChessMeta.sqToCoord(move.to.r, move.to.c);

            // 온라인 모드면 상대방에게 잡기 실패 알림 브로드캐스트
            if (state.activeMode === 'online') {
                global.ChessMultiplayer.broadcastQuizBlocked(
                    {
                        type: 'quiz_blocked',
                        text: `🛡️ ${player.name}님이 영어 문제를 틀려 ${targetCoord}(${capMeta.kr}) 잡기가 막혔습니다! 다른 칸으로 이동 중...`,
                        at: Date.now()
                    },
                    {
                        quizCorrect: player.quizCorrect,
                        quizWrong: player.quizWrong,
                        streak: player.streak,
                        bestStreak: player.bestStreak
                    }
                );
            }

            setTimeout(() => {
                const dlg = $('captureQuizDialog');
                if (dlg.open) dlg.close();
                state.quizActive = false;
                state.quizPendingMove = null;
                state.quizCurrentQuestion = null;

                if (isForcedCheckEscape) {
                    toast('체크 상태에서 다른 이동 칸이 없어 새 영어 문제로 다시 도전할 수 있어요!', '⚠️');
                } else {
                    const alertBox = $('blockedTurnAlert');
                    $('blockedTurnAlertText').textContent = `영어 문제 오답! 이번 턴에는 ${targetCoord} 칸의 상대 ${capMeta.kr}을(를) 잡을 수 없습니다. 다른 곳에 말을 놓아주세요!`;
                    alertBox.classList.remove('hidden');

                    // 선택된 기물에 아직 다른 합법 이동 칸이 남아있으면 계속 선택 유지, 없으면 선택 해제
                    if (state.selectedSq) {
                        const altForSamePiece = state.engine.getLegalMovesFrom(state.selectedSq.r, state.selectedSq.c)
                            .filter(m => !state.blockedTargetSquares.has(`${m.to.r},${m.to.c}`));
                        if (altForSamePiece.length === 0) {
                            state.selectedSq = null;
                            state.legalMovesForSelected = [];
                        }
                    }
                }

                renderAllInGame();
            }, 1300);
        }
    }

    // ───────────────────────────────────────────────────────────
    // 6. 폰 승급 (Promotion) 모달 & 수 확정 (commitMove)
    // ───────────────────────────────────────────────────────────
    function openPromotionDialog(move, quizMeta) {
        state.promoPendingMove = move;
        state.promoPendingQuizMeta = quizMeta;
        const color = move.piece.color;
        const grid = $('promotionChoicesGrid');
        grid.innerHTML = '';

        ['q', 'r', 'b', 'n'].forEach(type => {
            const meta = global.ChessMeta.PIECE_META[type];
            const btn = document.createElement('button');
            btn.type = 'button';
            btn.className = 'promo-choice-btn';
            btn.innerHTML = `
                ${global.ChessMeta.getPieceSvg(type, color)}
                <span class="text-xs font-black text-amber-300">${meta.kr}</span>
            `;
            btn.addEventListener('click', () => {
                const dlg = $('promotionDialog');
                if (dlg.open) dlg.close();
                const mv = state.promoPendingMove;
                const qm = state.promoPendingQuizMeta;
                state.promoPendingMove = null;
                state.promoPendingQuizMeta = null;
                if (mv) commitMove(mv, type, qm);
            });
            grid.appendChild(btn);
        });

        $('promotionDialog').showModal();
    }

    async function commitMove(move, promoChoice, quizMeta) {
        const applied = state.engine.makeMove(move, promoChoice);
        if (!applied) return;

        // 턴이 넘어갔으므로 이번 턴 방어막 초기화
        state.blockedTargetSquares.clear();
        $('blockedTurnAlert').classList.add('hidden');
        state.selectedSq = null;
        state.legalMovesForSelected = [];

        state.moveLog.push({
            num: state.moveLog.length + 1,
            color: applied.piece.color,
            san: applied.san,
            quizWord: quizMeta ? quizMeta.quizWord : '',
            isCapture: applied.isCapture
        });

        // 효과음
        const status = state.engine.getGameStatus();
        if (status.inCheck) {
            global.ChessAudio.play('check');
        } else if (applied.isCapture) {
            global.ChessAudio.play('capture');
        } else if (applied.isCastle) {
            global.ChessAudio.play('castle');
        } else {
            global.ChessAudio.play('move');
        }

        // 로컬 1:1 자동 보드 회전
        if (state.activeMode === 'local' && state.settings && state.settings.localAutoFlip && !status.over) {
            state.boardFlipped = (state.engine.turn === 'b');
        }

        // 온라인 모드 Firestore 전송
        if (state.activeMode === 'online') {
            const myCol = global.ChessMultiplayer.myColor;
            const me = state.players[myCol];
            const eventText = quizMeta
                ? `⚔️ ${me.name}님이 '${quizMeta.quizWord}' 정답으로 ${applied.san} 잡기 성공!`
                : `${me.name}님이 ${applied.san} 수를 두었습니다.`;

            state.lastOnlineMoveCount = state.moveLog.length;
            await global.ChessMultiplayer.submitMove({
                fen: state.engine.toFEN(),
                nextTurn: state.engine.turn,
                san: applied.san,
                quizWord: quizMeta ? quizMeta.quizWord : '',
                capturedW: state.engine.captured.w,
                capturedB: state.engine.captured.b,
                lastMove: {
                    from: applied.from,
                    to: applied.to,
                    san: applied.san
                },
                lastEvent: { type: applied.isCapture ? 'capture' : 'move', text: eventText, at: Date.now() },
                playerStats: {
                    quizCorrect: me.quizCorrect,
                    quizWrong: me.quizWrong,
                    streak: me.streak,
                    bestStreak: me.bestStreak
                },
                gameOver: status.over,
                result: status.over ? { winner: status.winner, reason: status.reason } : null
            });
        }

        renderAllInGame();

        if (status.over) {
            finishGame(status);
            return;
        }

        // AI 차례면 AI 응답 예약
        if (state.activeMode === 'ai' && state.engine.turn !== state.humanColor) {
            scheduleAiTurn();
        }
    }

    function scheduleAiTurn() {
        if (!state.isPlaying || state.gameOver) return;
        state.aiThinking = true;
        renderHudAndPlayers();

        const delay = 480 + Math.floor(Math.random() * 280);
        state.aiTimerId = setTimeout(() => {
            state.aiTimerId = null;
            if (!state.isPlaying || state.gameOver) {
                state.aiThinking = false;
                return;
            }
            const aiMove = state.engine.chooseBestMove(state.settings.aiDifficulty || 'normal');
            state.aiThinking = false;
            if (!aiMove) {
                const st = state.engine.getGameStatus();
                if (st.over) finishGame(st);
                return;
            }
            commitMove(aiMove, aiMove.isPromotion ? 'q' : null, null);
        }, delay);
    }

    function handleUndo() {
        if (state.activeMode === 'online' || !state.isPlaying || state.quizActive || state.aiThinking) return;
        if (state.engine.history.length === 0) {
            toast('무를 수 있는 이전 수가 없습니다.', 'ℹ️');
            return;
        }

        if (state.activeMode === 'ai') {
            // 내 차례라면 AI 수 + 내 수 2수 무르기, 혹시 AI 전이면 1수 무르기
            const plies = (state.engine.turn === state.humanColor && state.engine.history.length >= 2) ? 2 : 1;
            for (let i = 0; i < plies; i++) {
                if (state.engine.undo()) state.moveLog.pop();
            }
        } else {
            if (state.engine.undo()) state.moveLog.pop();
            if (state.settings && state.settings.localAutoFlip) {
                state.boardFlipped = (state.engine.turn === 'b');
            }
        }

        state.blockedTargetSquares.clear();
        $('blockedTurnAlert').classList.add('hidden');
        state.selectedSq = null;
        state.legalMovesForSelected = [];
        global.ChessAudio.play('click');
        renderAllInGame();
        toast('한 수 무르기를 적용했습니다.', '↩️');
    }

    function handleResign() {
        if (!state.isPlaying || state.gameOver) return;
        if (!confirm('정말 기권하고 이번 대국을 종료할까요?')) return;

        if (state.activeMode === 'online') {
            global.ChessMultiplayer.resignOnline();
            return;
        }

        const loserColor = (state.activeMode === 'ai') ? state.humanColor : state.engine.turn;
        const winnerColor = loserColor === 'w' ? 'b' : 'w';
        finishGame({
            over: true,
            status: 'resign',
            winner: winnerColor,
            reason: `${state.players[loserColor].name}님 기권`
        });
    }

    // ───────────────────────────────────────────────────────────
    // 7. 대국 종료, 점수 산출, 명예의 전당 등록 & 영어 복습
    // ───────────────────────────────────────────────────────────
    function calculateHumanScore(outcome, myColor) {
        const me = state.players[myColor];
        const capturedTypes = state.engine.captured[myColor] || [];
        let capturedPts = 0;
        capturedTypes.forEach(t => {
            capturedPts += (global.ChessMeta.PIECE_SCORE_POINTS[t] || 0);
        });

        let base = 0;
        if (outcome === 'win') {
            if (state.activeMode === 'online') base = 1000;
            else if (state.settings.aiDifficulty === 'hard') base = 1200;
            else if (state.settings.aiDifficulty === 'normal') base = 800;
            else base = 500;
        } else if (outcome === 'draw') {
            base = 300;
        } else {
            // 패배해도 퀴즈/기물 점수가 있으면 노력 점수 인정
            base = (me.quizCorrect > 0 || capturedPts >= 3) ? 100 : 0;
        }

        const speedBonus = (outcome === 'win') ? Math.max(0, (45 - state.engine.fullMoveNumber) * 10) : 0;
        const quizBonus = me.quizCorrect * 60 + me.bestStreak * 30;
        const captureBonus = capturedPts * 25;

        return base + captureBonus + quizBonus + speedBonus;
    }

    async function finishGame(statusObj) {
        if (state.gameOver) return;
        state.gameOver = true;
        state.isPlaying = false;
        clearTimers();

        const dlgQuiz = $('captureQuizDialog');
        if (dlgQuiz && dlgQuiz.open) dlgQuiz.close();
        const dlgPromo = $('promotionDialog');
        if (dlgPromo && dlgPromo.open) dlgPromo.close();

        const winner = statusObj.winner; // 'w' | 'b' | null
        const reason = statusObj.reason || '대국 종료';

        let headline = '무승부!';
        let subtext = reason;
        let emoji = '🤝';
        let myOutcome = 'draw';
        let myColor = state.humanColor;

        if (state.activeMode === 'online') {
            myColor = global.ChessMultiplayer.myColor;
        }

        if (!winner) {
            myOutcome = 'draw';
            headline = '무승부 (Draw)!';
            emoji = '🤝';
            global.ChessAudio.play('draw');
        } else if (state.activeMode === 'local') {
            const winName = state.players[winner].name;
            headline = `🎉 ${winName} (${winner === 'w' ? '백' : '흑'}) 승리!`;
            emoji = '🏆';
            global.ChessAudio.play('victory');
            fireConfetti();
        } else if (winner === myColor) {
            myOutcome = 'win';
            headline = `🎉 체크메이트 승리!`;
            if (statusObj.status === 'resign') headline = `🎉 상대 기권으로 승리!`;
            subtext = `${state.players[myColor].name}님이 멋지게 승리했습니다! (${reason})`;
            emoji = '🏆';
            global.ChessAudio.play('victory');
            fireConfetti();
        } else {
            myOutcome = 'loss';
            headline = '아쉽게 패배했어요!';
            subtext = `${state.players[winner].name}의 승리 (${reason}) — 다음 판에 꼭 설욕해 보세요!`;
            emoji = '⚔️';
            global.ChessAudio.play('draw');
        }

        $('resultTrophyEmoji').textContent = emoji;
        $('resultHeadline').textContent = headline;
        $('resultSubtext').textContent = subtext;

        const me = state.players[myColor];
        const totalScore = (state.activeMode === 'local') ? 0 : calculateHumanScore(myOutcome, myColor);
        const totalCaptures = (state.activeMode === 'local')
            ? (state.engine.captured.w.length + state.engine.captured.b.length)
            : state.engine.captured[myColor].length;
        const quizTotalOk = (state.activeMode === 'local')
            ? (state.players.w.quizCorrect + state.players.b.quizCorrect)
            : me.quizCorrect;
        const quizTotalWrong = (state.activeMode === 'local')
            ? (state.players.w.quizWrong + state.players.b.quizWrong)
            : me.quizWrong;

        $('resultSummaryGrid').innerHTML = `
            <div class="p-3.5 rounded-2xl bg-slate-900 border border-amber-500/40">
                <div class="text-[11px] text-slate-400 font-bold">최종 점수</div>
                <div class="text-xl font-black text-amber-300 mt-0.5">${state.activeMode === 'local' ? '1:1 친선' : `${totalScore.toLocaleString()}점`}</div>
            </div>
            <div class="p-3.5 rounded-2xl bg-slate-900 border border-slate-700">
                <div class="text-[11px] text-slate-400 font-bold">잡은 상대 말</div>
                <div class="text-xl font-black text-white mt-0.5">${totalCaptures}개</div>
            </div>
            <div class="p-3.5 rounded-2xl bg-slate-900 border border-emerald-500/40">
                <div class="text-[11px] text-slate-400 font-bold">영어 퀴즈 정답</div>
                <div class="text-xl font-black text-emerald-400 mt-0.5">${quizTotalOk}문제</div>
            </div>
            <div class="p-3.5 rounded-2xl bg-slate-900 border border-slate-700">
                <div class="text-[11px] text-slate-400 font-bold">총 대국 수 / 오답</div>
                <div class="text-xl font-black text-sky-300 mt-0.5">${state.moveLog.length}수 / ${quizTotalWrong}</div>
            </div>
        `;

        // 명예의 전당 자동 등록 (AI / 온라인 모드 & 실명 입력 & 점수 > 0)
        const hofNotice = $('resultHofNotice');
        hofNotice.classList.add('hidden');
        if ((state.activeMode === 'ai' || state.activeMode === 'online') && totalScore > 0 && !state.onlineHofSubmitted) {
            const prof = ensureStudentProfile();
            state.onlineHofSubmitted = true;
            const saved = await global.ChessMultiplayer.submitHallOfFame({
                name: prof.name,
                school: prof.school,
                grade: prof.grade,
                classNum: prof.classNum,
                studentNum: prof.studentNum,
                mode: state.activeMode,
                difficulty: state.activeMode === 'online' ? 'online' : (state.settings.aiDifficulty || 'normal'),
                outcome: myOutcome,
                captures: totalCaptures,
                quizCorrect: me.quizCorrect,
                quizWrong: me.quizWrong,
                moves: state.moveLog.length,
                score: totalScore
            });
            if (saved) hofNotice.classList.remove('hidden');
        }

        // 방금 체스 잡기 퀴즈에서 만난 영어 복습 렌더링
        renderReviewWords();

        // 온라인 게스트는 '다시 대국하기' 대신 방장 대기 안내
        if (state.activeMode === 'online' && !global.ChessMultiplayer.isHost) {
            $('btnPlayAgain').textContent = '방장 재대결 대기 중...';
            $('btnPlayAgain').disabled = true;
        } else {
            $('btnPlayAgain').innerHTML = '<i class="fa-solid fa-rotate-right"></i> 다시 대국하기';
            $('btnPlayAgain').disabled = false;
        }

        showScreen('screen-result');
    }

    function renderReviewWords() {
        const grid = $('resultWordReviewGrid');
        $('reviewWordCount').textContent = `${state.reviewWords.length}문제`;
        grid.innerHTML = '';

        if (!state.reviewWords.length) {
            grid.innerHTML = '<div class="text-xs text-slate-500 py-3">이번 대국에서 출제된 잡기 영어 퀴즈가 아직 없었습니다. 다음 대국에서 상대 말을 적극적으로 잡아보세요!</div>';
            return;
        }

        state.reviewWords.forEach(item => {
            const chip = document.createElement('button');
            chip.type = 'button';
            chip.className = item.correct
                ? 'px-3 py-1.5 rounded-xl bg-emerald-500/15 hover:bg-emerald-500/25 border border-emerald-500/40 text-xs font-bold text-emerald-200 flex items-center gap-1.5 cursor-pointer transition'
                : 'px-3 py-1.5 rounded-xl bg-rose-500/15 hover:bg-rose-500/25 border border-rose-500/50 text-xs font-bold text-rose-200 flex items-center gap-1.5 cursor-pointer transition';
            chip.innerHTML = `
                <span>${item.correct ? '✅' : '🔁'}</span>
                <span class="text-white font-black">${escapeHtml(item.en)}</span>
                <span class="opacity-80">· ${escapeHtml(item.kr)}</span>
                <i class="fa-solid fa-volume-high text-[10px] opacity-75"></i>
            `;
            chip.addEventListener('click', () => global.ChessAudio.speakEnglish(item.en, true));
            grid.appendChild(chip);
        });
    }

    function fireConfetti() {
        if (typeof global.confetti !== 'function') return;
        try {
            global.confetti({ particleCount: 95, spread: 75, origin: { y: 0.6 } });
        } catch (e) {}
    }

    // ───────────────────────────────────────────────────────────
    // 8. 실시간 온라인 1:1 멀티플레이 연동
    // ───────────────────────────────────────────────────────────
    async function handleCreateOnlineRoom() {
        const profile = ensureStudentProfile();
        const settings = readCommonSettings();
        try {
            global.ChessAudio.play('click');
            const code = await global.ChessMultiplayer.createRoom(profile, settings);
            state.activeMode = 'online';
            state.settings = settings;
            state.lastOnlineMoveCount = -1;
            state.lastOnlineEventAt = 0;
            state.onlineHofSubmitted = false;
            toast(`체스 방 [${code}]이 생성되었습니다!`, '📡');
            showScreen('screen-waiting');
        } catch (err) {
            alert(err.message || '방을 만들 수 없습니다.');
        }
    }

    async function handleJoinOnlineRoom() {
        const code = ($('joinRoomCodeInput').value || '').trim();
        const profile = ensureStudentProfile();
        try {
            global.ChessAudio.play('click');
            await global.ChessMultiplayer.joinRoom(code, profile);
            state.activeMode = 'online';
            state.settings = readCommonSettings();
            state.lastOnlineMoveCount = -1;
            state.lastOnlineEventAt = 0;
            state.onlineHofSubmitted = false;
            toast(`체스 방 [${code}]에 입장했습니다!`, '🤝');
            showScreen('screen-waiting');
        } catch (err) {
            alert(err.message || '방에 입장할 수 없습니다.');
        }
    }

    function renderWaitingRoom(room) {
        $('waitingRoomCode').textContent = room.roomId || '----';
        const st = room.settings || {};
        $('waitingRoomSettingsSummary').innerHTML = `
            <span class="px-2.5 py-1 rounded-full bg-slate-800 border border-slate-700 text-amber-300 font-bold">📝 ${escapeHtml(QUIZ_MODE_LABELS[st.quizMode] || '영단어→뜻')}</span>
            <span class="px-2.5 py-1 rounded-full bg-slate-800 border border-slate-700 text-sky-300 font-bold">📚 ${escapeHtml(GRADE_LABELS[st.grade] || '전체 학년')}</span>
        `;

        const seatsEl = $('waitingSeatsGrid');
        const renderSeat = (p, colorLabel, emoji) => {
            if (!p) {
                return `
                    <div class="p-5 rounded-2xl border-2 border-dashed border-slate-700 bg-slate-900/50 text-center space-y-2">
                        <div class="text-3xl opacity-40">${emoji}</div>
                        <div class="text-xs font-black text-slate-400">${colorLabel}</div>
                        <div class="text-[11px] text-slate-500 animate-pulse">친구의 입장을 기다리는 중...</div>
                    </div>
                `;
            }
            const isMe = (p.id === global.ChessMultiplayer.myPlayerId);
            return `
                <div class="p-5 rounded-2xl border-2 ${isMe ? 'border-amber-400 bg-amber-500/10' : 'border-emerald-500/50 bg-slate-900'} text-center space-y-1.5">
                    <div class="text-3xl">${emoji}</div>
                    <div class="text-xs font-black text-amber-300">${colorLabel}${isMe ? ' (나)' : ''}</div>
                    <div class="text-base font-black text-white">${escapeHtml(p.name)}</div>
                    <div class="text-[11px] text-slate-400">${escapeHtml(p.grade || '')}학년 ${escapeHtml(p.classNum || '')}반</div>
                </div>
            `;
        };

        seatsEl.innerHTML = renderSeat(room.white, '♔ 백(White · 선공)', '♔') + renderSeat(room.black, '♚ 흑(Black · 후공)', '♚');

        const isHost = global.ChessMultiplayer.isHost;
        $('waitingHostStartWrap').classList.toggle('hidden', !isHost);
        $('waitingGuestHint').classList.toggle('hidden', isHost);
        if (isHost) {
            $('btnStartOnlineGame').disabled = !(room.white && room.black);
        }
    }

    function onOnlineRoomStateUpdate(room) {
        if (!room || room.deleted) {
            toast('방장이 대기방을 종료했습니다.', 'ℹ️');
            quitToLobby();
            return;
        }

        if (room.status === 'waiting') {
            state.isPlaying = false;
            state.gameOver = false;
            state.lastOnlineMoveCount = -1;
            state.onlineHofSubmitted = false;
            renderWaitingRoom(room);
            showScreen('screen-waiting');
            return;
        }

        // 대국 진행 중 또는 종료
        const st = room.settings || {};
        state.settings = Object.assign(readCommonSettings(), {
            quizMode: st.quizMode || 'en_to_kr',
            grade: st.grade || 'all',
            boardTheme: st.boardTheme || $('boardThemeSelect').value || 'classic'
        });

        const myCol = global.ChessMultiplayer.myColor;
        state.humanColor = myCol;
        state.boardFlipped = (myCol === 'b');

        if (!state.engine) state.engine = new global.ChessEngine();

        const isNewGameStart = (room.moveCount === 0 && state.lastOnlineMoveCount !== 0);
        if (isNewGameStart) {
            state.engine.reset(room.fen);
            global.ChessQuiz.resetSession();
            state.reviewWords = [];
            state.blockedTargetSquares.clear();
            $('blockedTurnAlert').classList.add('hidden');
            state.onlineHofSubmitted = false;
            state.gameOver = false;
            state.isPlaying = true;
            $('chessBoardShell').dataset.theme = state.settings.boardTheme;
            $('btnUndoMove').classList.add('hidden');
            $('hudQuizSettingBadge').textContent = `${GRADE_LABELS[state.settings.grade] || '전체'} · ${QUIZ_MODE_LABELS[state.settings.quizMode] || '영단어→뜻'}`;
            showScreen('screen-game');
        }

        // 플레이어 정보 동기화
        if (room.white) {
            state.players.w = {
                name: room.white.name || '백',
                avatar: '♔',
                isAI: false,
                quizCorrect: room.white.quizCorrect || 0,
                quizWrong: room.white.quizWrong || 0,
                streak: room.white.streak || 0,
                bestStreak: room.white.bestStreak || 0
            };
        }
        if (room.black) {
            state.players.b = {
                name: room.black.name || '흑',
                avatar: '♚',
                isAI: false,
                quizCorrect: room.black.quizCorrect || 0,
                quizWrong: room.black.quizWrong || 0,
                streak: room.black.streak || 0,
                bestStreak: room.black.bestStreak || 0
            };
        }

        // 상대 수 반영
        if (room.moveCount !== state.lastOnlineMoveCount) {
            state.engine.loadFEN(room.fen);
            state.engine.captured = {
                w: Array.isArray(room.capturedW) ? room.capturedW.slice() : [],
                b: Array.isArray(room.capturedB) ? room.capturedB.slice() : []
            };
            state.engine.lastMove = room.lastMove || null;
            state.moveLog = Array.isArray(room.moveLog) ? room.moveLog.slice() : [];
            state.blockedTargetSquares.clear();
            $('blockedTurnAlert').classList.add('hidden');
            state.selectedSq = null;
            state.legalMovesForSelected = [];

            if (state.lastOnlineMoveCount !== -1 && room.moveCount > state.lastOnlineMoveCount) {
                global.ChessAudio.play(room.lastEvent && room.lastEvent.type === 'capture' ? 'capture' : 'move');
            }
            state.lastOnlineMoveCount = room.moveCount;
        }

        // 실시간 이벤트 토스트 (상대 잡기 성공/실패 알림)
        if (room.lastEvent && room.lastEvent.at && room.lastEvent.at > state.lastOnlineEventAt) {
            state.lastOnlineEventAt = room.lastEvent.at;
            if (room.lastEvent.type === 'quiz_blocked' || room.lastEvent.type === 'capture') {
                toast(room.lastEvent.text, room.lastEvent.type === 'capture' ? '⚔️' : '🛡️');
            }
        }

        if (room.status === 'playing') {
            state.isPlaying = true;
            state.gameOver = false;
            showScreen('screen-game');
            renderAllInGame();
        } else if (room.status === 'ended') {
            renderAllInGame();
            finishGame({
                over: true,
                status: 'ended',
                winner: room.result ? room.result.winner : null,
                reason: room.result ? room.result.reason : '대국 종료'
            });
        }
    }

    // ───────────────────────────────────────────────────────────
    // 9. 명예의 전당 렌더링 (WaurimalPrivacy 마스킹 연동)
    // ───────────────────────────────────────────────────────────
    function maskStudentName(name) {
        if (global.WaurimalPrivacy && typeof global.WaurimalPrivacy.maskName === 'function') {
            return global.WaurimalPrivacy.maskName(name);
        }
        const s = String(name || '');
        if (s.length <= 1) return s;
        if (s.length === 2) return s[0] + 'O';
        return s[0] + 'O'.repeat(s.length - 2) + s[s.length - 1];
    }

    function renderHallOfFame() {
        const container = $('hofListContainer');
        const badge = $('hofSyncBadge');
        if (badge) {
            badge.innerHTML = state.hofCloudConnected
                ? '<span class="w-1.5 h-1.5 rounded-full bg-emerald-400 animate-pulse"></span> LIVE'
                : '<span class="w-1.5 h-1.5 rounded-full bg-amber-400"></span> LOCAL';
        }

        const filtered = (state.hofRecords || []).filter(r => {
            if (state.hofFilter === 'all') return true;
            return r.mode === state.hofFilter;
        }).slice(0, 10);

        container.innerHTML = '';
        if (!filtered.length) {
            container.innerHTML = `
                <div class="text-center py-10 text-slate-400 text-xs space-y-1.5">
                    <div class="text-2xl">♟️</div>
                    <div>아직 등록된 체스 기록이 없습니다.</div>
                    <div class="text-amber-300 font-bold">첫 번째 명예의 전당 1위의 주인공이 되어 보세요!</div>
                </div>
            `;
            return;
        }

        filtered.forEach((rec, idx) => {
            const rankNum = idx + 1;
            const masked = maskStudentName(rec.name);
            const medal = rankNum === 1 ? '🥇' : (rankNum === 2 ? '🥈' : (rankNum === 3 ? '🥉' : `${rankNum}위`));
            const gradeTag = rec.grade ? `${rec.grade}-${rec.classNum || 1}` : '';
            const modeTag = rec.mode === 'online'
                ? '📡 온라인'
                : `🤖 ${DIFFICULTY_LABELS[rec.difficulty] || '보통맛'}`;
            const outcomeIcon = rec.outcome === 'win' ? '🏆승' : (rec.outcome === 'draw' ? '🤝무' : '⚔️도전');

            const item = document.createElement('div');
            item.className = `p-2.5 rounded-2xl border flex items-center justify-between gap-2 ${rankNum <= 3 ? 'bg-amber-500/10 border-amber-500/40' : 'bg-slate-900/80 border-slate-800'}`;
            item.innerHTML = `
                <div class="flex items-center gap-2.5 min-w-0">
                    <span class="w-8 text-center font-black text-sm shrink-0 ${rankNum === 1 ? 'text-amber-300' : 'text-slate-300'}">${medal}</span>
                    <div class="min-w-0">
                        <div class="text-xs font-black text-white truncate flex items-center gap-1.5">
                            <span>${gradeTag ? `[${escapeHtml(gradeTag)}] ` : ''}${escapeHtml(masked)}</span>
                            <span class="text-[10px] px-1.5 py-0.2 rounded bg-slate-800 text-slate-300 font-bold">${modeTag}</span>
                        </div>
                        <div class="text-[10px] text-slate-400">
                            ${outcomeIcon} · 잡은말 ${rec.captures || 0}개 · 영어정답 ${rec.quizCorrect || 0}개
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
    // 10. 교사 전용 관리 모달 (WaurimalAuth 연동)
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
                        <span class="text-slate-400 ml-1">${Number(r.score || 0).toLocaleString()}점 (퀴즈 ${r.quizCorrect || 0}정답)</span>
                    </div>
                    <button type="button" class="px-2 py-1 rounded-lg bg-rose-500/20 hover:bg-rose-500 text-rose-300 hover:text-white text-[11px] font-bold cursor-pointer shrink-0">삭제</button>
                `;
                row.querySelector('button').addEventListener('click', async () => {
                    if (confirm(`"${r.name}" 학생의 기록을 삭제할까요?`)) {
                        await global.ChessMultiplayer.deleteHofRecord(r.docId);
                        renderTeacherPanelData();
                        toast('기록이 삭제되었습니다.', '🗑️');
                    }
                });
                listEl.appendChild(row);
            });
        }

        const custom = global.ChessQuiz.getCustomWords();
        $('teacherCustomWordsInput').value = custom
            .map(w => `${w.en},${w.kr}`)
            .join('\n');
    }

    function exportHofCsv() {
        if (!state.hofRecords.length) {
            toast('내보낼 기록이 없습니다.', 'ℹ️');
            return;
        }
        const header = ['순위', '학교', '학년', '반', '번호', '이름', '모드', '난이도', '결과', '잡은말', '퀴즈정답', '퀴즈오답', '총수', '점수'];
        const rows = state.hofRecords.map((r, i) => [
            i + 1, r.school || '', r.grade || '', r.classNum || '', r.studentNum || '',
            r.name || '', r.mode || '', r.difficulty || '', r.outcome || '',
            r.captures || 0, r.quizCorrect || 0, r.quizWrong || 0, r.moves || 0, r.score || 0
        ]);
        const csv = '\uFEFF' + [header, ...rows].map(line => line.map(v => `"${String(v).replace(/"/g, '""')}"`).join(',')).join('\n');
        const blob = new Blob([csv], { type: 'text/csv;charset=utf-8;' });
        const url = URL.createObjectURL(blob);
        const a = document.createElement('a');
        a.href = url;
        a.download = `waurimal_chess_records_${new Date().toISOString().slice(0, 10)}.csv`;
        a.click();
        URL.revokeObjectURL(url);
        toast('명예의 전당 CSV 파일이 저장되었습니다.', '📥');
    }

    // ───────────────────────────────────────────────────────────
    // 11. 이벤트 바인딩 & 초기화
    // ───────────────────────────────────────────────────────────
    function quitToLobby() {
        clearTimers();
        state.isPlaying = false;
        state.gameOver = false;
        state.quizActive = false;
        state.aiThinking = false;
        if ($('captureQuizDialog').open) $('captureQuizDialog').close();
        if ($('promotionDialog').open) $('promotionDialog').close();

        if (state.activeMode === 'online' || global.ChessMultiplayer.currentRoomId) {
            global.ChessMultiplayer.leaveRoom();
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

        // 상단 헤더
        $('btnHeaderHome').addEventListener('click', () => {
            global.ChessAudio.play('click');
            if (state.isPlaying && !confirm('진행 중인 체스 대국을 종료하고 로비로 돌아갈까요?')) return;
            quitToLobby();
        });

        $('btnToggleTTS').addEventListener('click', () => {
            const on = global.ChessAudio.toggleTTS();
            $('ttsStatusLabel').textContent = on ? '발음 ON' : '발음 OFF';
            toast(on ? '영어 원어민 발음이 켜졌습니다.' : '영어 원어민 발음이 꺼졌습니다.', on ? '🔊' : '🔇');
        });
        $('ttsStatusLabel').textContent = global.ChessAudio.ttsEnabled ? '발음 ON' : '발음 OFF';

        const openRules = () => {
            global.ChessAudio.play('click');
            $('ruleDialog').showModal();
        };
        $('btnOpenRules').addEventListener('click', openRules);
        $('btnHomeRules').addEventListener('click', openRules);

        $('btnOpenTeacherHeader').addEventListener('click', openTeacherDialog);
        $('btnHomeTeacher').addEventListener('click', openTeacherDialog);

        // 일반 모달 닫기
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

        // 잡기 퀴즈 모달은 ESC로 임의 취소(문제 리롤) 방지!
        $('captureQuizDialog').addEventListener('cancel', (e) => {
            e.preventDefault();
        });
        $('promotionDialog').addEventListener('cancel', (e) => {
            e.preventDefault();
        });

        // 퀴즈 발음 다시 듣기 & 포기 버튼
        $('btnQuizSpeak').addEventListener('click', () => {
            if (state.quizCurrentQuestion && state.quizCurrentQuestion.speakText) {
                global.ChessAudio.speakEnglish(state.quizCurrentQuestion.speakText, true);
            }
        });
        $('btnQuizGiveUp').addEventListener('click', () => {
            resolveCaptureQuiz(null, null, 'giveup');
        });

        // 퀴즈 1~4 키보드 단축키
        window.addEventListener('keydown', (e) => {
            if (!state.quizActive || state.quizAnswered || !$('captureQuizDialog').open) return;
            if (e.key >= '1' && e.key <= '4') {
                const idx = Number(e.key) - 1;
                const btn = $('quizChoicesGrid').querySelector(`button[data-choice-index="${idx}"]`);
                if (btn && !btn.disabled) btn.click();
            }
        });

        // 모드 탭 전환
        document.querySelectorAll('.mode-tab-btn').forEach(btn => {
            btn.addEventListener('click', () => selectLobbyMode(btn.dataset.mode));
        });

        // 메인 시작 버튼
        $('btnStartMainGame').addEventListener('click', () => {
            global.ChessAudio.play('click');
            if (state.selectedMode === 'ai' || state.selectedMode === 'local') {
                startOfflineGame(state.selectedMode);
            }
        });

        // 온라인 방 생성 / 입장
        $('btnCreateOnlineRoom').addEventListener('click', handleCreateOnlineRoom);
        $('btnJoinOnlineRoom').addEventListener('click', handleJoinOnlineRoom);
        $('joinRoomCodeInput').addEventListener('keydown', (e) => {
            if (e.key === 'Enter') handleJoinOnlineRoom();
        });

        // 대기방 버튼
        $('btnCopyCode').addEventListener('click', async () => {
            const code = $('waitingRoomCode').textContent.trim();
            try {
                await navigator.clipboard.writeText(code);
                toast(`방 코드 [${code}]가 복사되었습니다!`, '📋');
            } catch (e) {
                toast(`방 코드: ${code}`, '📋');
            }
        });

        $('btnStartOnlineGame').addEventListener('click', async () => {
            try {
                await global.ChessMultiplayer.startOnlineGame();
            } catch (err) {
                alert(err.message || '대국을 시작할 수 없습니다.');
            }
        });

        $('btnLeaveWaitingRoom').addEventListener('click', () => {
            global.ChessAudio.play('click');
            quitToLobby();
        });

        // 인게임 액션 버튼
        $('btnFlipBoard').addEventListener('click', () => {
            state.boardFlipped = !state.boardFlipped;
            global.ChessAudio.play('click');
            renderAllInGame();
        });
        $('btnUndoMove').addEventListener('click', handleUndo);
        $('btnResignGame').addEventListener('click', handleResign);
        $('btnQuitGame').addEventListener('click', () => {
            if (confirm('현재 대국을 종료하고 로비로 돌아갈까요?')) {
                quitToLobby();
            }
        });

        // 결과 화면 버튼
        $('btnPlayAgain').addEventListener('click', async () => {
            global.ChessAudio.play('click');
            if (state.activeMode === 'online') {
                await global.ChessMultiplayer.returnToWaitingRoom(true);
            } else if (state.activeMode === 'ai' || state.activeMode === 'local') {
                startOfflineGame(state.activeMode);
            }
        });
        $('btnBackToLobby').addEventListener('click', () => {
            global.ChessAudio.play('click');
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
            if (!confirm('명예의 전당에 저장된 모든 체스 기록을 영구 삭제할까요?')) return;
            await global.ChessMultiplayer.resetAllHofRecords();
            renderTeacherPanelData();
            toast('명예의 전당 기록이 초기화되었습니다.', '🗑️');
        });

        $('btnSaveCustomWords').addEventListener('click', () => {
            const raw = $('teacherCustomWordsInput').value || '';
            const parsed = [];
            raw.split(/\r?\n/).forEach(line => {
                const parts = line.split(',').map(s => s.trim());
                if (parts.length >= 2 && parts[0] && parts[1]) {
                    parsed.push({ en: parts[0], kr: parts[1] });
                }
            });
            global.ChessQuiz.saveCustomWords(parsed);
            toast(`교사 맞춤 체스 단어장 ${parsed.length}개 단어가 저장되었습니다!`, '📝');
        });
    }

    function init() {
        global.openCurriculumAdmin = openTeacherDialog;
        global.openTeacherMode = openTeacherDialog;

        bindEvents();
        syncProfileInputsFromSSO();

        global.ChessMultiplayer.onRoomChange = onOnlineRoomStateUpdate;
        global.ChessMultiplayer.subscribeHallOfFame((records, isCloud) => {
            state.hofRecords = records || [];
            state.hofCloudConnected = Boolean(isCloud);
            renderHallOfFame();
        });

        // URL ?room=1234 감지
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
