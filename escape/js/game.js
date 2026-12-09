/**
 * 와우리말 영어 방탈출: Escape the Weekend Festival!
 * 메인 게임 컨트롤러 (로비 · SSO · 6단계 인터랙티브 단서실 · 마을 지도 워커 · 탐정 노트 · 보너스 퍼즐 · 명예의 전당 · 학급 실시간 레이스 · 교사 모드)
 */
(function (global) {
    'use strict';

    const D = global.EscapeData;
    const AudioEngine = global.EscapeAudio;
    const Cloud = global.EscapeCloud;

    const DRAFT_STORAGE_KEY = 'waurimal_escape_draft_v1';

    const state = {
        screen: 'home', // home | classroom | game | result
        lobbyMode: 'solo', // solo | classroom
        difficulty: 'challenge', // challenge | guided
        isClassroomMode: false,
        classroomTimeLimitMin: 0,
        classroomStartedAt: 0,

        activeClueTab: 'race', // race | festival | map | culture | habit | album
        activeCard: 'A', // A..F
        activeBonusSet: 1,
        hofFilter: 'all',

        // 진행 데이터 (자동 저장)
        elapsedSec: 0,
        timerHandle: null,
        classroomTimerHandle: null,
        solvedCards: {}, // { A: true, ... }
        cardNotes: {}, // { A: { animal, place, item, friend, habit, number, name }, ... }
        raceRanks: { 1: '', 2: '', 3: '', 4: '', 5: '', 6: '' },
        crossedRaceLines: {},
        festivalMarks: {}, // { rowId: 'real' | 'trap' }
        directionMarks: {}, // { id: 'real' | 'trap' }
        cultureMemos: {}, // { id: { item, habit } }
        highlightedHabit: '',
        albumQuery: '',

        // 지도 워커 상태: START (x=3, y=0) facing S (0=N, 1=E, 2=S, 3=W)
        walker: { x: 3, y: 0, dir: 2, path: [{ x: 3, y: 0, dir: 2 }], lastStep: null },
        isDemoRunning: false,

        // 보너스 퍼즐 & 힌트
        solvedBonus: {}, // { b1_1: true, ... }
        strikeLettersState: {}, // { idx: true }
        revealedHints: {}, // { hint_race: true, ... }
        freeHintsGiven: 0,
        hintPenaltyCount: 0,
        escaped: false,
        finalScoreReport: null
    };

    // ─────────────────────────────────────────────────────────────
    // 유틸리티
    // ─────────────────────────────────────────────────────────────
    function $(id) {
        return document.getElementById(id);
    }

    function esc(str) {
        if (global.WaurimalSanitize) return global.WaurimalSanitize(str);
        return String(str == null ? '' : str)
            .replace(/&/g, '&amp;')
            .replace(/</g, '&lt;')
            .replace(/>/g, '&gt;')
            .replace(/"/g, '&quot;')
            .replace(/'/g, '&#39;');
    }

    function maskName(name) {
        if (global.WaurimalMask && typeof global.WaurimalMask.maskStudentName === 'function') {
            return global.WaurimalMask.maskStudentName(name);
        }
        const s = String(name || '탐정').trim();
        if (s.length <= 1) return s;
        if (s.length === 2) return s[0] + 'O';
        return s[0] + 'O'.repeat(s.length - 2) + s[s.length - 1];
    }

    function formatTime(totalSec) {
        const s = Math.max(0, Math.floor(Number(totalSec) || 0));
        const m = Math.floor(s / 60);
        const r = s % 60;
        return `${String(m).padStart(2, '0')}:${String(r).padStart(2, '0')}`;
    }

    function formatTimeKorean(totalSec) {
        const s = Math.max(0, Math.floor(Number(totalSec) || 0));
        const m = Math.floor(s / 60);
        const r = s % 60;
        return m > 0 ? `${m}분 ${r}초` : `${r}초`;
    }

    let toastTimer = null;
    function showToast(msg, isError = false) {
        const el = $('escapeToast');
        if (!el) return;
        el.textContent = msg;
        el.className = isError
            ? 'px-4 py-2.5 rounded-2xl bg-rose-950/95 border border-rose-400/70 text-rose-100 text-xs sm:text-sm font-bold shadow-2xl show'
            : 'px-4 py-2.5 rounded-2xl bg-slate-900/95 border border-amber-400/60 text-amber-200 text-xs sm:text-sm font-bold shadow-2xl show';
        clearTimeout(toastTimer);
        toastTimer = setTimeout(() => {
            el.classList.remove('show');
        }, 2800);
    }

    function getStudentProfile() {
        const grade = $('studentGradeSelect') ? $('studentGradeSelect').value : '6';
        const classNum = $('studentClassSelect') ? $('studentClassSelect').value : '1';
        const studentNum = $('studentNumInput') ? $('studentNumInput').value.trim() : '';
        const name = $('globalStudentNameInput') ? $('globalStudentNameInput').value.trim() : '';
        return {
            grade,
            classNum,
            studentNum,
            name: name || '익명 탐정',
            rawName: name
        };
    }

    function syncStudentProfileFromSSO() {
        if (!global.WaurimalStudent || typeof global.WaurimalStudent.get !== 'function') return;
        const prof = global.WaurimalStudent.get();
        if (!prof) return;
        if (prof.grade && $('studentGradeSelect')) $('studentGradeSelect').value = String(prof.grade);
        if (prof.classNum && $('studentClassSelect')) $('studentClassSelect').value = String(prof.classNum);
        if (prof.studentNum && $('studentNumInput')) $('studentNumInput').value = String(prof.studentNum);
        if (prof.name && $('globalStudentNameInput')) $('globalStudentNameInput').value = String(prof.name);
    }

    function saveStudentProfileToSSO() {
        const p = getStudentProfile();
        if (!p.rawName) {
            showToast('이름을 입력한 뒤 저장해 주세요!', true);
            if ($('globalStudentNameInput')) $('globalStudentNameInput').focus();
            return false;
        }
        if (global.WaurimalProfanity && global.WaurimalProfanity.check(p.rawName)) {
            showToast('바른 한글·영문 실명을 입력해 주세요.', true);
            return false;
        }
        if (global.WaurimalStudent && typeof global.WaurimalStudent.save === 'function') {
            global.WaurimalStudent.save({
                grade: p.grade,
                classNum: p.classNum,
                studentNum: p.studentNum,
                name: p.rawName
            });
        }
        AudioEngine.play('click');
        showToast(`${p.grade}학년 ${p.classNum}반 ${p.rawName} 탐정 프로필 저장 완료!`);
        return true;
    }

    // ─────────────────────────────────────────────────────────────
    // 로컬 자동 저장 / 복구
    // ─────────────────────────────────────────────────────────────
    function initEmptyCardNotes() {
        const notes = {};
        D.MYSTERY_CARDS.forEach((c) => {
            notes[c.card] = { animal: '', place: '', item: '', friend: '', habit: '', number: '', name: '' };
        });
        return notes;
    }

    function saveDraft() {
        if (state.escaped) return;
        try {
            const payload = {
                difficulty: state.difficulty,
                elapsedSec: state.elapsedSec,
                solvedCards: state.solvedCards,
                cardNotes: state.cardNotes,
                raceRanks: state.raceRanks,
                crossedRaceLines: state.crossedRaceLines,
                festivalMarks: state.festivalMarks,
                directionMarks: state.directionMarks,
                cultureMemos: state.cultureMemos,
                solvedBonus: state.solvedBonus,
                revealedHints: state.revealedHints,
                freeHintsGiven: state.freeHintsGiven,
                hintPenaltyCount: state.hintPenaltyCount,
                savedAt: Date.now()
            };
            localStorage.setItem(DRAFT_STORAGE_KEY, JSON.stringify(payload));
        } catch (e) {}
    }

    function loadDraftMeta() {
        try {
            const raw = localStorage.getItem(DRAFT_STORAGE_KEY);
            if (!raw) return null;
            const parsed = JSON.parse(raw);
            if (!parsed || typeof parsed !== 'object') return null;
            return parsed;
        } catch (e) {
            return null;
        }
    }

    function clearDraft() {
        try {
            localStorage.removeItem(DRAFT_STORAGE_KEY);
        } catch (e) {}
    }

    function updateLobbyResumeUI() {
        const draft = loadDraftMeta();
        const textEl = $('resumeStatusText');
        const resetBtn = $('btnResetSavedDraft');
        const startLabel = $('startSoloBtnLabel');
        if (!textEl) return;
        if (draft) {
            const solvedCnt = Object.keys(draft.solvedCards || {}).filter((k) => draft.solvedCards[k]).length;
            textEl.textContent = `이어하기 가능 (${solvedCnt}/6 해독 · ${formatTime(draft.elapsedSec || 0)})`;
            if (resetBtn) resetBtn.classList.remove('hidden');
            if (startLabel) startLabel.textContent = '저장된 탐정 노트로 이어하기 🚀';
        } else {
            textEl.textContent = '새 탐정 노트 준비 완료';
            if (resetBtn) resetBtn.classList.add('hidden');
            if (startLabel) startLabel.textContent = '방탈출 미션 시작하기 🚀';
        }
    }

    function resetGameState(difficulty = 'challenge') {
        state.difficulty = difficulty;
        state.elapsedSec = 0;
        state.solvedCards = {};
        state.cardNotes = initEmptyCardNotes();
        state.raceRanks = { 1: '', 2: '', 3: '', 4: '', 5: '', 6: '' };
        state.crossedRaceLines = {};
        state.festivalMarks = {};
        state.directionMarks = {};
        state.cultureMemos = {};
        state.highlightedHabit = '';
        state.albumQuery = '';
        state.walker = { x: 3, y: 0, dir: 2, path: [{ x: 3, y: 0, dir: 2 }], lastStep: null };
        state.solvedBonus = {};
        state.strikeLettersState = {};
        state.revealedHints = {};
        state.freeHintsGiven = difficulty === 'guided' ? 2 : 0;
        state.hintPenaltyCount = 0;
        state.escaped = false;
        state.finalScoreReport = null;
        state.activeClueTab = 'race';
        state.activeCard = 'A';
    }

    function restoreDraftIntoState(draft) {
        resetGameState(draft.difficulty || 'challenge');
        state.elapsedSec = Number(draft.elapsedSec) || 0;
        state.solvedCards = draft.solvedCards || {};
        state.cardNotes = Object.assign(initEmptyCardNotes(), draft.cardNotes || {});
        state.raceRanks = Object.assign({ 1: '', 2: '', 3: '', 4: '', 5: '', 6: '' }, draft.raceRanks || {});
        state.crossedRaceLines = draft.crossedRaceLines || {};
        state.festivalMarks = draft.festivalMarks || {};
        state.directionMarks = draft.directionMarks || {};
        state.cultureMemos = draft.cultureMemos || {};
        state.solvedBonus = draft.solvedBonus || {};
        state.revealedHints = draft.revealedHints || {};
        state.freeHintsGiven = Number(draft.freeHintsGiven) || 0;
        state.hintPenaltyCount = Number(draft.hintPenaltyCount) || 0;
    }

    // ─────────────────────────────────────────────────────────────
    // 화면 전환 & 타이머
    // ─────────────────────────────────────────────────────────────
    function showScreen(name) {
        state.screen = name;
        ['home', 'classroom', 'game', 'result'].forEach((s) => {
            const el = $('screen-' + s);
            if (el) el.classList.toggle('hidden', s !== name);
        });
        if (name === 'home') {
            stopTimer();
            updateLobbyResumeUI();
        }
        window.scrollTo({ top: 0, behavior: 'smooth' });
    }

    function startTimer() {
        stopTimer();
        state.timerHandle = setInterval(() => {
            if (state.screen !== 'game' || state.escaped) return;
            state.elapsedSec += 1;
            updateTopHud();
            if (state.elapsedSec % 10 === 0) {
                saveDraft();
            }
        }, 1000);
    }

    function stopTimer() {
        if (state.timerHandle) {
            clearInterval(state.timerHandle);
            state.timerHandle = null;
        }
    }

    function getHintTokenBalance() {
        const bonusCount = Object.keys(state.solvedBonus).filter((k) => state.solvedBonus[k]).length;
        const earnedFromBonus = Math.floor(bonusCount / 2);
        const revealedCount = Object.keys(state.revealedHints).filter((k) => state.revealedHints[k]).length;
        const spentTokens = Math.max(0, revealedCount - state.hintPenaltyCount);
        return Math.max(0, state.freeHintsGiven + earnedFromBonus - spentTokens);
    }

    // ─────────────────────────────────────────────────────────────
    // 상단 HUD & 최종 암호 스트립
    // ─────────────────────────────────────────────────────────────
    function updateTopHud() {
        const timerEl = $('gameTimerText');
        if (timerEl) {
            if (state.isClassroomMode && state.classroomTimeLimitMin > 0 && state.classroomStartedAt > 0) {
                const limitSec = state.classroomTimeLimitMin * 60;
                const elapsed = Math.floor((Date.now() - state.classroomStartedAt) / 1000);
                const remain = Math.max(0, limitSec - elapsed);
                timerEl.textContent = `남은 ${formatTime(remain)}`;
            } else {
                timerEl.textContent = formatTime(state.elapsedSec);
            }
        }
        const solvedCnt = Object.keys(state.solvedCards).filter((k) => state.solvedCards[k]).length;
        if ($('solvedCountText')) $('solvedCountText').textContent = `${solvedCnt} / 6`;
        if ($('hintTokenCount')) $('hintTokenCount').textContent = `${getHintTokenBalance()}장`;

        const bonusCnt = Object.keys(state.solvedBonus).filter((k) => state.solvedBonus[k]).length;
        if ($('bonusBadgeCount')) $('bonusBadgeCount').textContent = `(${bonusCnt}/12)`;

        const roomBadge = $('roomBadgeInGame');
        if (roomBadge) {
            if (state.isClassroomMode && Cloud.currentRoomId) {
                roomBadge.textContent = `📡 방 ${Cloud.currentRoomId}`;
                roomBadge.classList.remove('hidden');
            } else {
                roomBadge.classList.add('hidden');
            }
        }

        // A~F 최종 암호 스트립
        const strip = $('topLockStrip');
        if (strip) {
            strip.innerHTML = D.MYSTERY_CARDS.map((c) => {
                const isSolved = Boolean(state.solvedCards[c.card]);
                return `
                    <button type="button" data-jump-card="${c.card}" class="lock-slot ${isSolved ? 'solved' : ''} cursor-pointer" title="Card ${c.card} ${isSolved ? '(' + c.name + ')' : '미해독'}">
                        <span class="text-[9px] font-bold ${isSolved ? 'text-emerald-300' : 'text-slate-500'}">${c.card}</span>
                        <span class="text-base font-black leading-none ${isSolved ? 'text-amber-300' : 'text-slate-600'}">${isSolved ? c.letter : '?'}</span>
                    </button>
                `;
            }).join('');
        }
    }

    // ─────────────────────────────────────────────────────────────
    // 단서 자료실 6단계 렌더링
    // ─────────────────────────────────────────────────────────────
    function setActiveClueTab(tab) {
        state.activeClueTab = tab;
        document.querySelectorAll('.clue-tab-btn').forEach((btn) => {
            const active = btn.getAttribute('data-clue-tab') === tab;
            btn.classList.toggle('active', active);
            if (!active) {
                btn.classList.add('text-slate-300');
            } else {
                btn.classList.remove('text-slate-300');
            }
        });
        renderClueContent();
    }

    function renderClueContent() {
        const area = $('clueContentArea');
        if (!area) return;

        if (state.activeClueTab === 'race') {
            renderRaceClue(area);
        } else if (state.activeClueTab === 'festival') {
            renderFestivalClue(area);
        } else if (state.activeClueTab === 'map') {
            renderMapClue(area);
        } else if (state.activeClueTab === 'culture') {
            renderCultureClue(area);
        } else if (state.activeClueTab === 'habit') {
            renderHabitClue(area);
        } else if (state.activeClueTab === 'album') {
            renderAlbumClue(area);
        }
    }

    // [1단계] 포토 피니시 & 경주 기록 (L8)
    function renderRaceClue(area) {
        const lanes = [
            { id: 'pig',   top: '46%', startLeft: '6%',  finishLeft: '74%' },
            { id: 'tiger', top: '54%', startLeft: '8%',  finishLeft: '78%' },
            { id: 'cat',   top: '62%', startLeft: '7%',  finishLeft: '75%' },
            { id: 'lion',  top: '70%', startLeft: '9%',  finishLeft: '79%' },
            { id: 'bear',  top: '78%', startLeft: '6%',  finishLeft: '76%' },
            { id: 'dog',   top: '86%', startLeft: '8%',  finishLeft: '77%' }
        ];

        const runnerHtml = lanes
            .map((lane) => {
                const animal = D.ANIMALS.find((a) => a.id === lane.id);
                return `
                    <div class="race-runner" data-runner="${animal.id}" style="top: ${lane.top}; left: ${lane.finishLeft}; transform: translateY(-50%);">
                        <img src="${animal.img}" alt="${animal.name}">
                    </div>
                `;
            })
            .join('');

        const reportHtml = D.RACE_REPORT.map((r) => {
            const crossed = Boolean(state.crossedRaceLines[r.num]);
            return `
                <div class="flex items-start justify-between gap-2 p-2.5 rounded-xl bg-slate-900/90 border border-slate-800 ${crossed ? 'memo-crossed' : ''}">
                    <div class="flex items-start gap-2.5 flex-1">
                        <span class="w-6 h-6 rounded-lg bg-amber-500/20 text-amber-300 border border-amber-500/35 flex items-center justify-center text-xs font-black shrink-0">${r.num}</span>
                        <p class="text-xs sm:text-sm font-semibold text-slate-100 leading-relaxed">${esc(r.text)}</p>
                    </div>
                    <div class="flex items-center gap-1 shrink-0">
                        <button type="button" data-speak="${esc(r.text)}" class="px-2 py-1 rounded-lg bg-slate-800 hover:bg-slate-700 text-sky-300 text-xs cursor-pointer" title="원어민 발음 듣기">🔊</button>
                        <button type="button" data-toggle-race-cross="${r.num}" class="px-2 py-1 rounded-lg ${crossed ? 'bg-rose-500/30 text-rose-200 border border-rose-500/50' : 'bg-slate-800 text-slate-400 hover:text-rose-300'} text-[11px] font-bold cursor-pointer" title="함정 문장 취소선 메모">${crossed ? '복원' : '함정?'}</button>
                    </div>
                </div>
            `;
        }).join('');

        const ordLabels = ['1st (first · Card C)', '2nd (second · Card E)', '3rd (third · Card A)', '4th (fourth · Card F)', '5th (fifth · Card D)', '6th (sixth · Card B)'];
        const rankSelects = [1, 2, 3, 4, 5, 6]
            .map((rank, i) => {
                const val = state.raceRanks[rank] || '';
                const opts = ['<option value="">동물 선택</option>']
                    .concat(
                        D.ANIMALS.map(
                            (a) => `<option value="${a.id}" ${val === a.id ? 'selected' : ''}>${a.name} (${a.kr})</option>`
                        )
                    )
                    .join('');
                return `
                    <div class="p-2 rounded-xl bg-slate-950/90 border border-slate-800 space-y-1">
                        <label class="block text-[10px] font-black text-amber-300">${ordLabels[i]}</label>
                        <select data-race-rank="${rank}" class="w-full px-2 py-1.5 rounded-lg bg-slate-900 border border-slate-700 text-xs font-bold text-white cursor-pointer">${opts}</select>
                    </div>
                `;
            })
            .join('');

        area.innerHTML = `
            <div class="space-y-4">
                <div class="flex items-center justify-between flex-wrap gap-2">
                    <div>
                        <h3 class="font-black text-base text-amber-300">🏁 1단계: Photo Finish! & Race Report (L8 비교)</h3>
                        <p class="text-xs text-slate-400">결승선에 동시에 들어와 순위가 안 보여요! 경주 기록원의 메모로 1~6등을 추리하세요. (함정 2개 주의!)</p>
                    </div>
                    <button type="button" id="btnReplayRace" class="px-3 py-1.5 rounded-xl bg-amber-500 hover:bg-amber-400 text-slate-950 font-black text-xs shadow cursor-pointer">
                        ▶ Ready, Go! 경주 보기
                    </button>
                </div>

                <div class="race-stage" id="raceStageBox">
                    <img src="assets/race_track.png" alt="달리기 트랙" class="race-bg">
                    <div id="raceBannerOverlay" class="absolute top-2.5 left-1/2 -translate-x-1/2 px-3.5 py-1 rounded-full bg-slate-950/80 border border-amber-400/60 text-amber-300 text-xs font-black backdrop-blur-sm">
                        📸 Photo Finish! Who came first? Read the Race Report!
                    </div>
                    ${runnerHtml}
                </div>

                <div class="space-y-2">
                    <div class="flex items-center justify-between">
                        <div class="text-xs font-black text-white">📝 Race Report (경주 기록원의 메모 · 6문장)</div>
                        <span class="text-[11px] text-slate-400">경주와 상관없는 함정 문장은 [함정?] 버튼으로 지워 보세요</span>
                    </div>
                    <div class="space-y-1.5">${reportHtml}</div>
                </div>

                <div class="p-3.5 rounded-2xl bg-slate-900/90 border border-amber-500/35 space-y-3">
                    <div class="flex items-center justify-between flex-wrap gap-2">
                        <div class="text-xs font-black text-amber-300">🏅 내가 추리한 경주 순위 메모</div>
                        <button type="button" id="btnSyncRaceToNotes" class="px-3 py-1.5 rounded-xl bg-emerald-500 hover:bg-emerald-400 text-slate-950 font-black text-[11px] cursor-pointer">
                            📋 탐정 노트(A~F)에 동물 자동 채우기
                        </button>
                    </div>
                    <div class="grid grid-cols-2 sm:grid-cols-3 gap-2">${rankSelects}</div>
                </div>
            </div>
        `;
    }

    function replayRaceAnimation() {
        AudioEngine.play('click');
        AudioEngine.speakEnglish('Ready, go! Photo finish! Who came first?');
        const runners = document.querySelectorAll('.race-runner');
        const banner = $('raceBannerOverlay');
        if (banner) banner.textContent = '🚦 Ready... Go!!';
        runners.forEach((el) => {
            el.style.transition = 'none';
            el.style.left = '5%';
        });
        requestAnimationFrame(() => {
            requestAnimationFrame(() => {
                runners.forEach((el, idx) => {
                    el.style.transition = `left ${0.95 + idx * 0.04}s cubic-bezier(0.22, 1, 0.36, 1)`;
                    el.style.left = `${73 + (idx % 3) * 2.5}%`;
                });
                setTimeout(() => {
                    if (banner) banner.textContent = '📸 Photo Finish! 순위는 Race Report로 추리하세요!';
                }, 1150);
            });
        });
    }

    // [2단계] 동물 친구 초대장 6장 & 주말 축제 안내문 (L7·L9)
    function renderFestivalClue(area) {
        const inviteHtml = D.INVITATIONS.map((inv) => {
            const fullSpeech = inv.lines.join(' ');
            return `
                <div class="p-3 rounded-2xl bg-slate-900/90 border border-slate-700/90 hover:border-amber-400/50 transition space-y-2">
                    <div class="flex items-center justify-between gap-2">
                        <div class="flex items-center gap-2">
                            <img src="${inv.img}" alt="${inv.animal}" class="w-9 h-9 object-contain bg-slate-950/70 rounded-xl p-1 border border-slate-700">
                            <span class="font-black text-sm text-amber-300 capitalize">${inv.animal}'s Invitation</span>
                        </div>
                        <button type="button" data-speak="${esc(fullSpeech)}" class="px-2 py-1 rounded-lg bg-slate-800 hover:bg-slate-700 text-sky-300 text-xs cursor-pointer" title="초대장 읽어주기">🔊</button>
                    </div>
                    <div class="text-xs text-slate-200 leading-relaxed space-y-0.5 pl-1 border-l-2 border-amber-500/40">
                        ${inv.lines.map((l) => `<div>${esc(l)}</div>`).join('')}
                    </div>
                </div>
            `;
        }).join('');

        const rowsHtml = D.FESTIVAL_GUIDE.map((row) => {
            const mark = state.festivalMarks[row.id] || '';
            const rowCls =
                mark === 'real'
                    ? 'bg-emerald-500/20 text-emerald-100'
                    : mark === 'trap'
                    ? 'bg-rose-950/40 text-slate-500 line-through'
                    : 'hover:bg-slate-800/70 text-slate-200';
            const badge =
                mark === 'real'
                    ? '<span class="text-emerald-300 font-black">✅ 진짜</span>'
                    : mark === 'trap'
                    ? '<span class="text-rose-400 font-bold">❌ 취소</span>'
                    : '<span class="text-slate-500">표시</span>';
            return `
                <tr data-festival-row="${row.id}" class="border-b border-slate-800 cursor-pointer transition ${rowCls}">
                    <td class="py-2 px-2.5 font-bold">${esc(row.event)}</td>
                    <td class="py-2 px-2 text-center">${esc(row.day)}</td>
                    <td class="py-2 px-2 text-center font-mono">${esc(row.time)}</td>
                    <td class="py-2 px-2.5 font-black text-amber-300">${esc(row.place)}</td>
                    <td class="py-2 px-2 text-center text-[11px]">${badge}</td>
                </tr>
            `;
        }).join('');

        area.innerHTML = `
            <div class="space-y-4">
                <div>
                    <h3 class="font-black text-base text-sky-300">✉️ 2단계: 동물 친구 초대장 & Weekend Festival Guide (L7·L9)</h3>
                    <p class="text-xs text-slate-400">초대장에는 장소가 없어요! 같은 행사가 두 번 열리니 <strong>요일과 시간</strong>이 일치하는 진짜 장소를 찾으세요.</p>
                </div>

                <div class="grid grid-cols-1 sm:grid-cols-2 gap-2.5">${inviteHtml}</div>

                <div class="p-3.5 rounded-2xl bg-slate-900/95 border border-sky-500/35 space-y-2.5">
                    <div class="flex items-center justify-between flex-wrap gap-2">
                        <div class="text-xs font-black text-sky-300">📋 Weekend Festival Guide (클릭해서 진짜✅ / 취소❌ 표시 메모)</div>
                    </div>
                    <div class="overflow-x-auto">
                        <table class="w-full text-xs text-left border-collapse">
                            <thead>
                                <tr class="bg-slate-950 text-amber-300 border-b border-slate-700">
                                    <th class="py-2 px-2.5">Event</th>
                                    <th class="py-2 px-2 text-center">Day</th>
                                    <th class="py-2 px-2 text-center">Time</th>
                                    <th class="py-2 px-2.5">Place</th>
                                    <th class="py-2 px-2 text-center">메모</th>
                                </tr>
                            </thead>
                            <tbody>${rowsHtml}</tbody>
                        </table>
                    </div>
                    <p class="text-[11px] text-amber-200/80 bg-amber-500/10 border border-amber-500/25 rounded-xl px-3 py-2">
                        ※ Dog's birthday party was moved to a new day. The other party time is cancelled! (어느 쪽이 진짜인지는 초대장에서 확인)
                    </p>
                </div>
            </div>
        `;
    }

    // [3단계] 마을 지도 워커 + 길 안내 암호 12개 (L5)
    function getSideBuildings(step) {
        if (!step) return { left: '-', right: '-' };
        const { fromX, fromY, toX, toY, dir } = step;
        // 4 rows (r: 0..3) x 6 cols (c: 0..5)
        // Movement from (fromX, fromY) to (toX, toY)
        let leftCell = null;
        let rightCell = null;
        if (dir === 2) {
            // South: y increases fromY -> toY, along vertical road x=fromX
            // Block on East (x) is Left; Block on West (x-1) is Right
            leftCell = { r: fromY, c: fromX };
            rightCell = { r: fromY, c: fromX - 1 };
        } else if (dir === 0) {
            // North: y decreases fromY -> toY (toY = fromY - 1)
            // Block on West (x-1) is Left; Block on East (x) is Right
            leftCell = { r: toY, c: fromX - 1 };
            rightCell = { r: toY, c: fromX };
        } else if (dir === 1) {
            // East: x increases fromX -> toX, along horizontal road y=fromY
            // Block on North (y-1) is Left; Block on South (y) is Right
            leftCell = { r: fromY - 1, c: fromX };
            rightCell = { r: fromY, c: fromX };
        } else if (dir === 3) {
            // West: x decreases fromX -> toX (toX = fromX - 1)
            // Block on South (y) is Left; Block on North (y-1) is Right
            leftCell = { r: fromY, c: toX };
            rightCell = { r: fromY - 1, c: toX };
        }

        const readLabel = (cell) => {
            if (!cell || cell.r < 0 || cell.r >= 4 || cell.c < 0 || cell.c >= 6) return '(지도 밖)';
            const b = D.TOWN_MAP_GRID[cell.r][cell.c];
            if (b.label) return `${b.icon} ${b.label}`;
            return b.icon ? `${b.icon} 나무` : '(빈 블록)';
        };
        return { left: readLabel(leftCell), right: readLabel(rightCell) };
    }

    function buildTownMapSVG() {
        // Coordinate system: roads at x=0..6, y=0..4
        const padX = 44;
        const padY = 48;
        const blockW = 94;
        const blockH = 74;
        const road = 26;
        const stepX = blockW + road;
        const stepY = blockH + road;
        const svgW = padX * 2 + 6 * blockW + 5 * road;
        const svgH = padY + 24 + 4 * blockH + 3 * road;

        const interX = (x) => padX - road / 2 + x * stepX;
        const interY = (y) => padY - road / 2 + y * stepY;

        let blocksSvg = '';
        for (let r = 0; r < 4; r++) {
            for (let c = 0; c < 6; c++) {
                const cell = D.TOWN_MAP_GRID[r][c];
                const bx = padX + c * stepX;
                const by = padY + r * stepY;
                const fill = cell.isExample ? '#fce7f3' : cell.isBuilding ? '#cbd5e1' : '#94a3b8';
                blocksSvg += `<rect x="${bx}" y="${by}" width="${blockW}" height="${blockH}" rx="8" fill="${fill}" stroke="#64748b" stroke-width="1.5"/>`;
                if (cell.icon) {
                    blocksSvg += `<text x="${bx + blockW / 2}" y="${by + (cell.label ? 34 : 46)}" text-anchor="middle" font-size="${cell.label ? 26 : 28}">${cell.icon}</text>`;
                }
                if (cell.label) {
                    blocksSvg += `
                        <rect x="${bx + 4}" y="${by + 48}" width="${blockW - 8}" height="20" rx="4" fill="#ffffff" stroke="#2563eb" stroke-width="1.2"/>
                        <text x="${bx + blockW / 2}" y="${by + 62}" text-anchor="middle" font-size="10.5" font-weight="800" fill="#0f172a">${esc(cell.label)}</text>
                    `;
                }
            }
        }

        // START arrow at (x=3, y=0)
        const sx = interX(3);
        const sy = interY(0);
        const startSvg = `
            <g>
                <line x1="${sx}" y1="8" x2="${sx}" y2="${sy - 6}" stroke="#dc2626" stroke-width="5" stroke-linecap="round"/>
                <polygon points="${sx},${sy + 4} ${sx - 9},${sy - 10} ${sx + 9},${sy - 10}" fill="#dc2626"/>
                <text x="${sx + 14}" y="22" font-size="13" font-weight="900" fill="#dc2626">START</text>
            </g>
        `;

        // Walker path polyline
        let pathSvg = '';
        if (state.walker.path.length > 1) {
            const pts = state.walker.path.map((p) => `${interX(p.x)},${interY(p.y)}`).join(' ');
            pathSvg += `<polyline points="${pts}" fill="none" stroke="#f59e0b" stroke-width="6" stroke-linecap="round" stroke-linejoin="round" opacity="0.9"/>`;
            state.walker.path.forEach((p, idx) => {
                if (idx > 0 && idx < state.walker.path.length - 1) {
                    pathSvg += `<circle cx="${interX(p.x)}" cy="${interY(p.y)}" r="4.5" fill="#d97706"/>`;
                }
            });
        }

        // Current walker marker with facing arrow
        const wx = interX(state.walker.x);
        const wy = interY(state.walker.y);
        const rot = state.walker.dir * 90; // 0=N, 90=E, 180=S, 270=W
        const walkerSvg = `
            <g transform="translate(${wx}, ${wy}) rotate(${rot})">
                <circle r="13" fill="#0f172a" stroke="#fbbf24" stroke-width="3"/>
                <polygon points="0,-9 6,6 0,2 -6,6" fill="#fbbf24"/>
            </g>
        `;

        return `
            <svg viewBox="0 0 ${svgW} ${svgH}" class="town-map-svg" role="img" aria-label="Town Map 인터랙티브 지도">
                <rect width="${svgW}" height="${svgH}" fill="#f8fafc"/>
                ${blocksSvg}
                ${startSvg}
                ${pathSvg}
                ${walkerSvg}
            </svg>
        `;
    }

    function renderMapClue(area) {
        const sides = getSideBuildings(state.walker.lastStep);
        const dirNames = ['북쪽 ↑', '동쪽 →', '남쪽 ↓', '서쪽 ←'];

        const cipherHtml = D.DIRECTION_CIPHERS.map((d) => {
            const mark = state.directionMarks[d.id] || '';
            const cls =
                mark === 'real'
                    ? 'border-emerald-400/70 bg-emerald-500/15'
                    : mark === 'trap'
                    ? 'border-rose-500/30 bg-slate-950/60 memo-crossed'
                    : 'border-slate-800 bg-slate-900/90 hover:border-slate-600';
            return `
                <div class="p-2.5 rounded-xl border transition space-y-1.5 ${cls}">
                    <div class="flex items-start justify-between gap-2">
                        <p class="text-xs text-slate-200 leading-relaxed flex-1">${esc(d.text)}</p>
                        <div class="flex items-center gap-1 shrink-0">
                            <button type="button" data-speak="${esc(d.text)}" class="px-2 py-1 rounded-lg bg-slate-800 hover:bg-slate-700 text-sky-300 text-xs cursor-pointer" title="길 안내 듣기">🔊</button>
                            <button type="button" data-mark-dir="${d.id}" class="px-2 py-1 rounded-lg bg-slate-800 hover:bg-slate-700 text-[11px] font-bold text-slate-300 cursor-pointer" title="메모 표시">${mark === 'real' ? '✅' : mark === 'trap' ? '❌' : '메모'}</button>
                        </div>
                    </div>
                    <div class="flex items-center justify-between text-xs pt-1 border-t border-slate-800/70">
                        <span class="text-slate-400 text-[11px]">도착 물건:</span>
                        <span class="font-black text-amber-300 text-sm">= ${esc(d.item)}</span>
                    </div>
                </div>
            `;
        }).join('');

        area.innerHTML = `
            <div class="space-y-4">
                <div class="flex items-center justify-between flex-wrap gap-2">
                    <div>
                        <h3 class="font-black text-base text-emerald-300">🗺️ 3단계: Town Map & 길 안내 암호 (L5)</h3>
                        <p class="text-xs text-slate-400">START 화살표(남쪽)에서 직접 한 블록씩 걸어가며 진짜 장소에 도착하는 문장의 물건을 찾으세요!</p>
                    </div>
                    <div class="flex gap-1.5">
                        <button type="button" id="btnDemoPinkTree" class="px-2.5 py-1.5 rounded-xl bg-pink-500/20 hover:bg-pink-500/30 text-pink-200 border border-pink-500/40 text-[11px] font-bold cursor-pointer">🌸 예시 시범</button>
                        <button type="button" id="btnOpenRawMap" class="px-2.5 py-1.5 rounded-xl bg-slate-800 hover:bg-slate-700 text-slate-200 border border-slate-700 text-[11px] font-bold cursor-pointer">🖼️ 원본 지도</button>
                    </div>
                </div>

                <!-- 예시 안내 -->
                <div class="px-3 py-2 rounded-xl bg-pink-500/10 border border-pink-500/30 text-[11px] text-pink-200 flex items-center justify-between gap-2 flex-wrap">
                    <span><strong>Example:</strong> Go straight one block and turn right. Go straight three blocks. It's on your left. = <strong>Pink tree</strong></span>
                    <button type="button" data-speak="Go straight one block and turn right. Go straight three blocks. It's on your left." class="px-2 py-0.5 rounded bg-slate-900 text-sky-300 cursor-pointer">🔊</button>
                </div>

                <!-- 인터랙티브 지도 -->
                <div class="town-map-wrap" id="townMapContainer">
                    ${buildTownMapSVG()}
                </div>

                <!-- 탐정 워커 조작 패널 -->
                <div class="p-3 rounded-2xl bg-slate-900/95 border border-emerald-500/35 space-y-2.5">
                    <div class="flex items-center justify-between flex-wrap gap-2 text-xs">
                        <div class="font-bold text-slate-300">
                            🧭 탐정 이동 조작 · 현재 방향: <span class="text-amber-300 font-black">${dirNames[state.walker.dir]}</span>
                            (${state.walker.path.length - 1}블록 이동)
                        </div>
                        <div class="flex items-center gap-2 text-[11px]">
                            <span class="px-2 py-0.5 rounded-lg bg-slate-950 border border-slate-700 text-sky-300">⬅️ 내 왼쪽: <strong>${esc(sides.left)}</strong></span>
                            <span class="px-2 py-0.5 rounded-lg bg-slate-950 border border-slate-700 text-rose-300">➡️ 내 오른쪽: <strong>${esc(sides.right)}</strong></span>
                        </div>
                    </div>
                    <div class="grid grid-cols-2 sm:grid-cols-5 gap-1.5">
                        <button type="button" id="btnWalkStraight" class="py-2 px-3 rounded-xl bg-emerald-500 hover:bg-emerald-400 text-slate-950 font-black text-xs cursor-pointer">⬆️ 직진 1블록</button>
                        <button type="button" id="btnTurnLeft" class="py-2 px-3 rounded-xl bg-sky-500/25 hover:bg-sky-500/40 text-sky-200 border border-sky-500/40 font-black text-xs cursor-pointer">↺ 왼쪽 (Left)</button>
                        <button type="button" id="btnTurnRight" class="py-2 px-3 rounded-xl bg-amber-500/25 hover:bg-amber-500/40 text-amber-200 border border-amber-500/40 font-black text-xs cursor-pointer">↻ 오른쪽 (Right)</button>
                        <button type="button" id="btnWalkUndo" class="py-2 px-3 rounded-xl bg-slate-800 hover:bg-slate-700 text-slate-200 font-bold text-xs cursor-pointer">↩️ 뒤로</button>
                        <button type="button" id="btnWalkReset" class="col-span-2 sm:col-span-1 py-2 px-3 rounded-xl bg-rose-500/20 hover:bg-rose-500/35 text-rose-200 border border-rose-500/40 font-bold text-xs cursor-pointer">🔄 START</button>
                    </div>
                </div>

                <!-- 12개 길 안내 암호 -->
                <div class="space-y-2">
                    <div class="text-xs font-black text-white">📜 Where Does It Go? 길 안내 암호 (12개 · 앞부분이 같은 함정 주의!)</div>
                    <div class="grid grid-cols-1 gap-2">${cipherHtml}</div>
                </div>
            </div>
        `;
    }

    function walkStraightOneBlock() {
        const dx = [0, 1, 0, -1][state.walker.dir];
        const dy = [-1, 0, 1, 0][state.walker.dir];
        const nx = state.walker.x + dx;
        const ny = state.walker.y + dy;
        if (nx < 0 || nx > 6 || ny < 0 || ny > 4) {
            AudioEngine.play('wrong');
            showToast('지도 바깥쪽으로는 더 이동할 수 없어요!', true);
            return;
        }
        state.walker.lastStep = { fromX: state.walker.x, fromY: state.walker.y, toX: nx, toY: ny, dir: state.walker.dir };
        state.walker.x = nx;
        state.walker.y = ny;
        state.walker.path.push({ x: nx, y: ny, dir: state.walker.dir });
        AudioEngine.play('step');
        renderClueContent();
    }

    function turnWalker(delta) {
        state.walker.dir = (state.walker.dir + delta + 4) % 4;
        if (state.walker.path.length > 0) {
            state.walker.path[state.walker.path.length - 1].dir = state.walker.dir;
        }
        AudioEngine.play('click');
        renderClueContent();
    }

    function undoWalker() {
        if (state.walker.path.length <= 1) return;
        state.walker.path.pop();
        const last = state.walker.path[state.walker.path.length - 1];
        state.walker.x = last.x;
        state.walker.y = last.y;
        state.walker.dir = last.dir;
        if (state.walker.path.length >= 2) {
            const prev = state.walker.path[state.walker.path.length - 2];
            state.walker.lastStep = { fromX: prev.x, fromY: prev.y, toX: last.x, toY: last.y, dir: last.dir };
        } else {
            state.walker.lastStep = null;
        }
        AudioEngine.play('click');
        renderClueContent();
    }

    function resetWalker() {
        state.walker = { x: 3, y: 0, dir: 2, path: [{ x: 3, y: 0, dir: 2 }], lastStep: null };
        AudioEngine.play('click');
        renderClueContent();
    }

    function runPinkTreeDemo() {
        if (state.isDemoRunning) return;
        state.isDemoRunning = true;
        resetWalker();
        const actions = ['S', 'R', 'S', 'S', 'S'];
        actions.forEach((act, idx) => {
            setTimeout(() => {
                if (state.activeClueTab !== 'map') return;
                if (act === 'S') walkStraightOneBlock();
                if (act === 'R') turnWalker(1);
                if (idx === actions.length - 1) {
                    state.isDemoRunning = false;
                    showToast("예시 완료! 내 왼쪽(Left)에 🌸 Pink tree가 있어요!");
                }
            }, (idx + 1) * 420);
        });
    }

    // [4단계] 세계 문화 소개 카드 6장 (L11 & L10)
    function renderCultureClue(area) {
        const cardsHtml = D.CULTURE_CARDS.map((c) => {
            const memo = state.cultureMemos[c.id] || { item: '', habit: '' };
            const fullSpeech = `${c.intro} ${c.itemDesc} ${c.habitRiddle} ${c.closing}`;
            return `
                <div class="p-3.5 rounded-2xl bg-slate-900/90 border border-slate-700/90 space-y-2.5">
                    <div class="flex items-center justify-between gap-2">
                        <div class="flex items-center gap-2.5">
                            <img src="${c.img}" alt="${c.name}" class="w-11 h-11 object-contain rounded-xl bg-slate-950 p-1 border border-slate-700">
                            <div>
                                <div class="font-black text-sm text-violet-300">${c.flag} ${esc(c.name)} <span class="text-xs font-semibold text-slate-400">(${esc(c.country)})</span></div>
                                <div class="text-[11px] text-slate-400">물건 이름 없음 · 설명으로 추리!</div>
                            </div>
                        </div>
                        <button type="button" data-speak="${esc(fullSpeech)}" class="px-2.5 py-1.5 rounded-lg bg-slate-800 hover:bg-slate-700 text-sky-300 text-xs cursor-pointer" title="전체 듣기">🔊</button>
                    </div>
                    <div class="text-xs text-slate-200 leading-relaxed space-y-1.5 bg-slate-950/70 p-3 rounded-xl border border-slate-800">
                        <p class="text-slate-300">${esc(c.intro)}</p>
                        <p class="font-bold text-amber-200">📦 ${esc(c.itemDesc)}</p>
                        <p class="font-bold text-emerald-300">💡 ${esc(c.habitRiddle)}</p>
                        <p class="text-slate-400 italic">${esc(c.closing)}</p>
                    </div>
                    <div class="grid grid-cols-2 gap-2">
                        <input type="text" data-culture-memo-item="${c.id}" value="${esc(memo.item)}" placeholder="추리한 물건 메모" class="px-2.5 py-1.5 rounded-lg bg-slate-950 border border-slate-700 text-xs text-amber-200 placeholder-slate-600 focus:outline-none focus:border-violet-400">
                        <input type="text" data-culture-memo-habit="${c.id}" value="${esc(memo.habit)}" placeholder="추리한 습관 메모" class="px-2.5 py-1.5 rounded-lg bg-slate-950 border border-slate-700 text-xs text-emerald-200 placeholder-slate-600 focus:outline-none focus:border-violet-400">
                    </div>
                </div>
            `;
        }).join('');

        area.innerHTML = `
            <div class="space-y-4">
                <div>
                    <h3 class="font-black text-base text-violet-300">🌍 4단계: Let Me Introduce My Culture! (L11 문화 · L10 습관)</h3>
                    <p class="text-xs text-slate-400">설명만 읽고 3단계에서 찾은 물건의 주인을 찾은 뒤, 그 친구의 좋은 습관 수수께끼를 맞혀 보세요!</p>
                </div>
                <div class="grid grid-cols-1 sm:grid-cols-2 gap-3">${cardsHtml}</div>
            </div>
        `;
    }

    // [5단계] 습관표 & 비밀 숫자 규칙 (L10)
    function renderHabitClue(area) {
        const headerCells = D.HABIT_DAYS.map((day) => `<th class="py-2 px-1.5 text-center font-black text-amber-300 border border-slate-700 bg-slate-950">${day}</th>`).join('');
        const bodyRows = D.HABIT_CHART.map((row, rIdx) => {
            const rowNum = rIdx + 1;
            const tds = row
                .map((habit) => {
                    const isHi = state.highlightedHabit && state.highlightedHabit === habit;
                    return `<td data-habit-cell="${esc(habit)}" class="habit-cell py-2 px-1.5 text-center border border-slate-800 bg-slate-900/80 text-[11px] text-slate-200 ${isHi ? 'highlighted' : ''}">${esc(habit)}</td>`;
                })
                .join('');
            return `
                <tr>
                    <td class="py-2 px-2 text-center font-black text-sm text-rose-300 border border-slate-700 bg-slate-950">${rowNum}</td>
                    ${tds}
                </tr>
            `;
        }).join('');

        let countInfo = '표 안의 습관을 클릭하면 같은 습관이 모두 강조되어 한눈에 볼 수 있어요!';
        if (state.highlightedHabit) {
            let cnt = 0;
            D.HABIT_CHART.forEach((row) => {
                row.forEach((h) => {
                    if (h === state.highlightedHabit) cnt += 1;
                });
            });
            countInfo = `🔎 선택된 습관: "${state.highlightedHabit}" (일주일에 ${cnt}번 표시됨 · 어느 줄에 있는지 확인해 보세요!)`;
        }

        const examplesHtml = D.HABIT_CODE_EXAMPLES.map(
            (ex) => `
                <button type="button" data-habit-cell="${esc(ex.habit)}" class="w-full p-2.5 rounded-xl bg-slate-950/90 border ${state.highlightedHabit === ex.habit ? 'border-amber-400' : 'border-slate-800'} hover:border-amber-400/60 flex items-center justify-between text-xs cursor-pointer transition">
                    <span class="font-bold text-slate-200">${esc(ex.habit)} <span class="text-slate-400 font-normal">(${esc(ex.freq)})</span></span>
                    <span class="px-2.5 py-0.5 rounded-lg bg-amber-500/20 text-amber-300 font-mono font-black text-sm">→ ${ex.code}</span>
                </button>
            `
        ).join('');

        area.innerHTML = `
            <div class="space-y-4">
                <div>
                    <h3 class="font-black text-base text-rose-300">📅 5단계: Our Healthy Habit Chart & Secret Number Code (L10)</h3>
                    <p class="text-xs text-slate-400">아래 예시 3개를 보고 숫자가 어떻게 만들어지는지 <strong>숨은 규칙</strong>을 찾아 내 친구의 번호를 구하세요!</p>
                </div>

                <div class="px-3 py-2 rounded-xl bg-amber-500/10 border border-amber-500/30 text-xs text-amber-200 font-semibold">
                    ${esc(countInfo)}
                </div>

                <div class="overflow-x-auto rounded-2xl border border-slate-700">
                    <table class="w-full border-collapse min-w-[540px]">
                        <thead>
                            <tr>
                                <th class="py-2 px-2 text-center font-black text-rose-300 border border-slate-700 bg-slate-950 w-10">줄</th>
                                ${headerCells}
                            </tr>
                        </thead>
                        <tbody>${bodyRows}</tbody>
                    </table>
                </div>

                <div class="grid grid-cols-1 md:grid-cols-2 gap-3">
                    <div class="p-3.5 rounded-2xl bg-slate-900/90 border border-rose-500/35 space-y-2">
                        <div class="text-xs font-black text-rose-300">🔐 Secret Number Code 예시 (클릭해 표에서 확인!)</div>
                        <div class="space-y-1.5">${examplesHtml}</div>
                    </div>

                    <div class="p-3.5 rounded-2xl bg-slate-900/90 border border-slate-700 space-y-2.5">
                        <div class="text-xs font-black text-sky-300">🧮 탐정 곱셈 계산기 (규칙 검산용)</div>
                        <p class="text-[11px] text-slate-400">곱할 줄 번호들을 쉼표나 x로 입력해 보세요! (예: 2x3x4)</p>
                        <div class="flex gap-2">
                            <input type="text" id="habitCalcInput" placeholder="예: 2*3*4 또는 3x4" class="flex-1 px-3 py-2 rounded-xl bg-slate-950 border border-slate-700 text-xs font-mono font-bold text-white focus:outline-none focus:border-sky-400">
                            <button type="button" id="btnRunHabitCalc" class="px-3.5 py-2 rounded-xl bg-sky-500 hover:bg-sky-400 text-slate-950 font-black text-xs cursor-pointer">계산</button>
                        </div>
                        <div id="habitCalcResult" class="text-xs font-black text-amber-300 min-h-[20px]"></div>
                    </div>
                </div>
            </div>
        `;
    }

    // [6단계] 2026 학급 앨범 30명 (L12)
    function renderAlbumClue(area) {
        const q = (state.albumQuery || '').trim().toLowerCase();
        const filtered = D.CLASS_ALBUM.filter((s) => {
            if (!q) return true;
            return String(s.no) === q || s.name.toLowerCase().includes(q) || s.sentence.toLowerCase().includes(q);
        });

        const cardsHtml = filtered
            .map(
                (s) => `
                <div class="p-2.5 rounded-xl bg-slate-900/90 border border-slate-800 hover:border-amber-400/50 transition flex items-center justify-between gap-2">
                    <div class="flex items-center gap-2.5 min-w-0">
                        <span class="w-7 h-7 rounded-lg bg-amber-500/20 text-amber-300 border border-amber-500/35 flex items-center justify-center font-mono font-black text-xs shrink-0">${s.no}</span>
                        <div class="min-w-0">
                            <div class="font-black text-sm text-white truncate">${esc(s.name)}</div>
                            <div class="text-[11px] text-slate-400 truncate">${esc(s.sentence)}</div>
                        </div>
                    </div>
                    <div class="flex items-center gap-1 shrink-0">
                        <button type="button" data-speak="My name is ${esc(s.name)}. ${esc(s.sentence)}" class="px-2 py-1 rounded-lg bg-slate-800 hover:bg-slate-700 text-sky-300 text-xs cursor-pointer" title="읽어주기">🔊</button>
                        <button type="button" data-pick-album-name="${esc(s.name)}" data-pick-album-no="${s.no}" class="px-2 py-1 rounded-lg bg-amber-500/20 hover:bg-amber-500/35 text-amber-300 border border-amber-500/40 text-[11px] font-black cursor-pointer" title="현재 선택된 탐정 노트 카드에 입력">선택</button>
                    </div>
                </div>
            `
            )
            .join('');

        area.innerHTML = `
            <div class="space-y-4">
                <div class="flex items-center justify-between flex-wrap gap-2">
                    <div>
                        <h3 class="font-black text-base text-yellow-300">📖 6단계: Our Class Album 2026 (30명 · L12)</h3>
                        <p class="text-xs text-slate-400">5단계에서 구한 번호의 친구 이름을 찾으세요! (비슷한 이름 Emma / Ella 주의!)</p>
                    </div>
                    <div class="flex items-center gap-1.5">
                        <input type="text" id="albumSearchInput" value="${esc(state.albumQuery)}" placeholder="번호(예: 12) 또는 이름 검색" class="px-3 py-1.5 rounded-xl bg-slate-950 border border-slate-700 text-xs font-bold text-white focus:outline-none focus:border-yellow-400 w-44">
                    </div>
                </div>
                <div class="grid grid-cols-1 sm:grid-cols-2 gap-2 max-h-[500px] escape-scroll pr-1">
                    ${cardsHtml || '<div class="col-span-full text-center py-8 text-slate-500 text-xs">검색 결과가 없습니다.</div>'}
                </div>
            </div>
        `;
    }

    // ─────────────────────────────────────────────────────────────
    // 우측 탐정 노트 (개인 활동지 Card A~F)
    // ─────────────────────────────────────────────────────────────
    function renderDetectiveNotebook() {
        const tabsEl = $('notebookCardTabs');
        const activeEl = $('notebookActiveCardArea');
        const summaryEl = $('notebookSummaryGrid');
        if (!tabsEl || !activeEl || !summaryEl) return;

        tabsEl.innerHTML = D.MYSTERY_CARDS.map((c) => {
            const isActive = state.activeCard === c.card;
            const isSolved = Boolean(state.solvedCards[c.card]);
            return `
                <button type="button" data-select-card="${c.card}" class="py-2 rounded-xl border text-xs font-black transition cursor-pointer flex flex-col items-center ${
                    isActive
                        ? 'bg-amber-400 text-slate-950 border-amber-200 shadow'
                        : isSolved
                        ? 'bg-emerald-500/20 text-emerald-300 border-emerald-500/50'
                        : 'bg-slate-900 text-slate-300 border-slate-700 hover:border-slate-500'
                }">
                    <span>${c.card}</span>
                    <span class="text-[10px]">${isSolved ? '✓ ' + c.letter : '?'}</span>
                </button>
            `;
        }).join('');

        const cardObj = D.MYSTERY_CARDS.find((c) => c.card === state.activeCard) || D.MYSTERY_CARDS[0];
        const note = state.cardNotes[cardObj.card] || { animal: '', place: '', item: '', friend: '', habit: '', number: '', name: '' };
        const isSolved = Boolean(state.solvedCards[cardObj.card]);

        const makeSelect = (field, list, placeholder) => {
            const opts = [`<option value="">${placeholder}</option>`]
                .concat(list.map((v) => `<option value="${esc(v)}" ${note[field] === v ? 'selected' : ''}>${esc(v)}</option>`))
                .join('');
            return `<select data-note-field="${field}" class="w-full px-2.5 py-1.5 rounded-xl bg-slate-950 border border-slate-700 text-xs font-bold text-white cursor-pointer">${opts}</select>`;
        };

        activeEl.innerHTML = `
            <div class="p-3.5 rounded-2xl ${isSolved ? 'bg-emerald-950/35 border-emerald-500/50' : 'bg-slate-900/90 border-slate-700'} border space-y-3">
                <div class="flex items-start justify-between gap-2">
                    <div>
                        <div class="flex items-center gap-2">
                            <span class="px-2 py-0.5 rounded-lg bg-amber-500 text-slate-950 font-black text-xs">Card ${cardObj.card}</span>
                            ${isSolved ? `<span class="px-2 py-0.5 rounded-lg bg-emerald-500/25 text-emerald-300 font-black text-[11px]">🔓 해독 완료 (${cardObj.name} → ${cardObj.letter})</span>` : '<span class="text-[11px] text-slate-400 font-bold">미해독</span>'}
                        </div>
                        <p class="text-xs text-slate-200 mt-1.5 leading-relaxed font-semibold">
                            "Hi, everyone. My name is <strong class="text-amber-300">( ${isSolved ? esc(cardObj.name) : '?'} )</strong>.<br>
                            ${esc(cardObj.prompt)} Can you find my name?"
                        </p>
                    </div>
                    <button type="button" data-speak="Hi, everyone. ${esc(cardObj.prompt)} Can you find my name?" class="px-2 py-1 rounded-lg bg-slate-800 hover:bg-slate-700 text-sky-300 text-xs cursor-pointer shrink-0">🔊</button>
                </div>

                <div class="grid grid-cols-2 gap-2 text-[11px]">
                    <div>
                        <label class="block text-slate-400 font-bold mb-1">1. 동물 (L8)</label>
                        ${makeSelect('animal', D.DROPDOWN_OPTIONS.animals, '동물 선택')}
                    </div>
                    <div>
                        <label class="block text-slate-400 font-bold mb-1">2. 진짜 장소 (L7·9)</label>
                        ${makeSelect('place', D.DROPDOWN_OPTIONS.places, '장소 선택')}
                    </div>
                    <div>
                        <label class="block text-slate-400 font-bold mb-1">3. 길찾기 물건 (L5)</label>
                        ${makeSelect('item', D.DROPDOWN_OPTIONS.items, '물건 선택')}
                    </div>
                    <div>
                        <label class="block text-slate-400 font-bold mb-1">4. 문화 친구 (L11)</label>
                        ${makeSelect('friend', D.DROPDOWN_OPTIONS.friends, '친구 선택')}
                    </div>
                    <div>
                        <label class="block text-slate-400 font-bold mb-1">5. 좋은 습관 (L10)</label>
                        ${makeSelect('habit', D.DROPDOWN_OPTIONS.habits, '습관 선택')}
                    </div>
                    <div>
                        <label class="block text-slate-400 font-bold mb-1">6. 비밀 숫자 (규칙)</label>
                        <input type="number" data-note-field="number" value="${esc(note.number)}" min="1" max="30" placeholder="1~30" class="w-full px-2.5 py-1.5 rounded-xl bg-slate-950 border border-slate-700 text-xs font-mono font-bold text-amber-300 text-center">
                    </div>
                </div>

                <div class="pt-2 border-t border-slate-800 space-y-2">
                    <label class="block text-xs font-black text-amber-300">7. 수수께끼 친구 이름 (학급 앨범 L12)</label>
                    <div class="flex gap-2">
                        <input type="text" id="cardFinalNameInput" data-note-field="name" value="${esc(note.name)}" placeholder="예: Emma" autocomplete="off" class="flex-1 px-3 py-2 rounded-xl bg-slate-950 border border-amber-500/40 text-sm font-black text-white focus:outline-none focus:border-amber-400">
                        <button type="button" id="btnVerifyActiveCard" class="px-4 py-2 rounded-xl bg-gradient-to-r from-emerald-500 to-teal-500 hover:from-emerald-400 hover:to-teal-400 text-slate-950 font-black text-xs shadow cursor-pointer shrink-0">
                            정답 확인 ✓
                        </button>
                    </div>
                    <div id="cardVerifyMsg" class="text-[11px] font-bold min-h-[16px]"></div>
                </div>
            </div>
        `;

        summaryEl.innerHTML = D.MYSTERY_CARDS.map((c) => {
            const n = state.cardNotes[c.card] || {};
            const solved = Boolean(state.solvedCards[c.card]);
            return `
                <button type="button" data-select-card="${c.card}" class="p-2 rounded-xl border text-left transition cursor-pointer ${
                    solved
                        ? 'bg-emerald-500/15 border-emerald-500/45 text-emerald-200'
                        : 'bg-slate-900/80 border-slate-800 text-slate-400 hover:border-slate-600'
                }">
                    <div class="flex items-center justify-between font-black">
                        <span>Card ${c.card}</span>
                        <span class="${solved ? 'text-amber-300' : 'text-slate-600'}">${solved ? c.letter : '?'}</span>
                    </div>
                    <div class="truncate text-[10px] mt-0.5">${solved ? esc(c.name) : esc(n.animal || c.ordinal)}</div>
                </button>
            `;
        }).join('');
    }

    function verifyActiveCard() {
        const cardObj = D.MYSTERY_CARDS.find((c) => c.card === state.activeCard);
        if (!cardObj) return;
        const inputEl = $('cardFinalNameInput');
        const msgEl = $('cardVerifyMsg');
        const raw = (inputEl ? inputEl.value : '').trim();

        if (!raw) {
            AudioEngine.play('wrong');
            if (msgEl) {
                msgEl.className = 'text-[11px] font-bold text-rose-400';
                msgEl.textContent = '학급 앨범에서 찾은 친구 이름을 먼저 입력해 주세요!';
            }
            return;
        }

        if (raw.toLowerCase() === cardObj.name.toLowerCase()) {
            state.solvedCards[cardObj.card] = true;
            state.cardNotes[cardObj.card] = {
                animal: cardObj.animal,
                place: cardObj.place,
                item: cardObj.item,
                friend: cardObj.friend,
                habit: cardObj.habit,
                number: String(cardObj.number),
                name: cardObj.name
            };
            AudioEngine.play('unlock');
            AudioEngine.speakEnglish(`Great job! My name is ${cardObj.name}.`);
            showToast(`🔓 Card ${cardObj.card} 해독 완료! 이름: ${cardObj.name} → 첫 글자 [${cardObj.letter}]`);
            saveDraft();
            updateTopHud();
            renderDetectiveNotebook();
            syncProgressToCloud();

            const solvedCnt = Object.keys(state.solvedCards).filter((k) => state.solvedCards[k]).length;
            if (solvedCnt === 6) {
                setTimeout(() => {
                    showToast('🎉 6명의 친구를 모두 찾았습니다! [최종 암호 입력] 버튼을 눌러 문을 여세요!');
                }, 800);
            }
        } else {
            AudioEngine.play('wrong');
            let feedback = '아쉽지만 이 카드의 친구 이름이 아니에요! 단서를 다시 한 번 확인해 보세요.';
            const note = state.cardNotes[cardObj.card] || {};
            if (note.animal && note.animal !== cardObj.animal) {
                feedback = '💡 힌트: 1단계 경주 순위(동물)부터 다시 확인해 볼까요?';
            } else if (note.place && note.place !== cardObj.place) {
                feedback = '💡 힌트: 2단계 초대장의 요일과 시간이 축제 안내문과 일치하나요?';
            } else if (note.item && note.item !== cardObj.item) {
                feedback = '💡 힌트: 3단계 마을 지도에서 길 안내를 끝까지 따라가 보세요!';
            } else if (note.number && String(note.number) !== String(cardObj.number)) {
                feedback = '💡 힌트: 5단계 습관표에서 그 습관이 있는 줄 번호를 모두 곱했나요?';
            }
            if (msgEl) {
                msgEl.className = 'text-[11px] font-bold text-rose-400';
                msgEl.textContent = feedback;
            }
        }
    }

    // ─────────────────────────────────────────────────────────────
    // 최종 탈출 자물쇠 (ESCAPE) & 점수 계산
    // ─────────────────────────────────────────────────────────────
    function openFinalLockModal() {
        const box = $('finalLockInputs');
        const fb = $('finalLockFeedback');
        if (fb) fb.textContent = '';
        if (box) {
            box.innerHTML = D.MYSTERY_CARDS.map((c, idx) => {
                const pre = state.solvedCards[c.card] ? c.letter : '';
                return `
                    <div class="flex flex-col items-center gap-1">
                        <span class="text-[10px] font-bold text-slate-400">${c.card}</span>
                        <input type="text" maxlength="1" data-lock-idx="${idx}" value="${pre}" autocomplete="off" class="w-11 h-12 sm:w-12 sm:h-14 rounded-xl bg-slate-950 border-2 ${pre ? 'border-emerald-400 text-amber-300' : 'border-slate-700 text-white'} text-center font-mono text-2xl font-black uppercase focus:outline-none focus:border-amber-400">
                    </div>
                `;
            }).join('');

            const inputs = Array.from(box.querySelectorAll('input'));
            inputs.forEach((inp, i) => {
                inp.addEventListener('input', () => {
                    inp.value = inp.value.replace(/[^a-zA-Z]/g, '').toUpperCase().slice(0, 1);
                    if (inp.value && inputs[i + 1]) inputs[i + 1].focus();
                });
                inp.addEventListener('keydown', (e) => {
                    if (e.key === 'Backspace' && !inp.value && inputs[i - 1]) {
                        inputs[i - 1].focus();
                    } else if (e.key === 'Enter') {
                        submitFinalLock();
                    }
                });
            });
            const firstEmpty = inputs.find((i) => !i.value) || inputs[0];
            setTimeout(() => firstEmpty && firstEmpty.focus(), 80);
        }
        openDialog('finalLockDialog');
    }

    function calculateFinalScore() {
        const baseScore = 1000;
        // 30분(1800초) 기준 빠를수록 최대 +900점
        const targetSec = 1800;
        const remainSec = Math.max(0, targetSec - state.elapsedSec);
        const speedBonus = Math.round((remainSec / targetSec) * 900);
        const bonusSolvedCount = Object.keys(state.solvedBonus).filter((k) => state.solvedBonus[k]).length;
        const bonusScore = bonusSolvedCount * 50;
        const hintPenalty = state.hintPenaltyCount * 80;
        const difficultyBonus = state.difficulty === 'challenge' ? 100 : 0;
        const totalScore = Math.max(300, baseScore + speedBonus + bonusScore + difficultyBonus - hintPenalty);
        return {
            baseScore,
            speedBonus,
            bonusSolvedCount,
            bonusScore,
            difficultyBonus,
            hintPenalty,
            totalScore
        };
    }

    async function submitFinalLock() {
        const inputs = Array.from(document.querySelectorAll('#finalLockInputs input'));
        const code = inputs.map((i) => (i.value || '').trim().toUpperCase()).join('');
        const fb = $('finalLockFeedback');

        if (code.length < 6) {
            AudioEngine.play('wrong');
            if (fb) fb.textContent = '카드 A~F의 첫 글자 6자리를 모두 입력해 주세요!';
            return;
        }

        if (code !== D.FINAL_CODE) {
            AudioEngine.play('wrong');
            if (fb) fb.textContent = '🔒 암호가 일치하지 않습니다! 카드 A~F 순서와 이름 첫 글자를 다시 확인해 주세요.';
            return;
        }

        // 탈출 성공!
        closeDialog('finalLockDialog');
        state.escaped = true;
        D.MYSTERY_CARDS.forEach((c) => {
            state.solvedCards[c.card] = true;
        });
        stopTimer();
        clearDraft();

        const report = calculateFinalScore();
        state.finalScoreReport = report;

        AudioEngine.play('escape');
        AudioEngine.speakEnglish('Congratulations! You escaped the weekend festival!');
        if (typeof global.confetti === 'function') {
            global.confetti({ particleCount: 140, spread: 85, origin: { y: 0.6 } });
        }

        const prof = getStudentProfile();
        await Cloud.recordHofScore({
            name: prof.name,
            grade: prof.grade,
            classNum: prof.classNum,
            studentNum: prof.studentNum,
            score: report.totalScore,
            clearTimeSec: state.elapsedSec,
            bonusSolved: report.bonusSolvedCount,
            hintsUsed: Object.keys(state.revealedHints).filter((k) => state.revealedHints[k]).length,
            difficulty: state.difficulty
        });

        await syncProgressToCloud(report.totalScore);
        renderResultScreen(report, prof);
        showScreen('result');
    }

    function renderResultScreen(report, prof) {
        if ($('resultSubtext')) {
            $('resultSubtext').textContent = `${prof.grade}학년 ${prof.classNum}반 ${maskName(prof.name)} 탐정 · ${formatTimeKorean(state.elapsedSec)} 만에 최종 암호 ESCAPE 해독!`;
        }
        if ($('resultScoreGrid')) {
            $('resultScoreGrid').innerHTML = `
                <div class="p-3.5 rounded-2xl bg-slate-900/90 border border-slate-700">
                    <div class="text-[11px] text-slate-400 font-bold">⏱️ 탈출 시간</div>
                    <div class="text-xl font-black text-sky-300 mt-1">${formatTimeKorean(state.elapsedSec)}</div>
                </div>
                <div class="p-3.5 rounded-2xl bg-slate-900/90 border border-slate-700">
                    <div class="text-[11px] text-slate-400 font-bold">⚡ 스피드 보너스</div>
                    <div class="text-xl font-black text-emerald-300 mt-1">+${report.speedBonus}점</div>
                </div>
                <div class="p-3.5 rounded-2xl bg-slate-900/90 border border-slate-700">
                    <div class="text-[11px] text-slate-400 font-bold">🧩 보너스 퍼즐</div>
                    <div class="text-xl font-black text-violet-300 mt-1">${report.bonusSolvedCount}/12 (+${report.bonusScore})</div>
                </div>
                <div class="p-3.5 rounded-2xl bg-amber-500/15 border border-amber-400/60">
                    <div class="text-[11px] text-amber-200 font-bold">🏆 최종 점수</div>
                    <div class="text-2xl font-black text-amber-300 mt-1">${report.totalScore.toLocaleString()}점</div>
                </div>
            `;
        }
        if ($('resultSummaryTable')) {
            $('resultSummaryTable').innerHTML = buildAnswerTableHTML();
        }
    }

    function buildAnswerTableHTML() {
        const rows = D.MYSTERY_CARDS.map(
            (c) => `
            <tr class="border-b border-slate-800 text-slate-200">
                <td class="py-2 px-2 text-center font-black text-amber-300">${c.card}</td>
                <td class="py-2 px-2">${c.animal} (${c.ordinal})</td>
                <td class="py-2 px-2">${esc(c.place)}</td>
                <td class="py-2 px-2 font-bold text-sky-300">${esc(c.item)}</td>
                <td class="py-2 px-2">${esc(c.friend)} / ${esc(c.habit)}</td>
                <td class="py-2 px-2 text-center font-mono">${esc(c.habitCalc)} = <strong>${c.number}</strong></td>
                <td class="py-2 px-2 text-center font-black text-emerald-300"><span class="text-amber-300 underline">${c.letter}</span>${esc(c.name.slice(1))}</td>
            </tr>
        `
        ).join('');
        return `
            <table class="w-full text-xs text-left border-collapse min-w-[600px]">
                <thead>
                    <tr class="bg-slate-950 text-amber-300 border-b border-slate-700">
                        <th class="py-2 px-2 text-center">Card</th>
                        <th class="py-2 px-2">동물(순위)</th>
                        <th class="py-2 px-2">장소</th>
                        <th class="py-2 px-2">물건</th>
                        <th class="py-2 px-2">친구 / 습관</th>
                        <th class="py-2 px-2 text-center">줄 번호 곱</th>
                        <th class="py-2 px-2 text-center">이름</th>
                    </tr>
                </thead>
                <tbody>${rows}</tbody>
            </table>
        `;
    }

    // ─────────────────────────────────────────────────────────────
    // 보너스 퍼즐 (세트 1 & 2 · 12문항) & 공식 힌트 모달
    // ─────────────────────────────────────────────────────────────
    function renderBonusModal() {
        document.querySelectorAll('.bonus-set-btn').forEach((btn) => {
            const active = Number(btn.getAttribute('data-bonus-set')) === state.activeBonusSet;
            btn.className = active
                ? 'bonus-set-btn px-3 py-1.5 rounded-xl bg-violet-500 text-white font-black cursor-pointer'
                : 'bonus-set-btn px-3 py-1.5 rounded-xl bg-slate-800 text-slate-300 font-bold cursor-pointer';
        });

        const grid = $('bonusPuzzlesGrid');
        if (!grid) return;

        const list = D.BONUS_PUZZLES.filter((p) => p.set === state.activeBonusSet);
        grid.innerHTML = list
            .map((p) => {
                const solved = Boolean(state.solvedBonus[p.id]);
                let bodyHtml = '';
                if (p.type === 'image_clipped') {
                    bodyHtml = `
                        <div class="p-3 rounded-xl bg-white flex items-center justify-center">
                            <img src="${p.img}" alt="가려진 단어 퍼즐" class="max-h-14 object-contain">
                        </div>
                        <p class="text-[11px] text-slate-300">${esc(p.prompt)}</p>
                    `;
                } else if (p.type === 'soap_hands') {
                    bodyHtml = `
                        <div class="flex items-center justify-center gap-3 p-2.5 rounded-xl bg-slate-950/80 border border-slate-800">
                            <img src="${p.imgs[0]}" alt="비누" class="w-12 h-12 object-contain">
                            <span class="text-xl font-black text-amber-300">+</span>
                            <img src="${p.imgs[1]}" alt="손" class="w-12 h-12 object-contain">
                        </div>
                        <p class="text-center font-mono font-black text-sm text-sky-300">${esc(p.prompt)}</p>
                    `;
                } else if (p.type === 'sequences') {
                    bodyHtml = `
                        <div class="space-y-1.5 p-2.5 rounded-xl bg-slate-950/80 border border-slate-800">
                            ${p.sequences
                                .map(
                                    (seq) => `
                                <div class="flex items-center justify-center gap-1.5">
                                    ${seq
                                        .map(
                                            (ch) => `
                                        <span class="w-7 h-7 rounded-lg flex items-center justify-center font-mono font-black text-xs ${
                                            ch === '?' ? 'bg-amber-500 text-slate-950' : 'bg-slate-800 text-white'
                                        }">${ch}</span>
                                    `
                                        )
                                        .join('')}
                                </div>
                            `
                                )
                                .join('')}
                        </div>
                        <p class="text-[11px] text-slate-300">${esc(p.prompt)}</p>
                    `;
                } else if (p.type === 'strike_letters') {
                    bodyHtml = `
                        <p class="text-[11px] text-slate-300">${esc(p.prompt)}</p>
                        <div class="flex flex-wrap justify-center gap-1.5">
                            ${p.letters
                                .map((ch, i) => {
                                    const struck = Boolean(state.strikeLettersState[i]);
                                    return `<button type="button" data-strike-idx="${i}" class="strike-letter-btn border ${
                                        struck
                                            ? 'struck'
                                            : 'bg-slate-950 border-slate-700 text-amber-300 hover:border-amber-400'
                                    } cursor-pointer">${ch}</button>`;
                                })
                                .join('')}
                        </div>
                    `;
                } else if (p.type === 'grid5') {
                    bodyHtml = `
                        <div class="grid grid-cols-5 gap-1 max-w-[195px] mx-auto p-2 rounded-xl bg-slate-950/90 border border-slate-800">
                            ${p.grid
                                .flat()
                                .map(
                                    (ch) =>
                                        `<span class="w-8 h-8 rounded-lg bg-slate-800 text-slate-100 font-mono font-black text-xs flex items-center justify-center">${ch}</span>`
                                )
                                .join('')}
                        </div>
                        <p class="text-center text-[11px] text-amber-300 font-bold">${esc(p.prompt)}</p>
                    `;
                } else {
                    bodyHtml = `
                        <div class="p-3 rounded-xl bg-slate-950/80 border border-slate-800 font-semibold text-xs sm:text-sm text-slate-100 space-y-1 leading-relaxed">
                            ${p.lines.map((l) => `<div>${esc(l)}</div>`).join('')}
                        </div>
                    `;
                }

                return `
                    <div class="p-4 rounded-2xl border ${
                        solved ? 'bg-emerald-950/30 border-emerald-500/50' : 'bg-slate-850/95 border-slate-700'
                    } space-y-3 flex flex-col justify-between">
                        <div class="space-y-2.5">
                            <div class="flex items-center justify-between gap-2">
                                <span class="font-black text-xs text-violet-300">#${p.num}. ${esc(p.title)}</span>
                                <span class="px-2 py-0.5 rounded-full text-[10px] font-black ${
                                    solved ? 'bg-emerald-500/25 text-emerald-300' : 'bg-slate-800 text-slate-400'
                                }">${solved ? '✓ 해결 (+50)' : p.lesson}</span>
                            </div>
                            ${bodyHtml}
                        </div>

                        ${
                            solved
                                ? `<div class="p-2.5 rounded-xl bg-emerald-500/15 border border-emerald-500/35 text-[11px] text-emerald-200">
                                     <strong>정답: ${esc(p.displayAnswer)}</strong> — ${esc(p.explanation)}
                                   </div>`
                                : `<div class="flex gap-1.5 pt-1">
                                     <input type="text" data-bonus-input="${p.id}" placeholder="정답 입력" autocomplete="off" class="flex-1 px-3 py-1.5 rounded-xl bg-slate-950 border border-slate-700 text-xs font-bold text-white focus:outline-none focus:border-violet-400">
                                     <button type="button" data-bonus-submit="${p.id}" class="px-3.5 py-1.5 rounded-xl bg-violet-500 hover:bg-violet-400 text-white font-black text-xs cursor-pointer">확인</button>
                                   </div>`
                        }
                    </div>
                `;
            })
            .join('');
    }

    function submitBonusAnswer(puzzleId) {
        const puzzle = D.BONUS_PUZZLES.find((p) => p.id === puzzleId);
        if (!puzzle) return;
        const inputEl = document.querySelector(`[data-bonus-input="${puzzleId}"]`);
        const val = (inputEl ? inputEl.value : '').trim().toLowerCase();
        if (!val) {
            showToast('정답을 입력해 주세요!', true);
            return;
        }
        if (puzzle.answers.includes(val)) {
            const beforeEarned = Math.floor(Object.keys(state.solvedBonus).filter((k) => state.solvedBonus[k]).length / 2);
            state.solvedBonus[puzzle.id] = true;
            const afterEarned = Math.floor(Object.keys(state.solvedBonus).filter((k) => state.solvedBonus[k]).length / 2);
            AudioEngine.play('unlock');
            if (afterEarned > beforeEarned) {
                showToast(`🎉 보너스 정답! (+50점) 힌트 교환권 +1장 획득!`);
            } else {
                showToast(`🎉 보너스 퍼즐 #${puzzle.num} 정답! (+50점)`);
            }
            saveDraft();
            updateTopHud();
            renderBonusModal();
            syncProgressToCloud();
        } else {
            AudioEngine.play('wrong');
            showToast('다시 생각해 보세요! 스펠링이나 계산을 확인해 볼까요?', true);
        }
    }

    function renderHintModal() {
        const tokens = getHintTokenBalance();
        if ($('hintModalTokenText')) $('hintModalTokenText').textContent = `${tokens}장`;
        const listEl = $('officialHintsList');
        if (!listEl) return;

        listEl.innerHTML = D.OFFICIAL_HINTS.map((h) => {
            const opened = Boolean(state.revealedHints[h.id]);
            return `
                <div class="p-4 rounded-2xl border ${opened ? 'bg-sky-950/35 border-sky-400/50' : 'bg-slate-950/80 border-slate-800'} space-y-2">
                    <div class="flex items-center justify-between gap-2 flex-wrap">
                        <div class="font-black text-sky-300 text-xs sm:text-sm">${h.icon} ${esc(h.step)} — ${esc(h.title)}</div>
                        ${
                            opened
                                ? '<span class="px-2 py-0.5 rounded-full bg-sky-500/20 text-sky-300 text-[10px] font-black">열람 완료</span>'
                                : `<button type="button" data-open-hint="${h.id}" class="px-3 py-1 rounded-xl ${
                                      tokens > 0
                                          ? 'bg-amber-400 hover:bg-amber-300 text-slate-950'
                                          : 'bg-slate-800 hover:bg-slate-700 text-rose-300 border border-rose-500/40'
                                  } font-black text-[11px] cursor-pointer">${tokens > 0 ? '💡 힌트권 1장으로 열기' : '⚠️ -80점으로 열기'}</button>`
                        }
                    </div>
                    ${
                        opened
                            ? `<p class="text-xs sm:text-sm text-slate-100 leading-relaxed">${esc(h.text)}</p>`
                            : `<p class="text-[11px] text-slate-500">아직 잠겨 있는 공식 선생님 힌트입니다.</p>`
                    }
                </div>
            `;
        }).join('');
    }

    function revealOfficialHint(hintId) {
        if (state.revealedHints[hintId]) return;
        const tokens = getHintTokenBalance();
        if (tokens <= 0) {
            state.hintPenaltyCount += 1;
        }
        state.revealedHints[hintId] = true;
        AudioEngine.play('hint');
        saveDraft();
        updateTopHud();
        renderHintModal();
        syncProgressToCloud();
    }

    // ─────────────────────────────────────────────────────────────
    // 명예의 전당 (Hall of Fame) 렌더링 — 1인 1최고점수 + 마스킹 + 표준순위(1224)
    // ─────────────────────────────────────────────────────────────
    let latestHofRecords = [];

    function getDeduplicatedHof(records, filter) {
        const now = new Date();
        const todayStart = new Date(now.getFullYear(), now.getMonth(), now.getDate()).getTime();
        const filtered = (records || []).filter((r) => {
            if (filter === 'today') return Number(r.createdAt || 0) >= todayStart;
            return true;
        });

        const bestMap = new Map();
        filtered.forEach((r) => {
            const key = `${r.grade || '6'}_${r.classNum || '1'}_${String(r.name || '').trim()}`;
            const cur = bestMap.get(key);
            if (!cur) {
                bestMap.set(key, r);
            } else if (filter === 'speed') {
                if ((r.clearTimeSec || 99999) < (cur.clearTimeSec || 99999)) bestMap.set(key, r);
            } else {
                const betterScore = (r.score || 0) > (cur.score || 0);
                const tieFaster = (r.score || 0) === (cur.score || 0) && (r.clearTimeSec || 99999) < (cur.clearTimeSec || 99999);
                if (betterScore || tieFaster) bestMap.set(key, r);
            }
        });

        const list = Array.from(bestMap.values());
        if (filter === 'speed') {
            list.sort((a, b) => (a.clearTimeSec || 99999) - (b.clearTimeSec || 99999) || (b.score || 0) - (a.score || 0));
            return list.slice(0, 10).map((item, idx) => Object.assign({}, item, { _rank: idx + 1 }));
        }

        list.sort((a, b) => (b.score || 0) - (a.score || 0) || (a.clearTimeSec || 99999) - (b.clearTimeSec || 99999));
        return list.slice(0, 10).map((item, idx, arr) => {
            const rank =
                global.WaurimalRank && typeof global.WaurimalRank.getRank === 'function'
                    ? global.WaurimalRank.getRank(item, idx, arr, 'score')
                    : idx + 1;
            return Object.assign({}, item, { _rank: rank });
        });
    }

    function renderHofList() {
        const container = $('hofListContainer');
        if (!container) return;

        document.querySelectorAll('.hof-filter-btn').forEach((btn) => {
            const active = btn.getAttribute('data-hof-filter') === state.hofFilter;
            btn.className = active
                ? 'hof-filter-btn px-2.5 py-1 rounded-full bg-amber-400 text-slate-950 font-black cursor-pointer'
                : 'hof-filter-btn px-2.5 py-1 rounded-full bg-slate-800 text-slate-300 font-bold cursor-pointer';
        });

        const ranked = getDeduplicatedHof(latestHofRecords, state.hofFilter);
        if (ranked.length === 0) {
            container.innerHTML = `
                <div class="text-center py-10 text-slate-400 text-xs space-y-1.5">
                    <div class="text-3xl">🗝️</div>
                    <div class="font-bold">아직 탈출 기록이 없습니다!</div>
                    <div class="text-slate-500">첫 번째 방탈출 챔피언에 도전해 보세요!</div>
                </div>
            `;
            return;
        }

        container.innerHTML = ranked
            .map((r) => {
                const rank = r._rank;
                const medal = rank === 1 ? '🥇' : rank === 2 ? '🥈' : rank === 3 ? '🥉' : `${rank}위`;
                const rowBg =
                    rank === 1
                        ? 'bg-gradient-to-r from-amber-500/20 to-slate-900 border-amber-400/50'
                        : rank === 2
                        ? 'bg-slate-800/80 border-slate-500/40'
                        : rank === 3
                        ? 'bg-orange-950/35 border-orange-500/35'
                        : 'bg-slate-900/75 border-slate-800';
                const safeDisplay = r.maskedName ? maskName(r.maskedName) : maskName(r.name);
                return `
                    <div class="p-2.5 rounded-2xl border ${rowBg} flex items-center justify-between gap-2 text-xs">
                        <div class="flex items-center gap-2.5 min-w-0">
                            <span class="w-8 text-center font-black ${rank <= 3 ? 'text-base' : 'text-slate-400'} shrink-0">${medal}</span>
                            <div class="min-w-0">
                                <div class="font-black text-white truncate">${esc(safeDisplay)} <span class="text-[10px] font-semibold text-slate-400">${esc(r.grade)}-${esc(r.classNum)}</span></div>
                                <div class="text-[10px] text-slate-400">⏱️ ${formatTimeKorean(r.clearTimeSec)} · 🧩 보너스 ${r.bonusSolved || 0}/12</div>
                            </div>
                        </div>
                        <div class="text-right shrink-0">
                            <div class="font-black text-amber-300 text-sm">${Number(r.score || 0).toLocaleString()}점</div>
                        </div>
                    </div>
                `;
            })
            .join('');
    }

    // ─────────────────────────────────────────────────────────────
    // 학급 실시간 탈출 레이스 (Classroom Multiplayer)
    // ─────────────────────────────────────────────────────────────
    async function syncProgressToCloud(finalScore = 0) {
        if (!state.isClassroomMode || !Cloud.currentRoomId) return;
        const solvedList = Object.keys(state.solvedCards).filter((k) => state.solvedCards[k]);
        const bonusCnt = Object.keys(state.solvedBonus).filter((k) => state.solvedBonus[k]).length;
        const hintsUsed = Object.keys(state.revealedHints).filter((k) => state.revealedHints[k]).length;
        await Cloud.syncPlayerProgress({
            solvedCards: solvedList,
            bonusSolved: bonusCnt,
            hintsUsed,
            escaped: state.escaped,
            clearTimeSec: state.elapsedSec,
            score: finalScore
        });
    }

    function handleRoomSnapshot(room) {
        if (!room) return;
        state.classroomTimeLimitMin = Number(room.settings && room.settings.timeLimitMin) || 0;
        state.classroomStartedAt = Number(room.startedAt) || 0;

        if ($('classroomCodeDisplay')) $('classroomCodeDisplay').textContent = room.roomId || '----';
        const isSpectatorHost = Cloud.isHost && room.settings && room.settings.hostMode === 'spectator';

        if (room.status === 'playing' && !isSpectatorHost && state.screen === 'classroom') {
            startEscapeGame({
                difficulty: (room.settings && room.settings.difficulty) || 'challenge',
                resume: false,
                isClassroom: true
            });
            return;
        }

        if ($('classroomStatusText')) {
            $('classroomStatusText').textContent =
                room.status === 'waiting'
                    ? '실시간 학급 방탈출 대기방 · 참가자 입장 중'
                    : room.status === 'playing'
                    ? '🔥 학급 방탈출 레이스 진행 중! (실시간 현황판)'
                    : '🏁 학급 방탈출 레이스 종료';
        }

        if ($('classroomHostControls')) $('classroomHostControls').classList.toggle('hidden', !Cloud.isHost);
        if ($('classroomStudentNotice')) $('classroomStudentNotice').classList.toggle('hidden', Cloud.isHost);
        if ($('btnHostStartRace')) $('btnHostStartRace').classList.toggle('hidden', room.status !== 'waiting');
        if ($('btnHostEndRace')) $('btnHostEndRace').classList.toggle('hidden', room.status !== 'playing');

        // 참가자 정렬 (탈출 완료 빠른 순 → 해독 카드 많은 순)
        const players = Object.values(room.players || {});
        players.sort((a, b) => {
            if (a.escaped !== b.escaped) return a.escaped ? -1 : 1;
            if (a.escaped && b.escaped) return (a.clearTimeSec || 99999) - (b.clearTimeSec || 99999);
            return (b.solvedCards || []).length - (a.solvedCards || []).length;
        });

        if ($('classroomCountBadge')) {
            const escapedCnt = players.filter((p) => p.escaped).length;
            $('classroomCountBadge').textContent = `${players.length}명 참여 · ${escapedCnt}명 탈출`;
        }

        const grid = $('classroomPlayersGrid');
        if (grid) {
            if (players.length === 0) {
                grid.innerHTML = '<div class="col-span-full text-center py-8 text-slate-400 text-xs">학생들이 4자리 방 코드를 입력하고 입장할 때까지 기다려 주세요!</div>';
            } else {
                let escapeRank = 0;
                grid.innerHTML = players
                    .map((p) => {
                        const solved = Array.isArray(p.solvedCards) ? p.solvedCards : [];
                        const pct = Math.round((solved.length / 6) * 100);
                        if (p.escaped) escapeRank += 1;
                        const rankBadge = p.escaped
                            ? `<span class="px-2 py-0.5 rounded-full bg-amber-400 text-slate-950 font-black text-[10px]">🏆 ${escapeRank}등 탈출 (${formatTime(p.clearTimeSec)})</span>`
                            : `<span class="px-2 py-0.5 rounded-full bg-slate-800 text-sky-300 font-bold text-[10px]">${solved.length}/6 해독</span>`;
                        const cardDots = D.MYSTERY_CARDS.map((c) => {
                            const ok = solved.includes(c.card);
                            return `<span class="w-5 h-5 rounded text-[10px] font-black flex items-center justify-center ${
                                ok ? 'bg-emerald-500 text-slate-950' : 'bg-slate-950 text-slate-600 border border-slate-800'
                            }">${ok ? c.letter : c.card}</span>`;
                        }).join('');
                        return `
                            <div class="p-3.5 rounded-2xl border ${
                                p.escaped ? 'bg-emerald-950/35 border-emerald-400/60' : 'bg-slate-900/90 border-slate-700'
                            } space-y-2">
                                <div class="flex items-center justify-between gap-2">
                                    <div class="font-black text-xs text-white truncate">${p.avatar || '🕵️'} ${esc(maskName(p.name))} <span class="text-slate-400 font-normal">${esc(p.grade)}-${esc(p.classNum)}</span></div>
                                    ${rankBadge}
                                </div>
                                <div class="w-full h-2 rounded-full bg-slate-950 overflow-hidden">
                                    <div class="h-full bg-gradient-to-r from-amber-400 to-emerald-400 transition-all" style="width:${p.escaped ? 100 : pct}%"></div>
                                </div>
                                <div class="flex items-center justify-between">
                                    <div class="flex gap-1">${cardDots}</div>
                                    <span class="text-[10px] text-violet-300 font-bold">🧩 ${p.bonusSolved || 0}/12</span>
                                </div>
                            </div>
                        `;
                    })
                    .join('');
            }
        }
    }

    // ─────────────────────────────────────────────────────────────
    // 게임 시작
    // ─────────────────────────────────────────────────────────────
    function startEscapeGame({ difficulty = 'challenge', resume = false, isClassroom = false } = {}) {
        state.isClassroomMode = isClassroom;
        if (resume) {
            const draft = loadDraftMeta();
            if (draft) {
                restoreDraftIntoState(draft);
            } else {
                resetGameState(difficulty);
            }
        } else {
            resetGameState(difficulty);
            if (!isClassroom) saveDraft();
        }
        AudioEngine.play('click');
        showScreen('game');
        updateTopHud();
        setActiveClueTab('race');
        renderDetectiveNotebook();
        startTimer();
    }

    // ─────────────────────────────────────────────────────────────
    // 교사 전용 관리 모드 (WaurimalAuth 연동)
    // ─────────────────────────────────────────────────────────────
    function openTeacherModal() {
        const authed = global.WaurimalAuth && global.WaurimalAuth.isAuthenticated();
        if ($('teacherAuthView')) $('teacherAuthView').classList.toggle('hidden', authed);
        if ($('teacherPanelView')) $('teacherPanelView').classList.toggle('hidden', !authed);
        if (authed) {
            renderTeacherPanel();
        } else if ($('teacherPwInput')) {
            $('teacherPwInput').value = '';
        }
        openDialog('teacherDialog');
    }

    function handleTeacherLogin() {
        const pw = $('teacherPwInput') ? $('teacherPwInput').value.trim() : '';
        const ok = global.WaurimalAuth ? global.WaurimalAuth.authenticate(pw) : pw === (localStorage.getItem('waurimal_admin_pw') || '4657');
        if (!ok) {
            AudioEngine.play('wrong');
            showToast('교사 비밀번호가 올바르지 않습니다.', true);
            return;
        }
        AudioEngine.play('unlock');
        if ($('teacherAuthView')) $('teacherAuthView').classList.add('hidden');
        if ($('teacherPanelView')) $('teacherPanelView').classList.remove('hidden');
        renderTeacherPanel();
    }

    function switchTeacherTab(tab) {
        document.querySelectorAll('.teacher-tab-btn').forEach((btn) => {
            const active = btn.getAttribute('data-teacher-tab') === tab;
            btn.className = active
                ? 'teacher-tab-btn px-3.5 py-1.5 rounded-xl bg-indigo-500 text-white font-black cursor-pointer'
                : 'teacher-tab-btn px-3.5 py-1.5 rounded-xl bg-slate-800 text-slate-300 font-bold cursor-pointer';
        });
        if ($('teacherTabAnswers')) $('teacherTabAnswers').classList.toggle('hidden', tab !== 'answers');
        if ($('teacherTabHof')) $('teacherTabHof').classList.toggle('hidden', tab !== 'hof');
        if ($('teacherTabPassword')) $('teacherTabPassword').classList.toggle('hidden', tab !== 'password');
    }

    function renderTeacherPanel() {
        if ($('teacherAnswerTableWrap')) {
            $('teacherAnswerTableWrap').innerHTML = buildAnswerTableHTML();
        }
        const hofWrap = $('teacherHofList');
        if (hofWrap) {
            if (!latestHofRecords.length) {
                hofWrap.innerHTML = '<div class="text-center py-6 text-slate-500">저장된 탈출 기록이 없습니다.</div>';
            } else {
                const sorted = [...latestHofRecords].sort((a, b) => (b.score || 0) - (a.score || 0));
                hofWrap.innerHTML = sorted
                    .map(
                        (r, i) => `
                        <div class="p-2.5 rounded-xl bg-slate-950 border border-slate-800 flex items-center justify-between gap-2">
                            <div class="min-w-0">
                                <span class="font-black text-amber-300 mr-1.5">${i + 1}.</span>
                                <span class="font-bold text-white">${esc(r.name)}</span>
                                <span class="text-slate-400 ml-1">(${esc(r.grade)}학년 ${esc(r.classNum)}반 ${r.studentNum ? esc(r.studentNum) + '번' : ''})</span>
                                <span class="text-sky-300 ml-2">⏱️ ${formatTimeKorean(r.clearTimeSec)}</span>
                                <span class="text-emerald-300 ml-2 font-black">${Number(r.score || 0).toLocaleString()}점</span>
                            </div>
                            <button type="button" data-del-hof="${esc(r.id)}" class="px-2 py-1 rounded-lg bg-rose-600/25 hover:bg-rose-600/45 text-rose-300 font-bold cursor-pointer shrink-0">삭제</button>
                        </div>
                    `
                    )
                    .join('');
            }
        }
    }

    function exportHofCsv() {
        if (!latestHofRecords.length) {
            showToast('내보낼 기록이 없습니다.', true);
            return;
        }
        const header = ['순위', '학년', '반', '번호', '이름', '점수', '소요시간(초)', '보너스퍼즐', '힌트사용', '기록일시'];
        const sorted = [...latestHofRecords].sort((a, b) => (b.score || 0) - (a.score || 0));
        const rows = sorted.map((r, i) => [
            i + 1,
            r.grade || '',
            r.classNum || '',
            r.studentNum || '',
            r.name || '',
            r.score || 0,
            r.clearTimeSec || 0,
            r.bonusSolved || 0,
            r.hintsUsed || 0,
            r.createdAt ? new Date(r.createdAt).toLocaleString('ko-KR') : ''
        ]);
        const csv = '\uFEFF' + [header].concat(rows).map((row) => row.map((v) => `"${String(v).replace(/"/g, '""')}"`).join(',')).join('\n');
        const blob = new Blob([csv], { type: 'text/csv;charset=utf-8;' });
        const url = URL.createObjectURL(blob);
        const a = document.createElement('a');
        a.href = url;
        a.download = `waurimal_escape_scores_${new Date().toISOString().slice(0, 10)}.csv`;
        document.body.appendChild(a);
        a.click();
        a.remove();
        URL.revokeObjectURL(url);
    }

    function saveNewTeacherPassword() {
        const cur = ($('pwChangeCurrent') ? $('pwChangeCurrent').value : '').trim();
        const next = ($('pwChangeNew') ? $('pwChangeNew').value : '').trim();
        const conf = ($('pwChangeConfirm') ? $('pwChangeConfirm').value : '').trim();

        const validCur = global.WaurimalAuth ? global.WaurimalAuth.verify(cur) : cur === (localStorage.getItem('waurimal_admin_pw') || '4657');
        if (!validCur) {
            showToast('현재 비밀번호가 일치하지 않습니다.', true);
            return;
        }
        if (next.length < 4) {
            showToast('새 비밀번호는 4자리 이상이어야 합니다.', true);
            return;
        }
        if (next !== conf) {
            showToast('새 비밀번호와 확인 입력이 일치하지 않습니다.', true);
            return;
        }
        if (global.WaurimalAuth) {
            const res = global.WaurimalAuth.setPw(next);
            if (!res.success) {
                showToast(res.message || '변경 실패', true);
                return;
            }
        } else {
            localStorage.setItem('waurimal_admin_pw', next);
        }
        $('pwChangeCurrent').value = '';
        $('pwChangeNew').value = '';
        $('pwChangeConfirm').value = '';
        AudioEngine.play('unlock');
        showToast('와우리말 전 게임 공용 교사 비밀번호가 변경되었습니다!');
    }

    // ─────────────────────────────────────────────────────────────
    // 네이티브 <dialog> 제어 & Safari closedby="any" 폴백 (modern-web-guidance)
    // ─────────────────────────────────────────────────────────────
    function openDialog(id) {
        const dlg = $(id);
        if (!dlg) return;
        if (typeof dlg.showModal === 'function') {
            if (!dlg.open) dlg.showModal();
        } else {
            dlg.setAttribute('open', '');
        }
    }

    function closeDialog(id) {
        const dlg = $(id);
        if (!dlg) return;
        if (typeof dlg.close === 'function' && dlg.open) {
            dlg.close();
        } else {
            dlg.removeAttribute('open');
        }
    }

    function installDialogLightDismissFallback() {
        if (!('closedBy' in HTMLDialogElement.prototype)) {
            const outside = (e, dialog) => {
                const r = dialog.getBoundingClientRect();
                return e.clientX < r.left || e.clientX > r.right || e.clientY < r.top || e.clientY > r.bottom;
            };
            document.querySelectorAll('dialog[closedby="any"]').forEach((dialog) => {
                let pressedOutside = false;
                dialog.addEventListener('pointerdown', (e) => {
                    pressedOutside = outside(e, dialog);
                });
                dialog.addEventListener('pointerup', (e) => {
                    if (pressedOutside && outside(e, dialog) && dialog.open) dialog.close();
                });
            });
        }
    }

    // ─────────────────────────────────────────────────────────────
    // 이벤트 바인딩
    // ─────────────────────────────────────────────────────────────
    function bindEvents() {
        // 헤더 버튼
        if ($('btnHeaderHome')) {
            $('btnHeaderHome').addEventListener('click', () => {
                AudioEngine.play('click');
                if (state.isClassroomMode) Cloud.leaveRoom();
                showScreen('home');
            });
        }
        if ($('btnToggleTTS')) {
            $('btnToggleTTS').addEventListener('click', () => {
                const on = AudioEngine.toggleTTS();
                if ($('ttsStatusLabel')) $('ttsStatusLabel').textContent = on ? '발음 ON' : '발음 OFF';
                showToast(on ? '🔊 영어 원어민 발음 듣기가 켜졌습니다.' : '🔇 영어 발음 듣기가 꺼졌습니다.');
            });
        }
        if ($('btnOpenTeacherHeader')) $('btnOpenTeacherHeader').addEventListener('click', openTeacherModal);
        if ($('btnHomeTeacher')) $('btnHomeTeacher').addEventListener('click', openTeacherModal);
        if ($('btnOpenRules')) $('btnOpenRules').addEventListener('click', () => openDialog('ruleDialog'));
        if ($('btnHomeRules')) $('btnHomeRules').addEventListener('click', () => openDialog('ruleDialog'));

        // 학생 SSO 저장
        if ($('btnSaveStudentProfile')) {
            $('btnSaveStudentProfile').addEventListener('click', saveStudentProfileToSSO);
        }

        // 로비 모드 탭 전환
        document.querySelectorAll('.mode-tab-btn').forEach((btn) => {
            btn.addEventListener('click', () => {
                const mode = btn.getAttribute('data-mode');
                state.lobbyMode = mode;
                AudioEngine.play('click');
                document.querySelectorAll('.mode-tab-btn').forEach((b) => {
                    const active = b.getAttribute('data-mode') === mode;
                    b.className = active
                        ? 'mode-tab-btn py-3.5 px-4 rounded-2xl border-2 flex flex-col items-center gap-1 transition-all cursor-pointer relative bg-gradient-to-br from-amber-300 via-amber-400 to-amber-500 border-amber-200 text-slate-950 shadow-lg ring-4 ring-amber-400/30'
                        : 'mode-tab-btn py-3.5 px-4 rounded-2xl border-2 flex flex-col items-center gap-1 transition-all cursor-pointer relative border-slate-700 bg-slate-900/80 text-slate-300 hover:border-slate-500';
                });
                if ($('sectionSoloOptions')) $('sectionSoloOptions').classList.toggle('hidden', mode !== 'solo');
                if ($('sectionClassroomOptions')) $('sectionClassroomOptions').classList.toggle('hidden', mode !== 'classroom');
            });
        });

        // 개인/모둠 시작 & 드래프트 초기화
        if ($('btnResetSavedDraft')) {
            $('btnResetSavedDraft').addEventListener('click', () => {
                clearDraft();
                updateLobbyResumeUI();
                showToast('저장된 탐정 노트를 초기화했습니다.');
            });
        }
        if ($('btnStartSoloEscape')) {
            $('btnStartSoloEscape').addEventListener('click', () => {
                const diff = $('soloDifficultySelect') ? $('soloDifficultySelect').value : 'challenge';
                const hasDraft = Boolean(loadDraftMeta());
                startEscapeGame({ difficulty: diff, resume: hasDraft, isClassroom: false });
            });
        }

        // 학급 방 만들기 / 입장
        if ($('btnCreateClassRoom')) {
            $('btnCreateClassRoom').addEventListener('click', async () => {
                const prof = getStudentProfile();
                const timeLimitMin = Number($('hostTimeLimitSelect') ? $('hostTimeLimitSelect').value : 30);
                const hostMode = $('hostModeSelect') ? $('hostModeSelect').value : 'spectator';
                try {
                    AudioEngine.play('click');
                    const roomId = await Cloud.createRoom(prof, { timeLimitMin, hostMode, difficulty: 'challenge' });
                    state.isClassroomMode = true;
                    showToast(`🏫 학급 방 [${roomId}]이 개설되었습니다!`);
                    showScreen('classroom');
                } catch (err) {
                    showToast(err.message || '방 생성에 실패했습니다.', true);
                }
            });
        }
        if ($('btnJoinClassRoom')) {
            $('btnJoinClassRoom').addEventListener('click', async () => {
                const code = $('joinRoomCodeInput') ? $('joinRoomCodeInput').value.trim() : '';
                const prof = getStudentProfile();
                if (!prof.rawName) {
                    showToast('먼저 상단 학생 로그인에 이름을 입력해 주세요!', true);
                    if ($('globalStudentNameInput')) $('globalStudentNameInput').focus();
                    return;
                }
                try {
                    AudioEngine.play('click');
                    const room = await Cloud.joinRoom(code, prof);
                    state.isClassroomMode = true;
                    if (room.status === 'playing') {
                        startEscapeGame({ difficulty: 'challenge', resume: false, isClassroom: true });
                    } else {
                        showToast(`📡 학급 방 [${code}] 입장 완료!`);
                        showScreen('classroom');
                    }
                } catch (err) {
                    showToast(err.message || '방 입장에 실패했습니다.', true);
                }
            });
        }
        if ($('btnCopyRoomCode')) {
            $('btnCopyRoomCode').addEventListener('click', () => {
                const code = Cloud.currentRoomId || '';
                if (code && navigator.clipboard) {
                    navigator.clipboard.writeText(code).catch(() => {});
                    showToast(`방 코드 [${code}] 복사 완료!`);
                }
            });
        }
        if ($('btnHostStartRace')) {
            $('btnHostStartRace').addEventListener('click', async () => {
                await Cloud.startRoomGame();
                AudioEngine.play('unlock');
                showToast('🏁 학급 방탈출 레이스가 시작되었습니다!');
            });
        }
        if ($('btnHostEndRace')) {
            $('btnHostEndRace').addEventListener('click', async () => {
                await Cloud.endRoomGame();
                showToast('레이스가 종료되었습니다.');
            });
        }
        if ($('btnLeaveClassRoom')) {
            $('btnLeaveClassRoom').addEventListener('click', () => {
                Cloud.leaveRoom();
                state.isClassroomMode = false;
                showScreen('home');
            });
        }

        // 명예의 전당 필터
        document.querySelectorAll('.hof-filter-btn').forEach((btn) => {
            btn.addEventListener('click', () => {
                state.hofFilter = btn.getAttribute('data-hof-filter') || 'all';
                renderHofList();
            });
        });

        // 모바일 자료실 ↔ 탐정 노트 전환
        if ($('btnMobileTabEvidence')) {
            $('btnMobileTabEvidence').addEventListener('click', () => {
                $('evidenceDeskPane').classList.remove('hidden');
                $('detectiveNotebookPane').classList.add('hidden');
                $('btnMobileTabEvidence').className = 'py-2.5 rounded-xl bg-amber-500 text-slate-950 font-black text-xs shadow cursor-pointer';
                $('btnMobileTabNotebook').className = 'py-2.5 rounded-xl bg-slate-800 text-slate-300 border border-slate-700 font-bold text-xs cursor-pointer';
            });
        }
        if ($('btnMobileTabNotebook')) {
            $('btnMobileTabNotebook').addEventListener('click', () => {
                $('evidenceDeskPane').classList.add('hidden');
                $('detectiveNotebookPane').classList.remove('hidden');
                $('btnMobileTabNotebook').className = 'py-2.5 rounded-xl bg-amber-500 text-slate-950 font-black text-xs shadow cursor-pointer';
                $('btnMobileTabEvidence').className = 'py-2.5 rounded-xl bg-slate-800 text-slate-300 border border-slate-700 font-bold text-xs cursor-pointer';
            });
        }

        // 단서 탭 전환
        document.querySelectorAll('.clue-tab-btn').forEach((btn) => {
            btn.addEventListener('click', () => {
                AudioEngine.play('click');
                setActiveClueTab(btn.getAttribute('data-clue-tab'));
            });
        });

        // 게임 상단 액션 모달
        if ($('btnOpenFinalLock')) $('btnOpenFinalLock').addEventListener('click', openFinalLockModal);
        if ($('btnSubmitFinalLock')) $('btnSubmitFinalLock').addEventListener('click', submitFinalLock);
        if ($('btnOpenBonusModal')) {
            $('btnOpenBonusModal').addEventListener('click', () => {
                renderBonusModal();
                openDialog('bonusDialog');
            });
        }
        if ($('btnResultBonus')) {
            $('btnResultBonus').addEventListener('click', () => {
                renderBonusModal();
                openDialog('bonusDialog');
            });
        }
        if ($('btnOpenHintModal')) {
            $('btnOpenHintModal').addEventListener('click', () => {
                renderHintModal();
                openDialog('hintDialog');
            });
        }
        if ($('btnGoBonusFromHint')) {
            $('btnGoBonusFromHint').addEventListener('click', () => {
                closeDialog('hintDialog');
                renderBonusModal();
                openDialog('bonusDialog');
            });
        }

        // 결과 화면 버튼
        if ($('btnPlayAgain')) {
            $('btnPlayAgain').addEventListener('click', () => {
                clearDraft();
                startEscapeGame({ difficulty: state.difficulty, resume: false, isClassroom: false });
            });
        }
        if ($('btnBackToLobby')) {
            $('btnBackToLobby').addEventListener('click', () => {
                if (state.isClassroomMode) Cloud.leaveRoom();
                showScreen('home');
            });
        }

        // 교사 모드 이벤트
        if ($('btnTeacherLogin')) $('btnTeacherLogin').addEventListener('click', handleTeacherLogin);
        if ($('teacherPwInput')) {
            $('teacherPwInput').addEventListener('keydown', (e) => {
                if (e.key === 'Enter') handleTeacherLogin();
            });
        }
        document.querySelectorAll('.teacher-tab-btn').forEach((btn) => {
            btn.addEventListener('click', () => switchTeacherTab(btn.getAttribute('data-teacher-tab')));
        });
        if ($('btnExportHofCsv')) $('btnExportHofCsv').addEventListener('click', exportHofCsv);
        if ($('btnResetAllHof')) {
            $('btnResetAllHof').addEventListener('click', async () => {
                if (!confirm('명예의 전당 기록을 모두 초기화할까요?')) return;
                await Cloud.resetAllHof();
                renderTeacherPanel();
                showToast('명예의 전당 기록이 초기화되었습니다.');
            });
        }
        if ($('btnSaveNewTeacherPw')) $('btnSaveNewTeacherPw').addEventListener('click', saveNewTeacherPassword);

        // 보너스 세트 전환
        document.querySelectorAll('.bonus-set-btn').forEach((btn) => {
            btn.addEventListener('click', () => {
                state.activeBonusSet = Number(btn.getAttribute('data-bonus-set')) || 1;
                renderBonusModal();
            });
        });

        // 닫기 버튼 공통 위임
        document.addEventListener('click', (e) => {
            const closeBtn = e.target.closest('[data-close-dialog]');
            if (closeBtn) {
                closeDialog(closeBtn.getAttribute('data-close-dialog'));
                return;
            }

            // TTS 듣기 공통 위임
            const speakBtn = e.target.closest('[data-speak]');
            if (speakBtn) {
                AudioEngine.speakEnglish(speakBtn.getAttribute('data-speak'));
                return;
            }

            // 상단 자물쇠 슬롯 / 카드 탭 클릭
            const jumpCard = e.target.closest('[data-jump-card], [data-select-card]');
            if (jumpCard) {
                const c = jumpCard.getAttribute('data-jump-card') || jumpCard.getAttribute('data-select-card');
                if (c) {
                    state.activeCard = c;
                    AudioEngine.play('click');
                    renderDetectiveNotebook();
                }
                return;
            }

            // 1단계 경주 재생 / 취소선 / 노트 자동 반영
            if (e.target.closest('#btnReplayRace')) {
                replayRaceAnimation();
                return;
            }
            const raceCross = e.target.closest('[data-toggle-race-cross]');
            if (raceCross) {
                const num = Number(raceCross.getAttribute('data-toggle-race-cross'));
                state.crossedRaceLines[num] = !state.crossedRaceLines[num];
                AudioEngine.play('click');
                saveDraft();
                renderClueContent();
                return;
            }
            if (e.target.closest('#btnSyncRaceToNotes')) {
                const rankToCard = { 1: 'C', 2: 'E', 3: 'A', 4: 'F', 5: 'D', 6: 'B' };
                let applied = 0;
                Object.keys(rankToCard).forEach((rk) => {
                    const anim = state.raceRanks[rk];
                    if (anim) {
                        const c = rankToCard[rk];
                        if (!state.solvedCards[c]) {
                            state.cardNotes[c].animal = anim;
                            applied += 1;
                        }
                    }
                });
                AudioEngine.play('unlock');
                saveDraft();
                renderDetectiveNotebook();
                showToast(applied > 0 ? `추리한 동물 ${applied}마리를 탐정 노트(A~F)에 채웠어요!` : '먼저 1~6등 동물을 선택해 주세요!');
                return;
            }

            // 2단계 축제 안내문 행 표시 토글
            const festRow = e.target.closest('[data-festival-row]');
            if (festRow) {
                const id = Number(festRow.getAttribute('data-festival-row'));
                const cur = state.festivalMarks[id] || '';
                state.festivalMarks[id] = cur === '' ? 'real' : cur === 'real' ? 'trap' : '';
                AudioEngine.play('click');
                saveDraft();
                renderClueContent();
                return;
            }

            // 3단계 지도 워커 & 길 안내 메모
            if (e.target.closest('#btnWalkStraight')) { walkStraightOneBlock(); return; }
            if (e.target.closest('#btnTurnLeft')) { turnWalker(-1); return; }
            if (e.target.closest('#btnTurnRight')) { turnWalker(1); return; }
            if (e.target.closest('#btnWalkUndo')) { undoWalker(); return; }
            if (e.target.closest('#btnWalkReset')) { resetWalker(); return; }
            if (e.target.closest('#btnDemoPinkTree')) { runPinkTreeDemo(); return; }
            if (e.target.closest('#btnOpenRawMap')) { openDialog('rawMapDialog'); return; }
            const dirMark = e.target.closest('[data-mark-dir]');
            if (dirMark) {
                const id = Number(dirMark.getAttribute('data-mark-dir'));
                const cur = state.directionMarks[id] || '';
                state.directionMarks[id] = cur === '' ? 'real' : cur === 'real' ? 'trap' : '';
                AudioEngine.play('click');
                saveDraft();
                renderClueContent();
                return;
            }

            // 5단계 습관표 하이라이트 & 곱셈 계산기
            const habitCell = e.target.closest('[data-habit-cell]');
            if (habitCell) {
                const h = habitCell.getAttribute('data-habit-cell');
                state.highlightedHabit = state.highlightedHabit === h ? '' : h;
                AudioEngine.play('click');
                renderClueContent();
                return;
            }
            if (e.target.closest('#btnRunHabitCalc')) {
                const inp = $('habitCalcInput');
                const resEl = $('habitCalcResult');
                if (inp && resEl) {
                    const nums = inp.value.match(/\d+/g);
                    if (!nums || nums.length === 0) {
                        resEl.textContent = '숫자를 입력해 주세요! (예: 2x3x4)';
                    } else {
                        const prod = nums.reduce((acc, n) => acc * Number(n), 1);
                        resEl.textContent = `${nums.join(' × ')} = ${prod}`;
                        AudioEngine.play('click');
                    }
                }
                return;
            }

            // 6단계 학급 앨범 이름 선택 → 현재 탐정 노트 카드에 반영
            const pickAlbum = e.target.closest('[data-pick-album-name]');
            if (pickAlbum) {
                const name = pickAlbum.getAttribute('data-pick-album-name');
                const no = pickAlbum.getAttribute('data-pick-album-no');
                const cardObj = state.activeCard;
                if (!state.solvedCards[cardObj]) {
                    state.cardNotes[cardObj].name = name;
                    state.cardNotes[cardObj].number = no;
                    saveDraft();
                    renderDetectiveNotebook();
                    AudioEngine.play('click');
                    showToast(`Card ${cardObj} 탐정 노트에 ${no}번 ${name}을(를) 적었어요!`);
                }
                return;
            }

            // 탐정 노트 카드 정답 확인
            if (e.target.closest('#btnVerifyActiveCard')) {
                verifyActiveCard();
                return;
            }

            // 보너스 퍼즐 확인 & 글자 지우기
            const strikeBtn = e.target.closest('[data-strike-idx]');
            if (strikeBtn) {
                const idx = strikeBtn.getAttribute('data-strike-idx');
                state.strikeLettersState[idx] = !state.strikeLettersState[idx];
                AudioEngine.play('click');
                renderBonusModal();
                return;
            }
            const bonusSubmit = e.target.closest('[data-bonus-submit]');
            if (bonusSubmit) {
                submitBonusAnswer(bonusSubmit.getAttribute('data-bonus-submit'));
                return;
            }

            // 힌트 열람
            const hintBtn = e.target.closest('[data-open-hint]');
            if (hintBtn) {
                revealOfficialHint(hintBtn.getAttribute('data-open-hint'));
                return;
            }

            // 교사 모드 HOF 개별 삭제
            const delHof = e.target.closest('[data-del-hof]');
            if (delHof) {
                const id = delHof.getAttribute('data-del-hof');
                Cloud.deleteHofRecord(id).then(() => {
                    renderTeacherPanel();
                    showToast('해당 기록을 삭제했습니다.');
                });
            }
        });

        // 입력 변경 위임 (탐정 노트, 경주 순위, 문화 메모, 학급 앨범 검색)
        document.addEventListener('input', (e) => {
            const noteField = e.target.getAttribute('data-note-field');
            if (noteField && state.cardNotes[state.activeCard]) {
                state.cardNotes[state.activeCard][noteField] = e.target.value;
                saveDraft();
                return;
            }
            const cItem = e.target.getAttribute('data-culture-memo-item');
            if (cItem) {
                state.cultureMemos[cItem] = state.cultureMemos[cItem] || { item: '', habit: '' };
                state.cultureMemos[cItem].item = e.target.value;
                saveDraft();
                return;
            }
            const cHabit = e.target.getAttribute('data-culture-memo-habit');
            if (cHabit) {
                state.cultureMemos[cHabit] = state.cultureMemos[cHabit] || { item: '', habit: '' };
                state.cultureMemos[cHabit].habit = e.target.value;
                saveDraft();
                return;
            }
            if (e.target.id === 'albumSearchInput') {
                state.albumQuery = e.target.value;
                const pos = e.target.selectionStart;
                renderClueContent();
                const newInp = $('albumSearchInput');
                if (newInp) {
                    newInp.focus();
                    try { newInp.setSelectionRange(pos, pos); } catch (err) {}
                }
            }
        });

        document.addEventListener('change', (e) => {
            const rankAttr = e.target.getAttribute('data-race-rank');
            if (rankAttr) {
                state.raceRanks[Number(rankAttr)] = e.target.value;
                saveDraft();
                return;
            }
            const noteField = e.target.getAttribute('data-note-field');
            if (noteField && state.cardNotes[state.activeCard]) {
                state.cardNotes[state.activeCard][noteField] = e.target.value;
                saveDraft();
            }
        });

        // Enter 키로 카드 이름/보너스 퍼즐 즉시 제출
        document.addEventListener('keydown', (e) => {
            if (e.key !== 'Enter') return;
            if (e.target && e.target.id === 'cardFinalNameInput') {
                verifyActiveCard();
            } else if (e.target && e.target.hasAttribute('data-bonus-input')) {
                submitBonusAnswer(e.target.getAttribute('data-bonus-input'));
            }
        });

        // SSO 업데이트 이벤트 동기화
        global.addEventListener('waurimal_student_updated', syncStudentProfileFromSSO);
    }

    // ─────────────────────────────────────────────────────────────
    // 초기화
    // ─────────────────────────────────────────────────────────────
    function init() {
        state.cardNotes = initEmptyCardNotes();
        syncStudentProfileFromSSO();
        updateLobbyResumeUI();
        installDialogLightDismissFallback();
        bindEvents();

        if ($('ttsStatusLabel')) {
            $('ttsStatusLabel').textContent = AudioEngine.ttsEnabled ? '발음 ON' : '발음 OFF';
        }

        Cloud.onRoomChange = handleRoomSnapshot;
        Cloud.subscribeHof((records, connected) => {
            latestHofRecords = records || [];
            const badge = $('hofSyncBadge');
            if (badge) {
                badge.innerHTML = connected
                    ? '<span class="w-1.5 h-1.5 rounded-full bg-emerald-400 animate-pulse"></span> LIVE'
                    : '<span class="w-1.5 h-1.5 rounded-full bg-amber-400"></span> LOCAL';
            }
            renderHofList();
            if ($('teacherDialog') && $('teacherDialog').open && !$('teacherPanelView').classList.contains('hidden')) {
                renderTeacherPanel();
            }
        });
    }

    if (document.readyState === 'loading') {
        document.addEventListener('DOMContentLoaded', init);
    } else {
        init();
    }
})(typeof window !== 'undefined' ? window : globalThis);
