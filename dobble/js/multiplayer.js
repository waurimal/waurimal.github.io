/**
 * 와우리말 영어 도블 (English Dobble) - Firebase Firestore 실시간 멀티플레이 (최대 4인) & 명예의 전당 엔진
 * 2026 Eui Elementary School - Waurimal Project
 *
 * 주요 기능:
 * 1. 4자리 방 코드 기반 실시간 온라인 방 생성/입장 (최대 4인)
 * 2. 대기방에서 빈 자리에 컴퓨터 AI 봇 자유롭게 추가/제거 (사람+AI 혼합 최대 4인 대전 지원!)
 * 3. Firestore runTransaction 기반 선착순 심볼 매칭 원자적 판정 (동시 터치 경합 완벽 방지)
 * 4. 실시간 명예의 전당(dobble_hall_of_fame) 클라우드 동기화 + 오프라인 localStorage 폴백
 */
(function (global) {
    'use strict';

    const ROOM_COLLECTION = 'dobble_rooms';
    const HOF_COLLECTION = 'dobble_hall_of_fame';
    const HOF_LOCAL_KEY = 'waurimal_dobble_hof_v1';
    const PLAYER_ID_KEY = 'waurimal_dobble_player_id';

    const SEAT_AVATARS = ['🦊', '🐼', '🦁', '🐸'];
    const AI_PROFILES = [
        { name: 'AI 버디', avatar: '🤖' },
        { name: 'AI 루나', avatar: '🛸' },
        { name: 'AI 코코', avatar: '👾' }
    ];

    class DobbleMultiplayerEngine {
        constructor() {
            this.db = null;
            this.currentRoomId = null;
            this.roomData = null;
            this.roomUnsub = null;
            this.hofUnsub = null;
            this.isHost = false;
            this.myPlayerId = this.getOrCreatePlayerId();
            this.onRoomChange = null;
            this.onHofChange = null;
            this.hofRecords = [];
            this.cloudConnected = false;

            this.initFirebase();
        }

        getOrCreatePlayerId() {
            let pid = '';
            try {
                pid = sessionStorage.getItem(PLAYER_ID_KEY) || localStorage.getItem(PLAYER_ID_KEY);
            } catch (e) {}
            if (!pid) {
                pid = 'dp_' + Math.random().toString(36).substring(2, 10);
            }
            try {
                sessionStorage.setItem(PLAYER_ID_KEY, pid);
                localStorage.setItem(PLAYER_ID_KEY, pid);
            } catch (e) {}
            return pid;
        }

        initFirebase() {
            if (typeof global.firebase === 'undefined') return;
            try {
                if (!global.firebase.apps.length) {
                    const cfg = (global.WaurimalFirebase && typeof global.WaurimalFirebase.getConfig === 'function')
                        ? global.WaurimalFirebase.getConfig('dobble')
                        : {
                            apiKey: "AIzaSyDHCnRrVE2dVuJpf77P-1oftGpczR5WDd4",
                            authDomain: "eng-activity.firebaseapp.com",
                            projectId: "eng-activity"
                        };
                    global.firebase.initializeApp(cfg);
                }
                this.db = global.firebase.firestore();
                this.cloudConnected = true;
            } catch (e) {
                console.warn('[DobbleMultiplayer] Firebase init warning:', e);
                this.db = null;
                this.cloudConnected = false;
            }
        }

        generateRoomCode() {
            return String(Math.floor(1000 + Math.random() * 9000));
        }

        // ─────────────────────────────────────────────
        // 1. 온라인 방 생성 (호스트)
        // ─────────────────────────────────────────────
        async createRoom(hostProfile, settings) {
            if (!this.db) this.initFirebase();
            if (!this.db) {
                throw new Error('클라우드 서버에 연결할 수 없습니다. 인터넷 연결을 확인해 주세요.');
            }

            const roomId = this.generateRoomCode();
            const hostPlayer = {
                id: this.myPlayerId,
                name: hostProfile.name || '방장',
                school: hostProfile.school || '이의초등학교',
                grade: String(hostProfile.grade || '6'),
                classNum: String(hostProfile.classNum || '1'),
                studentNum: String(hostProfile.studentNum || ''),
                avatar: SEAT_AVATARS[0],
                seatIndex: 0,
                isAI: false,
                isHost: true,
                card: [],
                cardsWon: 0,
                score: 0,
                combo: 0,
                bestCombo: 0,
                wrongCount: 0,
                totalReactionMs: 0,
                joinedAt: Date.now()
            };

            const players = {};
            players[this.myPlayerId] = hostPlayer;

            const payload = {
                roomId,
                hostId: this.myPlayerId,
                maxPlayers: 4,
                status: 'waiting', // waiting | playing | ended
                settings: {
                    cardSize: Number(settings.cardSize) || 6,
                    displayMode: settings.displayMode || 'picture',
                    grade: String(settings.grade || 'all'),
                    totalRounds: Number(settings.totalRounds) || 15,
                    aiDifficulty: settings.aiDifficulty || 'normal'
                },
                players,
                deckSymbols: [],
                centerCard: [],
                remainingDeck: [], // Firestore 중첩 배열 금지 -> [{ c: [...] }] 형태 저장
                roundNum: 0,
                totalRoundsActual: 0,
                roundStartedAt: 0,
                lastEvent: null,
                matchedWords: [],
                createdAt: Date.now(),
                updatedAt: Date.now()
            };

            await this.db.collection(ROOM_COLLECTION).doc(roomId).set(payload);
            this.currentRoomId = roomId;
            this.isHost = true;
            this.listenRoom(roomId);
            return roomId;
        }

        // ─────────────────────────────────────────────
        // 2. 온라인 방 입장 (최대 4인)
        // ─────────────────────────────────────────────
        async joinRoom(roomCode, playerProfile) {
            if (!this.db) this.initFirebase();
            if (!this.db) {
                throw new Error('클라우드 서버에 연결할 수 없습니다.');
            }

            const cleanId = String(roomCode || '').trim();
            if (!/^\d{4}$/.test(cleanId)) {
                throw new Error('4자리 숫자 방 코드를 정확히 입력해 주세요.');
            }

            const roomRef = this.db.collection(ROOM_COLLECTION).doc(cleanId);

            await this.db.runTransaction(async (tx) => {
                const snap = await tx.get(roomRef);
                if (!snap.exists) {
                    throw new Error(`방 번호 [${cleanId}]를 찾을 수 없습니다.`);
                }
                const data = snap.data();
                const players = data.players || {};

                // 이미 참여 중이면 재입장 허용
                if (players[this.myPlayerId]) {
                    this.isHost = (data.hostId === this.myPlayerId);
                    return;
                }

                if (data.status !== 'waiting') {
                    throw new Error('이미 게임이 시작되었거나 종료된 방입니다.');
                }

                const existingList = Object.values(players);
                const humanList = existingList.filter(p => !p.isAI);

                if (humanList.length >= 4) {
                    throw new Error('방 인원(최대 4명)이 가득 찼습니다.');
                }

                // 빈 좌석 찾기 (4명 꽉 찼는데 AI가 있으면 AI 한 명을 밀어내고 사람이 입장)
                let seatIndex = -1;
                const usedSeats = new Set(existingList.map(p => p.seatIndex));
                for (let s = 0; s < 4; s++) {
                    if (!usedSeats.has(s)) {
                        seatIndex = s;
                        break;
                    }
                }

                const updates = { updatedAt: Date.now() };
                if (seatIndex === -1) {
                    // AI 슬롯 교체
                    const aiToReplace = existingList.find(p => p.isAI);
                    if (!aiToReplace) {
                        throw new Error('방 인원(최대 4명)이 가득 찼습니다.');
                    }
                    seatIndex = aiToReplace.seatIndex;
                    updates[`players.${aiToReplace.id}`] = global.firebase.firestore.FieldValue.delete();
                }

                updates[`players.${this.myPlayerId}`] = {
                    id: this.myPlayerId,
                    name: playerProfile.name || `플레이어${seatIndex + 1}`,
                    school: playerProfile.school || '이의초등학교',
                    grade: String(playerProfile.grade || '6'),
                    classNum: String(playerProfile.classNum || '1'),
                    studentNum: String(playerProfile.studentNum || ''),
                    avatar: SEAT_AVATARS[seatIndex % SEAT_AVATARS.length],
                    seatIndex,
                    isAI: false,
                    isHost: false,
                    card: [],
                    cardsWon: 0,
                    score: 0,
                    combo: 0,
                    bestCombo: 0,
                    wrongCount: 0,
                    totalReactionMs: 0,
                    joinedAt: Date.now()
                };

                tx.update(roomRef, updates);
                this.isHost = (data.hostId === this.myPlayerId);
            });

            this.currentRoomId = cleanId;
            this.listenRoom(cleanId);
            return cleanId;
        }

        // ─────────────────────────────────────────────
        // 3. 대기방: AI 봇 추가 / 제거 (최대 4명까지)
        // ─────────────────────────────────────────────
        async addAiBotToRoom() {
            if (!this.db || !this.currentRoomId || !this.isHost) return false;
            const roomRef = this.db.collection(ROOM_COLLECTION).doc(this.currentRoomId);

            return this.db.runTransaction(async (tx) => {
                const snap = await tx.get(roomRef);
                if (!snap.exists) return false;
                const data = snap.data();
                if (data.status !== 'waiting') return false;

                const players = data.players || {};
                const list = Object.values(players);
                if (list.length >= 4) return false;

                const usedSeats = new Set(list.map(p => p.seatIndex));
                let seatIndex = 0;
                for (let s = 0; s < 4; s++) {
                    if (!usedSeats.has(s)) {
                        seatIndex = s;
                        break;
                    }
                }

                const existingAiCount = list.filter(p => p.isAI).length;
                const aiProfile = AI_PROFILES[existingAiCount % AI_PROFILES.length];
                const aiId = `ai_seat_${seatIndex}_${Date.now().toString(36).slice(-4)}`;

                const updates = { updatedAt: Date.now() };
                updates[`players.${aiId}`] = {
                    id: aiId,
                    name: aiProfile.name,
                    school: 'AI',
                    grade: '',
                    classNum: '',
                    studentNum: '',
                    avatar: aiProfile.avatar,
                    seatIndex,
                    isAI: true,
                    isHost: false,
                    card: [],
                    cardsWon: 0,
                    score: 0,
                    combo: 0,
                    bestCombo: 0,
                    wrongCount: 0,
                    totalReactionMs: 0,
                    joinedAt: Date.now()
                };

                tx.update(roomRef, updates);
                return true;
            });
        }

        async removePlayerFromRoom(targetPlayerId) {
            if (!this.db || !this.currentRoomId || !this.isHost) return;
            if (targetPlayerId === this.myPlayerId) return;
            const roomRef = this.db.collection(ROOM_COLLECTION).doc(this.currentRoomId);
            const updates = { updatedAt: Date.now() };
            updates[`players.${targetPlayerId}`] = global.firebase.firestore.FieldValue.delete();
            await roomRef.update(updates);
        }

        async updateRoomAiDifficulty(aiDifficulty) {
            if (!this.db || !this.currentRoomId || !this.isHost) return;
            await this.db.collection(ROOM_COLLECTION).doc(this.currentRoomId).update({
                'settings.aiDifficulty': aiDifficulty,
                updatedAt: Date.now()
            });
        }

        // ─────────────────────────────────────────────
        // 4. 호스트: 게임 시작 (덱 배분 & Firestore 커밋)
        // ─────────────────────────────────────────────
        async startOnlineGame() {
            if (!this.db || !this.currentRoomId || !this.isHost || !this.roomData) return;
            const playersMap = this.roomData.players || {};
            const playerList = Object.values(playersMap).sort((a, b) => a.seatIndex - b.seatIndex);
            if (playerList.length < 2) {
                throw new Error('최소 2명 이상이 모여야 시작할 수 있습니다. (AI를 추가하거나 친구를 초대하세요!)');
            }

            const settings = this.roomData.settings || {};
            const cardSize = Number(settings.cardSize) || 6;
            const deckInfo = global.DobbleDeck.generateProjectivePlaneDeck(cardSize);
            const symbols = global.DobbleDeck.buildSymbolPool({
                count: deckInfo.totalSymbols,
                displayMode: settings.displayMode || 'picture',
                grade: settings.grade || 'all'
            });

            const cards = deckInfo.cards.slice();
            const updatedPlayers = {};

            // 각 플레이어에게 초기 카드 1장씩 배분
            playerList.forEach(p => {
                const startCard = cards.pop();
                updatedPlayers[p.id] = Object.assign({}, p, {
                    card: startCard,
                    cardsWon: 0,
                    score: 0,
                    combo: 0,
                    bestCombo: 0,
                    wrongCount: 0,
                    totalReactionMs: 0
                });
            });

            // 중앙 카드 1장 + 남은 라운드 덱 구성
            const maxAvailable = cards.length; // 중앙카드 포함
            const requestedRounds = Number(settings.totalRounds) || 15;
            const totalRoundsActual = requestedRounds === 0 ? maxAvailable : Math.min(requestedRounds, maxAvailable);
            const playableCards = cards.slice(0, totalRoundsActual);
            const centerCard = playableCards.shift();
            const remainingDeck = playableCards.map(c => ({ c })); // 중첩 배열 회피!

            await this.db.collection(ROOM_COLLECTION).doc(this.currentRoomId).update({
                status: 'playing',
                players: updatedPlayers,
                deckSymbols: symbols,
                centerCard,
                remainingDeck,
                roundNum: 1,
                totalRoundsActual,
                roundStartedAt: Date.now(),
                lastEvent: null,
                matchedWords: [],
                updatedAt: Date.now()
            });
        }

        // ─────────────────────────────────────────────
        // 5. 원자적 심볼 매칭 선점 트랜잭션
        // ─────────────────────────────────────────────
        async claimMatchOnline(claimerId, symbolId, expectedRoundNum) {
            if (!this.db || !this.currentRoomId) return { claimed: false, reason: 'offline' };
            const roomRef = this.db.collection(ROOM_COLLECTION).doc(this.currentRoomId);

            try {
                return await this.db.runTransaction(async (tx) => {
                    const snap = await tx.get(roomRef);
                    if (!snap.exists) return { claimed: false, reason: 'missing' };

                    const data = snap.data();
                    if (data.status !== 'playing') return { claimed: false, reason: 'not_playing' };
                    if (data.roundNum !== expectedRoundNum) return { claimed: false, reason: 'already_claimed' };

                    const players = data.players || {};
                    const claimer = players[claimerId];
                    if (!claimer) return { claimed: false, reason: 'no_player' };

                    const centerCard = data.centerCard || [];
                    const playerCard = claimer.card || [];

                    if (!centerCard.includes(symbolId) || !playerCard.includes(symbolId)) {
                        return { claimed: false, reason: 'mismatch' };
                    }

                    const now = Date.now();
                    const reactionMs = Math.max(250, now - (data.roundStartedAt || now));
                    const speedBonus = Math.max(0, Math.round(80 - (reactionMs / 1000) * 10));
                    const nextCombo = (claimer.combo || 0) + 1;
                    const comboBonus = Math.min(125, (nextCombo - 1) * 25);
                    const points = 100 + speedBonus + comboBonus;

                    // 승자 업데이트 (다른 플레이어는 콤보 리셋)
                    const nextPlayers = {};
                    Object.keys(players).forEach(pid => {
                        const p = Object.assign({}, players[pid]);
                        if (pid === claimerId) {
                            p.card = centerCard.slice();
                            p.cardsWon = (p.cardsWon || 0) + 1;
                            p.score = (p.score || 0) + points;
                            p.combo = nextCombo;
                            p.bestCombo = Math.max(p.bestCombo || 0, nextCombo);
                            p.totalReactionMs = (p.totalReactionMs || 0) + reactionMs;
                        } else {
                            p.combo = 0;
                        }
                        nextPlayers[pid] = p;
                    });

                    const symObj = (data.deckSymbols || []).find(s => s.id === symbolId) || { id: symbolId, en: '', kr: '', emoji: '✨' };
                    const remaining = Array.isArray(data.remainingDeck) ? data.remainingDeck.slice() : [];
                    const isLastRound = remaining.length === 0;
                    const nextCenter = isLastRound ? centerCard : remaining.shift().c;

                    const matchedWords = Array.isArray(data.matchedWords) ? data.matchedWords.slice() : [];
                    if (symObj.en && !matchedWords.some(m => m.en === symObj.en)) {
                        matchedWords.push({ en: symObj.en, kr: symObj.kr, emoji: symObj.emoji || '✨' });
                    }

                    const lastEvent = {
                        roundNum: expectedRoundNum,
                        winnerId: claimerId,
                        winnerName: claimer.name,
                        winnerAvatar: claimer.avatar,
                        symbolId,
                        en: symObj.en,
                        kr: symObj.kr,
                        emoji: symObj.emoji || '✨',
                        points,
                        combo: nextCombo,
                        reactionMs,
                        at: now
                    };

                    tx.update(roomRef, {
                        status: isLastRound ? 'ended' : 'playing',
                        players: nextPlayers,
                        centerCard: nextCenter,
                        remainingDeck: remaining,
                        roundNum: isLastRound ? expectedRoundNum : expectedRoundNum + 1,
                        roundStartedAt: now,
                        lastEvent,
                        matchedWords,
                        updatedAt: now
                    });

                    return { claimed: true, event: lastEvent, ended: isLastRound };
                });
            } catch (err) {
                console.warn('[DobbleMultiplayer] claim transaction failed:', err);
                return { claimed: false, reason: 'error' };
            }
        }

        async returnToWaitingRoom() {
            if (!this.db || !this.currentRoomId || !this.isHost) return;
            await this.db.collection(ROOM_COLLECTION).doc(this.currentRoomId).update({
                status: 'waiting',
                lastEvent: null,
                updatedAt: Date.now()
            });
        }

        listenRoom(roomId) {
            this.stopListeningRoom();
            if (!this.db) return;

            this.roomUnsub = this.db.collection(ROOM_COLLECTION).doc(roomId).onSnapshot((snap) => {
                if (!snap.exists) {
                    this.roomData = null;
                    if (typeof this.onRoomChange === 'function') {
                        this.onRoomChange({ deleted: true });
                    }
                    return;
                }
                this.roomData = snap.data();
                this.isHost = (this.roomData.hostId === this.myPlayerId);
                if (typeof this.onRoomChange === 'function') {
                    this.onRoomChange(this.roomData);
                }
            }, (err) => {
                console.warn('[DobbleMultiplayer] room snapshot error:', err);
            });
        }

        stopListeningRoom() {
            if (this.roomUnsub) {
                this.roomUnsub();
                this.roomUnsub = null;
            }
        }

        async leaveRoom() {
            const rid = this.currentRoomId;
            const pid = this.myPlayerId;
            const wasHost = this.isHost;
            const status = this.roomData ? this.roomData.status : '';
            this.stopListeningRoom();
            this.currentRoomId = null;
            this.roomData = null;
            this.isHost = false;

            if (this.db && rid) {
                try {
                    const ref = this.db.collection(ROOM_COLLECTION).doc(rid);
                    if (wasHost && status === 'waiting') {
                        await ref.delete();
                    } else if (status === 'waiting') {
                        const updates = { updatedAt: Date.now() };
                        updates[`players.${pid}`] = global.firebase.firestore.FieldValue.delete();
                        await ref.update(updates);
                    }
                } catch (e) {}
            }
        }

        // ─────────────────────────────────────────────
        // 6. 실시간 명예의 전당 (Hall of Fame)
        // ─────────────────────────────────────────────
        loadLocalHof() {
            try {
                const raw = localStorage.getItem(HOF_LOCAL_KEY);
                if (raw) {
                    const arr = JSON.parse(raw);
                    if (Array.isArray(arr)) return arr;
                }
            } catch (e) {}
            return [];
        }

        saveLocalHof(list) {
            try {
                localStorage.setItem(HOF_LOCAL_KEY, JSON.stringify((list || []).slice(0, 60)));
            } catch (e) {}
        }

        subscribeHallOfFame(callback) {
            this.onHofChange = callback;
            // 초기 로컬 표시
            this.hofRecords = this.loadLocalHof();
            if (typeof this.onHofChange === 'function') {
                this.onHofChange(this.hofRecords, false);
            }

            if (!this.db) this.initFirebase();
            if (!this.db) return;

            if (this.hofUnsub) {
                this.hofUnsub();
                this.hofUnsub = null;
            }

            this.hofUnsub = this.db.collection(HOF_COLLECTION)
                .orderBy('score', 'desc')
                .limit(60)
                .onSnapshot((snap) => {
                    const list = [];
                    snap.forEach(doc => {
                        list.push(Object.assign({ docId: doc.id }, doc.data()));
                    });
                    this.hofRecords = list;
                    this.saveLocalHof(list);
                    if (typeof this.onHofChange === 'function') {
                        this.onHofChange(list, true);
                    }
                }, (err) => {
                    console.warn('[DobbleMultiplayer] HoF snapshot fallback to local:', err);
                    if (typeof this.onHofChange === 'function') {
                        this.onHofChange(this.hofRecords, false);
                    }
                });
        }

        async submitHallOfFame(record) {
            if (!record || !record.name || Number(record.score) <= 0) return false;
            if (global.WaurimalProfanity && global.WaurimalProfanity.check(record.name)) return false;

            const cleanRec = {
                name: String(record.name).trim().slice(0, 14),
                school: String(record.school || '이의초등학교').trim(),
                grade: String(record.grade || '6'),
                classNum: String(record.classNum || '1'),
                studentNum: String(record.studentNum || ''),
                mode: record.mode || 'ai',
                cardSize: Number(record.cardSize) || 6,
                displayMode: record.displayMode || 'picture',
                cardsWon: Number(record.cardsWon) || 0,
                score: Number(record.score) || 0,
                bestCombo: Number(record.bestCombo) || 0,
                avgReactionMs: Number(record.avgReactionMs) || 0,
                wonMatch: Boolean(record.wonMatch),
                createdAt: Date.now()
            };

            // 로컬 즉시 반영
            const localList = this.loadLocalHof();
            localList.push(Object.assign({ docId: 'local_' + Date.now() }, cleanRec));
            localList.sort((a, b) => (b.score || 0) - (a.score || 0));
            this.saveLocalHof(localList);

            if (!this.db) {
                this.hofRecords = localList;
                if (typeof this.onHofChange === 'function') this.onHofChange(localList, false);
                return true;
            }

            try {
                await this.db.collection(HOF_COLLECTION).add(cleanRec);
                return true;
            } catch (e) {
                console.warn('[DobbleMultiplayer] HoF cloud save failed (saved locally):', e);
                this.hofRecords = localList;
                if (typeof this.onHofChange === 'function') this.onHofChange(localList, false);
                return false;
            }
        }

        async deleteHofRecord(docId) {
            if (!docId) return;
            const nextLocal = this.loadLocalHof().filter(r => r.docId !== docId);
            this.saveLocalHof(nextLocal);

            if (this.db && !String(docId).startsWith('local_')) {
                try {
                    await this.db.collection(HOF_COLLECTION).doc(docId).delete();
                } catch (e) {
                    console.warn('[DobbleMultiplayer] deleteHoF error:', e);
                }
            } else {
                this.hofRecords = nextLocal;
                if (typeof this.onHofChange === 'function') this.onHofChange(nextLocal, false);
            }
        }

        async resetAllHofRecords() {
            this.saveLocalHof([]);
            if (this.db) {
                try {
                    const snap = await this.db.collection(HOF_COLLECTION).get();
                    const batch = this.db.batch();
                    snap.forEach(doc => batch.delete(doc.ref));
                    await batch.commit();
                } catch (e) {
                    console.warn('[DobbleMultiplayer] resetAllHoF error:', e);
                }
            }
            this.hofRecords = [];
            if (typeof this.onHofChange === 'function') this.onHofChange([], this.cloudConnected);
        }
    }

    global.DobbleMultiplayer = new DobbleMultiplayerEngine();
})(typeof window !== 'undefined' ? window : globalThis);
