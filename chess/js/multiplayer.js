/**
 * 와우리말 영어 체스 (English Chess) - Firebase Firestore 실시간 1:1 온라인 대전 & 명예의 전당 엔진
 * 2026 Eui Elementary School - Waurimal Project
 */
(function (global) {
    'use strict';

    const ROOM_COLLECTION = 'chess_rooms';
    const HOF_COLLECTION = 'chess_hall_of_fame';
    const HOF_LOCAL_KEY = 'waurimal_chess_hof_v1';
    const PLAYER_ID_KEY = 'waurimal_chess_player_id';

    class ChessMultiplayerEngine {
        constructor() {
            this.db = null;
            this.currentRoomId = null;
            this.roomData = null;
            this.roomUnsub = null;
            this.hofUnsub = null;
            this.isHost = false;
            this.myColor = 'w';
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
                pid = 'cp_' + Math.random().toString(36).substring(2, 10);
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
                        ? global.WaurimalFirebase.getConfig('chess')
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
                console.warn('[ChessMultiplayer] Firebase init warning:', e);
                this.db = null;
                this.cloudConnected = false;
            }
        }

        generateRoomCode() {
            return String(Math.floor(1000 + Math.random() * 9000));
        }

        // ─────────────────────────────────────────────
        // 1. 온라인 1:1 방 생성 (방장 = 백(White))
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
                color: 'w',
                avatar: '♔',
                quizCorrect: 0,
                quizWrong: 0,
                bestStreak: 0,
                streak: 0,
                joinedAt: Date.now()
            };

            const payload = {
                roomId,
                hostId: this.myPlayerId,
                status: 'waiting', // waiting | playing | ended
                settings: {
                    quizMode: settings.quizMode || 'en_to_kr',
                    grade: String(settings.grade || 'all'),
                    boardTheme: settings.boardTheme || 'classic'
                },
                white: hostPlayer,
                black: null,
                fen: global.ChessMeta ? global.ChessMeta.INITIAL_FEN : 'rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1',
                turn: 'w',
                moveCount: 0,
                capturedW: [],
                capturedB: [],
                moveLog: [],
                lastMove: null,
                lastEvent: null,
                result: null,
                createdAt: Date.now(),
                updatedAt: Date.now()
            };

            await this.db.collection(ROOM_COLLECTION).doc(roomId).set(payload);
            this.currentRoomId = roomId;
            this.isHost = true;
            this.myColor = 'w';
            this.listenRoom(roomId);
            return roomId;
        }

        // ─────────────────────────────────────────────
        // 2. 온라인 1:1 방 입장 (도전자 = 흑(Black))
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

                if (data.white && data.white.id === this.myPlayerId) {
                    this.isHost = (data.hostId === this.myPlayerId);
                    this.myColor = 'w';
                    return;
                }
                if (data.black && data.black.id === this.myPlayerId) {
                    this.isHost = (data.hostId === this.myPlayerId);
                    this.myColor = 'b';
                    return;
                }

                if (data.status !== 'waiting') {
                    throw new Error('이미 대국이 시작되었거나 종료된 방입니다.');
                }
                if (data.black) {
                    throw new Error('이미 2명의 대국자가 모두 입장한 방입니다.');
                }

                const blackPlayer = {
                    id: this.myPlayerId,
                    name: playerProfile.name || '도전자',
                    school: playerProfile.school || '이의초등학교',
                    grade: String(playerProfile.grade || '6'),
                    classNum: String(playerProfile.classNum || '1'),
                    studentNum: String(playerProfile.studentNum || ''),
                    color: 'b',
                    avatar: '♚',
                    quizCorrect: 0,
                    quizWrong: 0,
                    bestStreak: 0,
                    streak: 0,
                    joinedAt: Date.now()
                };

                tx.update(roomRef, {
                    black: blackPlayer,
                    updatedAt: Date.now()
                });
                this.isHost = false;
                this.myColor = 'b';
            });

            this.currentRoomId = cleanId;
            this.listenRoom(cleanId);
            return cleanId;
        }

        // ─────────────────────────────────────────────
        // 3. 대국 시작 (방장)
        // ─────────────────────────────────────────────
        async startOnlineGame() {
            if (!this.db || !this.currentRoomId || !this.isHost) return;
            const roomRef = this.db.collection(ROOM_COLLECTION).doc(this.currentRoomId);
            await this.db.runTransaction(async (tx) => {
                const snap = await tx.get(roomRef);
                if (!snap.exists) throw new Error('방이 존재하지 않습니다.');
                const data = snap.data();
                if (!data.white || !data.black) {
                    throw new Error('상대방이 아직 입장하지 않았습니다. 4자리 코드를 친구에게 알려주세요!');
                }
                const resetStats = (p) => Object.assign({}, p, {
                    quizCorrect: 0, quizWrong: 0, bestStreak: 0, streak: 0
                });
                tx.update(roomRef, {
                    status: 'playing',
                    white: resetStats(data.white),
                    black: resetStats(data.black),
                    fen: global.ChessMeta.INITIAL_FEN,
                    turn: 'w',
                    moveCount: 0,
                    capturedW: [],
                    capturedB: [],
                    moveLog: [],
                    lastMove: null,
                    lastEvent: { type: 'start', text: '체스 대국이 시작되었습니다! 백(White) 선공입니다.', at: Date.now() },
                    result: null,
                    updatedAt: Date.now()
                });
            });
        }

        // ─────────────────────────────────────────────
        // 4. 실시간 수 제출 (트랜잭션으로 턴 검증)
        // ─────────────────────────────────────────────
        async submitMove(payload) {
            if (!this.db || !this.currentRoomId) return false;
            const roomRef = this.db.collection(ROOM_COLLECTION).doc(this.currentRoomId);
            const myColor = this.myColor;

            return this.db.runTransaction(async (tx) => {
                const snap = await tx.get(roomRef);
                if (!snap.exists) return false;
                const data = snap.data();
                if (data.status !== 'playing' || data.turn !== myColor) return false;

                const nextLog = Array.isArray(data.moveLog) ? data.moveLog.slice(-59) : [];
                nextLog.push({
                    num: (data.moveCount || 0) + 1,
                    color: myColor,
                    san: payload.san,
                    quizWord: payload.quizWord || ''
                });

                const updates = {
                    fen: payload.fen,
                    turn: payload.nextTurn,
                    moveCount: (data.moveCount || 0) + 1,
                    capturedW: payload.capturedW || [],
                    capturedB: payload.capturedB || [],
                    moveLog: nextLog,
                    lastMove: payload.lastMove || null,
                    lastEvent: payload.lastEvent || null,
                    updatedAt: Date.now()
                };

                if (payload.playerStats) {
                    const key = myColor === 'w' ? 'white' : 'black';
                    const prev = data[key] || {};
                    updates[key] = Object.assign({}, prev, payload.playerStats);
                }

                if (payload.gameOver) {
                    updates.status = 'ended';
                    updates.result = payload.result || { winner: null, reason: '대국 종료' };
                }

                tx.update(roomRef, updates);
                return true;
            });
        }

        // 퀴즈 오답으로 잡기가 막혔을 때 상대에게 실시간 알림 브로드캐스트
        async broadcastQuizBlocked(eventObj, playerStats) {
            if (!this.db || !this.currentRoomId) return;
            try {
                const key = this.myColor === 'w' ? 'white' : 'black';
                const updates = {
                    lastEvent: eventObj,
                    updatedAt: Date.now()
                };
                if (playerStats && this.roomData && this.roomData[key]) {
                    updates[key] = Object.assign({}, this.roomData[key], playerStats);
                }
                await this.db.collection(ROOM_COLLECTION).doc(this.currentRoomId).update(updates);
            } catch (e) {}
        }

        async resignOnline() {
            if (!this.db || !this.currentRoomId || !this.roomData) return;
            const winnerColor = this.myColor === 'w' ? 'b' : 'w';
            const myName = (this.myColor === 'w' ? this.roomData.white : this.roomData.black)?.name || '플레이어';
            await this.db.collection(ROOM_COLLECTION).doc(this.currentRoomId).update({
                status: 'ended',
                result: { winner: winnerColor, reason: `${myName}님 기권` },
                lastEvent: { type: 'resign', text: `${myName}님이 기권했습니다.`, at: Date.now() },
                updatedAt: Date.now()
            });
        }

        async returnToWaitingRoom(swapColors = true) {
            if (!this.db || !this.currentRoomId || !this.isHost) return;
            const roomRef = this.db.collection(ROOM_COLLECTION).doc(this.currentRoomId);
            await this.db.runTransaction(async (tx) => {
                const snap = await tx.get(roomRef);
                if (!snap.exists) return;
                const data = snap.data();
                let nextW = data.white;
                let nextB = data.black;
                if (swapColors && nextW && nextB) {
                    const tmp = Object.assign({}, nextW, { color: 'b', avatar: '♚' });
                    nextW = Object.assign({}, nextB, { color: 'w', avatar: '♔' });
                    nextB = tmp;
                }
                tx.update(roomRef, {
                    status: 'waiting',
                    white: nextW,
                    black: nextB,
                    lastEvent: null,
                    result: null,
                    updatedAt: Date.now()
                });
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
                if (this.roomData.white && this.roomData.white.id === this.myPlayerId) {
                    this.myColor = 'w';
                } else if (this.roomData.black && this.roomData.black.id === this.myPlayerId) {
                    this.myColor = 'b';
                }
                if (typeof this.onRoomChange === 'function') {
                    this.onRoomChange(this.roomData);
                }
            }, (err) => {
                console.warn('[ChessMultiplayer] room snapshot error:', err);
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
                        await ref.update({ black: null, updatedAt: Date.now() });
                    }
                } catch (e) {}
            }
        }

        // ─────────────────────────────────────────────
        // 5. 실시간 명예의 전당 (Hall of Fame)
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
                    console.warn('[ChessMultiplayer] HoF snapshot fallback to local:', err);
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
                difficulty: record.difficulty || 'normal',
                outcome: record.outcome || 'win', // win | draw | loss
                captures: Number(record.captures) || 0,
                quizCorrect: Number(record.quizCorrect) || 0,
                quizWrong: Number(record.quizWrong) || 0,
                moves: Number(record.moves) || 0,
                score: Number(record.score) || 0,
                createdAt: Date.now()
            };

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
                console.warn('[ChessMultiplayer] HoF cloud save failed (saved locally):', e);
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
                    console.warn('[ChessMultiplayer] deleteHoF error:', e);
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
                    console.warn('[ChessMultiplayer] resetAllHof error:', e);
                }
            }
            this.hofRecords = [];
            if (typeof this.onHofChange === 'function') this.onHofChange([], this.cloudConnected);
        }
    }

    global.ChessMultiplayer = new ChessMultiplayerEngine();
})(typeof window !== 'undefined' ? window : globalThis);
