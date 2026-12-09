/**
 * 와우리말 영어 방탈출 - Firebase Firestore 실시간 학급 레이스 & 명예의 전당 엔진
 * 2026 Eui Elementary School - Waurimal Project
 */
(function (global) {
    'use strict';

    const ROOM_COLLECTION = 'escape_rooms';
    const HOF_COLLECTION = 'escape_hall_of_fame';
    const HOF_LOCAL_KEY = 'waurimal_escape_hof_v1';
    const PLAYER_ID_KEY = 'waurimal_escape_player_id';

    const AVATARS = ['🕵️', '🦊', '🦁', '🐼', '🐯', '🦉', '🐸', '🐰', '🐶', '🐱'];

    class EscapeCloudEngine {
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
                pid = 'esc_' + Math.random().toString(36).substring(2, 10);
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
                    const cfg =
                        global.WaurimalFirebase && typeof global.WaurimalFirebase.getConfig === 'function'
                            ? global.WaurimalFirebase.getConfig('escape')
                            : {
                                  apiKey: 'AIzaSyDHCnRrVE2dVuJpf77P-1oftGpczR5WDd4',
                                  authDomain: 'eng-activity.firebaseapp.com',
                                  projectId: 'eng-activity'
                              };
                    global.firebase.initializeApp(cfg);
                }
                this.db = global.firebase.firestore();
                this.cloudConnected = true;
            } catch (e) {
                console.warn('[EscapeCloud] Firebase init fallback:', e);
                this.db = null;
                this.cloudConnected = false;
            }
        }

        generateRoomCode() {
            return String(Math.floor(1000 + Math.random() * 9000));
        }

        async createRoom(hostProfile, settings) {
            if (!this.db) this.initFirebase();
            if (!this.db) {
                throw new Error('클라우드 서버에 연결할 수 없습니다. 인터넷 연결을 확인해 주세요.');
            }
            const roomId = this.generateRoomCode();
            const players = {};
            if (settings.hostMode === 'player') {
                players[this.myPlayerId] = {
                    id: this.myPlayerId,
                    name: hostProfile.name || '선생님',
                    grade: String(hostProfile.grade || '6'),
                    classNum: String(hostProfile.classNum || '1'),
                    studentNum: String(hostProfile.studentNum || ''),
                    avatar: '🕵️',
                    solvedCards: [],
                    bonusSolved: 0,
                    hintsUsed: 0,
                    escaped: false,
                    clearTimeSec: 0,
                    score: 0,
                    escapedAt: 0,
                    joinedAt: Date.now()
                };
            }

            const payload = {
                roomId,
                hostId: this.myPlayerId,
                status: 'waiting', // waiting | playing | ended
                settings: {
                    timeLimitMin: Number(settings.timeLimitMin) || 0,
                    difficulty: settings.difficulty || 'challenge',
                    hostMode: settings.hostMode || 'spectator'
                },
                players,
                startedAt: 0,
                createdAt: Date.now(),
                updatedAt: Date.now()
            };

            await this.db.collection(ROOM_COLLECTION).doc(roomId).set(payload);
            this.currentRoomId = roomId;
            this.isHost = true;
            this.listenRoom(roomId);
            return roomId;
        }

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
            const snap = await roomRef.get();
            if (!snap.exists) {
                throw new Error(`방 번호 [${cleanId}]를 찾을 수 없습니다.`);
            }
            const data = snap.data();
            if (data.status === 'ended') {
                throw new Error('이미 종료된 학급 방입니다.');
            }
            const existing = (data.players || {})[this.myPlayerId];
            if (!existing) {
                const count = Object.keys(data.players || {}).length;
                const playerObj = {
                    id: this.myPlayerId,
                    name: playerProfile.name || '탐정',
                    grade: String(playerProfile.grade || '6'),
                    classNum: String(playerProfile.classNum || '1'),
                    studentNum: String(playerProfile.studentNum || ''),
                    avatar: AVATARS[count % AVATARS.length],
                    solvedCards: [],
                    bonusSolved: 0,
                    hintsUsed: 0,
                    escaped: false,
                    clearTimeSec: 0,
                    score: 0,
                    escapedAt: 0,
                    joinedAt: Date.now()
                };
                await roomRef.update({
                    [`players.${this.myPlayerId}`]: playerObj,
                    updatedAt: Date.now()
                });
            }
            this.currentRoomId = cleanId;
            this.isHost = data.hostId === this.myPlayerId;
            this.listenRoom(cleanId);
            return data;
        }

        listenRoom(roomId) {
            if (this.roomUnsub) {
                this.roomUnsub();
                this.roomUnsub = null;
            }
            if (!this.db || !roomId) return;
            this.roomUnsub = this.db
                .collection(ROOM_COLLECTION)
                .doc(roomId)
                .onSnapshot(
                    (doc) => {
                        if (!doc.exists) return;
                        this.roomData = doc.data();
                        if (typeof this.onRoomChange === 'function') {
                            this.onRoomChange(this.roomData);
                        }
                    },
                    (err) => console.warn('[EscapeCloud] room listener warning:', err)
                );
        }

        async startRoomGame() {
            if (!this.db || !this.currentRoomId || !this.isHost) return;
            await this.db.collection(ROOM_COLLECTION).doc(this.currentRoomId).update({
                status: 'playing',
                startedAt: Date.now(),
                updatedAt: Date.now()
            });
        }

        async endRoomGame() {
            if (!this.db || !this.currentRoomId || !this.isHost) return;
            await this.db.collection(ROOM_COLLECTION).doc(this.currentRoomId).update({
                status: 'ended',
                updatedAt: Date.now()
            });
        }

        async syncPlayerProgress(progress) {
            if (!this.db || !this.currentRoomId) return;
            if (this.isHost && this.roomData && this.roomData.settings && this.roomData.settings.hostMode === 'spectator') {
                return;
            }
            try {
                await this.db
                    .collection(ROOM_COLLECTION)
                    .doc(this.currentRoomId)
                    .update({
                        [`players.${this.myPlayerId}.solvedCards`]: progress.solvedCards || [],
                        [`players.${this.myPlayerId}.bonusSolved`]: Number(progress.bonusSolved) || 0,
                        [`players.${this.myPlayerId}.hintsUsed`]: Number(progress.hintsUsed) || 0,
                        [`players.${this.myPlayerId}.escaped`]: Boolean(progress.escaped),
                        [`players.${this.myPlayerId}.clearTimeSec`]: Number(progress.clearTimeSec) || 0,
                        [`players.${this.myPlayerId}.score`]: Number(progress.score) || 0,
                        [`players.${this.myPlayerId}.escapedAt`]: progress.escaped ? Date.now() : 0,
                        updatedAt: Date.now()
                    });
            } catch (e) {
                console.warn('[EscapeCloud] progress sync warning:', e);
            }
        }

        leaveRoom() {
            if (this.roomUnsub) {
                this.roomUnsub();
                this.roomUnsub = null;
            }
            this.currentRoomId = null;
            this.roomData = null;
            this.isHost = false;
        }

        // ─────────────────────────────────────────────
        // 명예의 전당 (Hall of Fame) 실시간 동기화 + 로컬 폴백
        // ─────────────────────────────────────────────
        loadLocalHof() {
            try {
                const raw = localStorage.getItem(HOF_LOCAL_KEY);
                if (raw) {
                    const parsed = JSON.parse(raw);
                    if (Array.isArray(parsed)) return parsed;
                }
            } catch (e) {}
            return [];
        }

        saveLocalHof(list) {
            try {
                localStorage.setItem(HOF_LOCAL_KEY, JSON.stringify(list.slice(0, 100)));
            } catch (e) {}
        }

        subscribeHof(callback) {
            this.onHofChange = callback;
            this.hofRecords = this.loadLocalHof();
            if (typeof this.onHofChange === 'function') {
                this.onHofChange(this.hofRecords, this.cloudConnected);
            }

            if (!this.db) this.initFirebase();
            if (!this.db) return;

            if (this.hofUnsub) {
                this.hofUnsub();
                this.hofUnsub = null;
            }
            try {
                this.hofUnsub = this.db
                    .collection(HOF_COLLECTION)
                    .orderBy('score', 'desc')
                    .limit(120)
                    .onSnapshot(
                        (snap) => {
                            const remote = [];
                            snap.forEach((doc) => {
                                remote.push(Object.assign({ id: doc.id }, doc.data()));
                            });
                            this.hofRecords = remote;
                            this.cloudConnected = true;
                            this.saveLocalHof(remote);
                            if (typeof this.onHofChange === 'function') {
                                this.onHofChange(this.hofRecords, true);
                            }
                        },
                        (err) => {
                            console.warn('[EscapeCloud] HOF listener fallback:', err);
                            this.cloudConnected = false;
                            if (typeof this.onHofChange === 'function') {
                                this.onHofChange(this.hofRecords, false);
                            }
                        }
                    );
            } catch (e) {
                console.warn('[EscapeCloud] subscribeHof error:', e);
            }
        }

        async recordHofScore(entry) {
            const safeName = String(entry.name || '탐정').trim();
            const masked =
                global.WaurimalMask && typeof global.WaurimalMask.maskStudentName === 'function'
                    ? global.WaurimalMask.maskStudentName(safeName)
                    : safeName;

            const record = {
                name: safeName,
                maskedName: masked,
                grade: String(entry.grade || '6'),
                classNum: String(entry.classNum || '1'),
                studentNum: String(entry.studentNum || ''),
                score: Number(entry.score) || 0,
                clearTimeSec: Number(entry.clearTimeSec) || 0,
                bonusSolved: Number(entry.bonusSolved) || 0,
                hintsUsed: Number(entry.hintsUsed) || 0,
                difficulty: entry.difficulty || 'challenge',
                createdAt: Date.now()
            };

            const local = this.loadLocalHof();
            local.unshift(Object.assign({ id: 'loc_' + Date.now() }, record));
            this.saveLocalHof(local);
            this.hofRecords = local;
            if (typeof this.onHofChange === 'function') {
                this.onHofChange(this.hofRecords, this.cloudConnected);
            }

            if (this.db) {
                try {
                    await this.db.collection(HOF_COLLECTION).add(record);
                } catch (e) {
                    console.warn('[EscapeCloud] HOF cloud write warning:', e);
                }
            }
            return record;
        }

        async deleteHofRecord(docId) {
            const local = this.loadLocalHof().filter((r) => r.id !== docId);
            this.saveLocalHof(local);
            this.hofRecords = local;
            if (this.db && docId && !String(docId).startsWith('loc_')) {
                try {
                    await this.db.collection(HOF_COLLECTION).doc(docId).delete();
                } catch (e) {}
            }
            if (typeof this.onHofChange === 'function') {
                this.onHofChange(this.hofRecords, this.cloudConnected);
            }
        }

        async resetAllHof() {
            this.saveLocalHof([]);
            this.hofRecords = [];
            if (this.db) {
                try {
                    const snap = await this.db.collection(HOF_COLLECTION).limit(200).get();
                    const batch = this.db.batch();
                    snap.forEach((doc) => batch.delete(doc.ref));
                    await batch.commit();
                } catch (e) {
                    console.warn('[EscapeCloud] resetAllHof warning:', e);
                }
            }
            if (typeof this.onHofChange === 'function') {
                this.onHofChange([], this.cloudConnected);
            }
        }
    }

    global.EscapeCloud = new EscapeCloudEngine();
})(typeof window !== 'undefined' ? window : globalThis);
