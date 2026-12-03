/**
 * 와우리말 영어 체스 (English Chess) - 정통 체스 규칙 & AI 엔진
 * 2026 Eui Elementary School - Waurimal Project
 *
 * 기능:
 * - 정통 체스 규칙 100% 구현 (캐슬링, 앙파상, 프로모션, 체크, 체크메이트, 스테일메이트, 기물 부족/3회 반복/50수 무승부)
 * - FEN 직렬화/역직렬화 (Firebase Firestore 실시간 1:1 동기화 최적화)
 * - 3단계 체스 AI (순한맛 / 보통맛 / 매운맛) - Alpha-Beta Pruning + Piece-Square Tables + MVV-LVA
 * - 선명한 클래식 스턴턴(Staunton) SVG 체스 기물 렌더러
 */
(function (global) {
    'use strict';

    const FILES = ['a', 'b', 'c', 'd', 'e', 'f', 'g', 'h'];
    const INITIAL_FEN = 'rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1';

    const PIECE_VALUES = {
        p: 100,
        n: 320,
        b: 330,
        r: 500,
        q: 900,
        k: 20000
    };

    const PIECE_SCORE_POINTS = {
        p: 1,
        n: 3,
        b: 3,
        r: 5,
        q: 9,
        k: 0
    };

    const PIECE_META = {
        p: { kr: '폰', en: 'Pawn', symbolW: '♙', symbolB: '♟' },
        n: { kr: '나이트', en: 'Knight', symbolW: '♘', symbolB: '♞' },
        b: { kr: '비숍', en: 'Bishop', symbolW: '♗', symbolB: '♝' },
        r: { kr: '룩', en: 'Rook', symbolW: '♖', symbolB: '♜' },
        q: { kr: '퀸', en: 'Queen', symbolW: '♕', symbolB: '♛' },
        k: { kr: '킹', en: 'King', symbolW: '♔', symbolB: '♚' }
    };

    // Piece-Square Tables (White 관점: row 0 = 8랭크, row 7 = 1랭크)
    const PST = {
        p: [
            [0,  0,  0,  0,  0,  0,  0,  0],
            [50, 50, 50, 50, 50, 50, 50, 50],
            [10, 10, 20, 30, 30, 20, 10, 10],
            [5,  5, 10, 27, 27, 10,  5,  5],
            [0,  0,  0, 24, 24,  0,  0,  0],
            [5, -5,-10,  0,  0,-10, -5,  5],
            [5, 10, 10,-20,-20, 10, 10,  5],
            [0,  0,  0,  0,  0,  0,  0,  0]
        ],
        n: [
            [-50,-40,-30,-30,-30,-30,-40,-50],
            [-40,-20,  0,  0,  0,  0,-20,-40],
            [-30,  0, 10, 15, 15, 10,  0,-30],
            [-30,  5, 15, 20, 20, 15,  5,-30],
            [-30,  0, 15, 20, 20, 15,  0,-30],
            [-30,  5, 10, 15, 15, 10,  5,-30],
            [-40,-20,  0,  5,  5,  0,-20,-40],
            [-50,-40,-30,-30,-30,-30,-40,-50]
        ],
        b: [
            [-20,-10,-10,-10,-10,-10,-10,-20],
            [-10,  0,  0,  0,  0,  0,  0,-10],
            [-10,  0,  5, 10, 10,  5,  0,-10],
            [-10,  5,  5, 10, 10,  5,  5,-10],
            [-10,  0, 10, 10, 10, 10,  0,-10],
            [-10, 10, 10, 10, 10, 10, 10,-10],
            [-10,  5,  0,  0,  0,  0,  5,-10],
            [-20,-10,-10,-10,-10,-10,-10,-20]
        ],
        r: [
            [0,  0,  0,  0,  0,  0,  0,  0],
            [5, 10, 10, 10, 10, 10, 10,  5],
            [-5,  0,  0,  0,  0,  0,  0, -5],
            [-5,  0,  0,  0,  0,  0,  0, -5],
            [-5,  0,  0,  0,  0,  0,  0, -5],
            [-5,  0,  0,  0,  0,  0,  0, -5],
            [-5,  0,  0,  0,  0,  0,  0, -5],
            [0,  0,  0,  5,  5,  0,  0,  0]
        ],
        q: [
            [-20,-10,-10, -5, -5,-10,-10,-20],
            [-10,  0,  0,  0,  0,  0,  0,-10],
            [-10,  0,  5,  5,  5,  5,  0,-10],
            [-5,   0,  5,  5,  5,  5,  0, -5],
            [0,    0,  5,  5,  5,  5,  0, -5],
            [-10,  5,  5,  5,  5,  5,  0,-10],
            [-10,  0,  5,  0,  0,  0,  0,-10],
            [-20,-10,-10, -5, -5,-10,-10,-20]
        ],
        k: [
            [-30,-40,-40,-50,-50,-40,-40,-30],
            [-30,-40,-40,-50,-50,-40,-40,-30],
            [-30,-40,-40,-50,-50,-40,-40,-30],
            [-30,-40,-40,-50,-50,-40,-40,-30],
            [-20,-30,-30,-40,-40,-30,-30,-20],
            [-10,-20,-20,-20,-20,-20,-20,-10],
            [20,  20,  0,  0,  0,  0, 20, 20],
            [20,  30, 10,  0,  0, 10, 30, 20]
        ]
    };

    // 선명한 클래식 스턴턴 SVG 기물 아이콘 (크롬북·아이패드·전자칠판 어디서나 동일한 고해상도 품질)
    function getPieceSvg(type, color) {
        const isW = color === 'w';
        const fill = isW ? '#fffdf5' : '#1e293b';
        const stroke = isW ? '#1e293b' : '#f8fafc';
        const detail = isW ? '#334155' : '#cbd5e1';
        const accent = isW ? '#e2e8f0' : '#0f172a';

        const shapes = {
            p: `
                <path d="M22.5 9c-2.21 0-4 1.79-4 4 0 .89.29 1.71.78 2.38C17.33 16.5 16 18.59 16 21c0 2.03.94 3.84 2.41 5.03-3 1.06-7.41 5.55-7.41 13.47h23c0-7.92-4.41-12.41-7.41-13.47 1.47-1.19 2.41-3 2.41-5.03 0-2.41-1.33-4.5-3.28-5.62.49-.67.78-1.49.78-2.38 0-2.21-1.79-4-4-4z"
                      fill="${fill}" stroke="${stroke}" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round"/>
                <path d="M13 37.5h19" stroke="${detail}" stroke-width="1.3" stroke-linecap="round"/>
            `,
            r: `
                <g fill="${fill}" stroke="${stroke}" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
                    <path d="M9 39h27v-3H9v3zM12 36v-4h21v4H12zM11 14V9h4v2h5V9h5v2h5V9h4v5"/>
                    <path d="M34 14l-3 3H14l-3-3"/>
                    <path d="M31 17v12.5H14V17"/>
                    <path d="M31 29.5l1.5 2.5h-20l1.5-2.5"/>
                </g>
                <path d="M14 17h17M14 29.5h17M12 32h21" fill="none" stroke="${detail}" stroke-width="1.2"/>
            `,
            n: `
                <g fill="${fill}" stroke="${stroke}" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
                    <path d="M22 10c10.5 1 16.5 8 16 29H15c0-9 10-6.5 8-21"/>
                    <path d="M24 18c.38 2.91-5.55 7.37-8 9-3 2-2.82 4.34-5 4-1.042-.94 1.41-3.04 0-3-1 0 .19 1.23-1 2-1 0-4.003 1-4-4 0-2 6-12 6-12s1.89-1.9 2-3.5c-.73-.994-.5-2-.5-3 1-1 3 2.5 3 2.5h2s.78-1.992 2.5-3c1 0 1 3 1 3"/>
                </g>
                <circle cx="15" cy="15.5" r="1.2" fill="${detail}"/>
                <path d="M9.5 25.5a.5.5 0 1 1-1 0 .5.5 0 1 1 1 0z" fill="${detail}"/>
                <path d="M24.55 10.4l-.45 1.45.5.15c3.15 1 5.65 2.49 7.9 6.75S35.75 29.06 35.25 39l-.05.5h2.25l.05-.5c.5-10.06-.88-16.85-3.25-21.34-2.37-4.49-5.79-6.64-9.19-7.16l-.51-.1z" fill="${accent}" opacity="0.28"/>
            `,
            b: `
                <g fill="${fill}" stroke="${stroke}" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
                    <path d="M9 36c3.39-.97 10.11.43 13.5-2 3.39 2.43 10.11 1.03 13.5 2 0 0 1.65.54 3 2-.68.97-1.65.99-3 .5-3.39-.97-10.11.46-13.5-1-3.39 1.46-10.11.03-13.5 1-1.354.49-2.323.47-3-.5 1.354-1.94 3-2 3-2z"/>
                    <path d="M15 32c2.5 2.5 12.5 2.5 15 0 .5-1.5 0-2 0-2 0-2.5-2.5-4-2.5-4 5.5-1.5 6-11.5-5-15.5-11 4-10.5 14-5 15.5 0 0-2.5 1.5-2.5 4 0 0-.5.5 0 2z"/>
                    <circle cx="22.5" cy="8" r="2.5"/>
                </g>
                <path d="M17.5 26h10M15 30h15m-7.5-14.5v5M20 18h5" fill="none" stroke="${detail}" stroke-width="1.5" stroke-linecap="round"/>
            `,
            q: `
                <g fill="${fill}" stroke="${stroke}" stroke-width="1.75" stroke-linecap="round" stroke-linejoin="round">
                    <circle cx="6" cy="12" r="2.5"/>
                    <circle cx="14" cy="9" r="2.5"/>
                    <circle cx="22.5" cy="8" r="2.5"/>
                    <circle cx="31" cy="9" r="2.5"/>
                    <circle cx="39" cy="12" r="2.5"/>
                    <path d="M9 26c8.5-1.5 21-1.5 27 0l2.5-12.5L31 25l-.3-14.1-5.2 13.6-3-14.5-3 14.5-5.2-13.6L14 25 6.5 13.5 9 26z"/>
                    <path d="M9 26c0 2 1.5 2 2.5 4 1 1.5 1 1 .5 3.5-1.5 1-1.5 2.5-1.5 2.5-1.5 1.5.5 2.5.5 2.5 6.5 1 16.5 1 23 0 0 0 1.5-1 0-2.5 0 0 .5-1.5-1-2.5-.5-2.5-.5-2 .5-3.5 1-2 2.5-2 2.5-4-8.5-1.5-18.5-1.5-27 0z"/>
                </g>
                <path d="M11.5 30c3.5-1 18.5-1 22 0M12 33.5c6-1 15-1 21 0" fill="none" stroke="${detail}" stroke-width="1.3" stroke-linecap="round"/>
            `,
            k: `
                <g fill="${fill}" stroke="${stroke}" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">
                    <path d="M22.5 11.63V6M20 8h5" fill="none"/>
                    <path d="M22.5 25s4.5-7.5 3-10.5c0 0-1-2.5-3-2.5s-3 2.5-3 2.5c-1.5 3 3 10.5 3 10.5"/>
                    <path d="M11.5 37c5.5 3.5 15.5 3.5 21 0v-7s9-4.5 6-10.5c-4-6.5-13.5-3.5-16 4V27v-3.5c-3.5-7.5-13-10.5-16-4-3 6 5 10 5 10V37z"/>
                </g>
                <path d="M11.5 30c5.5-3 15.5-3 21 0M11.5 33.5c5.5-3 15.5-3 21 0M11.5 37c5.5-3 15.5-3 21 0" fill="none" stroke="${detail}" stroke-width="1.35" stroke-linecap="round"/>
            `
        };

        return `<svg viewBox="0 0 45 45" class="chess-piece-svg piece-${color}" aria-hidden="true">${shapes[type] || ''}</svg>`;
    }

    function inBounds(r, c) {
        return r >= 0 && r < 8 && c >= 0 && c < 8;
    }

    function sqToCoord(r, c) {
        return FILES[c] + String(8 - r);
    }

    function coordToSq(coord) {
        if (!coord || coord.length < 2) return null;
        const c = FILES.indexOf(coord[0]);
        const r = 8 - parseInt(coord[1], 10);
        if (!inBounds(r, c)) return null;
        return { r, c };
    }

    function cloneBoard(board) {
        return board.map(row => row.map(cell => (cell ? { type: cell.type, color: cell.color } : null)));
    }

    class ChessEngine {
        constructor(fen) {
            this.reset(fen || INITIAL_FEN);
        }

        reset(fen = INITIAL_FEN) {
            this.board = Array.from({ length: 8 }, () => Array(8).fill(null));
            this.turn = 'w';
            this.castling = { wK: true, wQ: true, bK: true, bQ: true };
            this.enPassant = null;
            this.halfMoveClock = 0;
            this.fullMoveNumber = 1;
            this.captured = { w: [], b: [] }; // w: 백이 잡은 흑 기물들, b: 흑이 잡은 백 기물들
            this.history = [];
            this.lastMove = null;
            this.positionCounts = {};
            this.loadFEN(fen);
        }

        loadFEN(fen) {
            const parts = String(fen || INITIAL_FEN).trim().split(/\s+/);
            const rows = (parts[0] || '').split('/');
            this.board = Array.from({ length: 8 }, () => Array(8).fill(null));

            for (let r = 0; r < 8; r++) {
                const rowStr = rows[r] || '';
                let c = 0;
                for (let i = 0; i < rowStr.length && c < 8; i++) {
                    const ch = rowStr[i];
                    if (ch >= '1' && ch <= '8') {
                        c += parseInt(ch, 10);
                    } else {
                        const color = ch === ch.toUpperCase() ? 'w' : 'b';
                        const type = ch.toLowerCase();
                        if (PIECE_VALUES[type]) {
                            this.board[r][c] = { type, color };
                        }
                        c++;
                    }
                }
            }

            this.turn = parts[1] === 'b' ? 'b' : 'w';
            const castStr = parts[2] || '-';
            this.castling = {
                wK: castStr.includes('K'),
                wQ: castStr.includes('Q'),
                bK: castStr.includes('k'),
                bQ: castStr.includes('q')
            };
            this.enPassant = (parts[3] && parts[3] !== '-') ? coordToSq(parts[3]) : null;
            this.halfMoveClock = parseInt(parts[4] || '0', 10) || 0;
            this.fullMoveNumber = parseInt(parts[5] || '1', 10) || 1;
            this.positionCounts = {};
            const key = this.getPositionKey();
            this.positionCounts[key] = 1;
        }

        toFEN() {
            const rows = [];
            for (let r = 0; r < 8; r++) {
                let s = '';
                let empty = 0;
                for (let c = 0; c < 8; c++) {
                    const p = this.board[r][c];
                    if (!p) {
                        empty++;
                    } else {
                        if (empty > 0) {
                            s += empty;
                            empty = 0;
                        }
                        s += p.color === 'w' ? p.type.toUpperCase() : p.type;
                    }
                }
                if (empty > 0) s += empty;
                rows.push(s);
            }
            let castStr = '';
            if (this.castling.wK) castStr += 'K';
            if (this.castling.wQ) castStr += 'Q';
            if (this.castling.bK) castStr += 'k';
            if (this.castling.bQ) castStr += 'q';
            if (!castStr) castStr = '-';

            const epStr = this.enPassant ? sqToCoord(this.enPassant.r, this.enPassant.c) : '-';
            return `${rows.join('/')} ${this.turn} ${castStr} ${epStr} ${this.halfMoveClock} ${this.fullMoveNumber}`;
        }

        getPositionKey() {
            return this.toFEN().split(' ').slice(0, 4).join(' ');
        }

        findKing(color, board = this.board) {
            for (let r = 0; r < 8; r++) {
                for (let c = 0; c < 8; c++) {
                    const p = board[r][c];
                    if (p && p.color === color && p.type === 'k') {
                        return { r, c };
                    }
                }
            }
            return null;
        }

        isSquareAttacked(r, c, byColor, board = this.board) {
            // 1. Pawn attacks
            const pawnDir = byColor === 'w' ? 1 : -1; // 공격하는 폰이 서 있는 방향
            const pr = r + pawnDir;
            if (inBounds(pr, c - 1)) {
                const p = board[pr][c - 1];
                if (p && p.color === byColor && p.type === 'p') return true;
            }
            if (inBounds(pr, c + 1)) {
                const p = board[pr][c + 1];
                if (p && p.color === byColor && p.type === 'p') return true;
            }

            // 2. Knight attacks
            const kJumps = [[-2,-1],[-2,1],[-1,-2],[-1,2],[1,-2],[1,2],[2,-1],[2,1]];
            for (let i = 0; i < kJumps.length; i++) {
                const nr = r + kJumps[i][0];
                const nc = c + kJumps[i][1];
                if (inBounds(nr, nc)) {
                    const p = board[nr][nc];
                    if (p && p.color === byColor && p.type === 'n') return true;
                }
            }

            // 3. King attacks
            for (let dr = -1; dr <= 1; dr++) {
                for (let dc = -1; dc <= 1; dc++) {
                    if (dr === 0 && dc === 0) continue;
                    const nr = r + dr, nc = c + dc;
                    if (inBounds(nr, nc)) {
                        const p = board[nr][nc];
                        if (p && p.color === byColor && p.type === 'k') return true;
                    }
                }
            }

            // 4. Orthogonal sliding (Rook / Queen)
            const ortho = [[-1,0],[1,0],[0,-1],[0,1]];
            for (let i = 0; i < ortho.length; i++) {
                let nr = r + ortho[i][0];
                let nc = c + ortho[i][1];
                while (inBounds(nr, nc)) {
                    const p = board[nr][nc];
                    if (p) {
                        if (p.color === byColor && (p.type === 'r' || p.type === 'q')) return true;
                        break;
                    }
                    nr += ortho[i][0];
                    nc += ortho[i][1];
                }
            }

            // 5. Diagonal sliding (Bishop / Queen)
            const diag = [[-1,-1],[-1,1],[1,-1],[1,1]];
            for (let i = 0; i < diag.length; i++) {
                let nr = r + diag[i][0];
                let nc = c + diag[i][1];
                while (inBounds(nr, nc)) {
                    const p = board[nr][nc];
                    if (p) {
                        if (p.color === byColor && (p.type === 'b' || p.type === 'q')) return true;
                        break;
                    }
                    nr += diag[i][0];
                    nc += diag[i][1];
                }
            }

            return false;
        }

        isInCheck(color = this.turn, board = this.board) {
            const king = this.findKing(color, board);
            if (!king) return false;
            const opp = color === 'w' ? 'b' : 'w';
            return this.isSquareAttacked(king.r, king.c, opp, board);
        }

        generatePseudoMovesForSquare(r, c) {
            const p = this.board[r][c];
            if (!p) return [];
            const moves = [];
            const color = p.color;
            const opp = color === 'w' ? 'b' : 'w';

            const pushMove = (toR, toC, extra = {}) => {
                const target = this.board[toR][toC];
                const isEp = Boolean(extra.isEnPassant);
                const captured = isEp ? { type: 'p', color: opp } : (target ? { type: target.type, color: target.color } : null);
                moves.push({
                    from: { r, c },
                    to: { r: toR, c: toC },
                    piece: { type: p.type, color: p.color },
                    captured,
                    isCapture: Boolean(captured),
                    isEnPassant: isEp,
                    isCastle: extra.isCastle || null,
                    isPromotion: Boolean(extra.isPromotion),
                    promotion: extra.promotion || null
                });
            };

            if (p.type === 'p') {
                const dir = color === 'w' ? -1 : 1;
                const startRow = color === 'w' ? 6 : 1;
                const promoRow = color === 'w' ? 0 : 7;

                // 전진 1칸
                const r1 = r + dir;
                if (inBounds(r1, c) && !this.board[r1][c]) {
                    if (r1 === promoRow) {
                        pushMove(r1, c, { isPromotion: true, promotion: 'q' });
                    } else {
                        pushMove(r1, c);
                        // 시작 위치에서 전진 2칸
                        const r2 = r + dir * 2;
                        if (r === startRow && !this.board[r2][c]) {
                            pushMove(r2, c);
                        }
                    }
                }

                // 대각선 잡기 & 앙파상
                [-1, 1].forEach(dc => {
                    const nc = c + dc;
                    if (!inBounds(r1, nc)) return;
                    const target = this.board[r1][nc];
                    if (target && target.color === opp) {
                        if (r1 === promoRow) {
                            pushMove(r1, nc, { isPromotion: true, promotion: 'q' });
                        } else {
                            pushMove(r1, nc);
                        }
                    } else if (this.enPassant && this.enPassant.r === r1 && this.enPassant.c === nc) {
                        const epPawn = this.board[r][nc];
                        if (epPawn && epPawn.color === opp && epPawn.type === 'p') {
                            pushMove(r1, nc, { isEnPassant: true });
                        }
                    }
                });
            } else if (p.type === 'n') {
                const jumps = [[-2,-1],[-2,1],[-1,-2],[-1,2],[1,-2],[1,2],[2,-1],[2,1]];
                for (let i = 0; i < jumps.length; i++) {
                    const nr = r + jumps[i][0], nc = c + jumps[i][1];
                    if (!inBounds(nr, nc)) continue;
                    const target = this.board[nr][nc];
                    if (!target || target.color === opp) pushMove(nr, nc);
                }
            } else if (p.type === 'b' || p.type === 'r' || p.type === 'q') {
                const dirs = [];
                if (p.type === 'b' || p.type === 'q') dirs.push([-1,-1],[-1,1],[1,-1],[1,1]);
                if (p.type === 'r' || p.type === 'q') dirs.push([-1,0],[1,0],[0,-1],[0,1]);
                for (let i = 0; i < dirs.length; i++) {
                    let nr = r + dirs[i][0];
                    let nc = c + dirs[i][1];
                    while (inBounds(nr, nc)) {
                        const target = this.board[nr][nc];
                        if (!target) {
                            pushMove(nr, nc);
                        } else {
                            if (target.color === opp) pushMove(nr, nc);
                            break;
                        }
                        nr += dirs[i][0];
                        nc += dirs[i][1];
                    }
                }
            } else if (p.type === 'k') {
                for (let dr = -1; dr <= 1; dr++) {
                    for (let dc = -1; dc <= 1; dc++) {
                        if (dr === 0 && dc === 0) continue;
                        const nr = r + dr, nc = c + dc;
                        if (!inBounds(nr, nc)) continue;
                        const target = this.board[nr][nc];
                        if (!target || target.color === opp) pushMove(nr, nc);
                    }
                }

                // 캐슬링
                const homeRow = color === 'w' ? 7 : 0;
                if (r === homeRow && c === 4 && !this.isInCheck(color)) {
                    const canK = color === 'w' ? this.castling.wK : this.castling.bK;
                    const canQ = color === 'w' ? this.castling.wQ : this.castling.bQ;

                    if (canK && !this.board[homeRow][5] && !this.board[homeRow][6]) {
                        const rook = this.board[homeRow][7];
                        if (rook && rook.color === color && rook.type === 'r') {
                            if (!this.isSquareAttacked(homeRow, 5, opp) && !this.isSquareAttacked(homeRow, 6, opp)) {
                                pushMove(homeRow, 6, { isCastle: 'K' });
                            }
                        }
                    }

                    if (canQ && !this.board[homeRow][3] && !this.board[homeRow][2] && !this.board[homeRow][1]) {
                        const rook = this.board[homeRow][0];
                        if (rook && rook.color === color && rook.type === 'r') {
                            if (!this.isSquareAttacked(homeRow, 3, opp) && !this.isSquareAttacked(homeRow, 2, opp)) {
                                pushMove(homeRow, 2, { isCastle: 'Q' });
                            }
                        }
                    }
                }
            }

            return moves;
        }

        isMoveLegal(move) {
            const simBoard = cloneBoard(this.board);
            const { from, to, piece, isEnPassant, isCastle, promotion } = move;
            simBoard[to.r][to.c] = { type: (move.isPromotion && promotion) ? promotion : piece.type, color: piece.color };
            simBoard[from.r][from.c] = null;

            if (isEnPassant) {
                simBoard[from.r][to.c] = null;
            }
            if (isCastle === 'K') {
                simBoard[from.r][5] = simBoard[from.r][7];
                simBoard[from.r][7] = null;
            } else if (isCastle === 'Q') {
                simBoard[from.r][3] = simBoard[from.r][0];
                simBoard[from.r][0] = null;
            }

            return !this.isInCheck(piece.color, simBoard);
        }

        getLegalMovesFrom(r, c) {
            const p = this.board[r][c];
            if (!p || p.color !== this.turn) return [];
            return this.generatePseudoMovesForSquare(r, c).filter(m => this.isMoveLegal(m));
        }

        getAllLegalMoves(color = this.turn) {
            const moves = [];
            for (let r = 0; r < 8; r++) {
                for (let c = 0; c < 8; c++) {
                    const p = this.board[r][c];
                    if (p && p.color === color) {
                        const pseudo = this.generatePseudoMovesForSquare(r, c);
                        for (let i = 0; i < pseudo.length; i++) {
                            if (this.isMoveLegal(pseudo[i])) {
                                moves.push(pseudo[i]);
                            }
                        }
                    }
                }
            }
            return moves;
        }

        formatSAN(move, allMovesBefore) {
            if (move.isCastle === 'K') return 'O-O';
            if (move.isCastle === 'Q') return 'O-O-O';

            const dest = sqToCoord(move.to.r, move.to.c);
            let san = '';
            if (move.piece.type === 'p') {
                if (move.isCapture) {
                    san += FILES[move.from.c] + 'x';
                }
                san += dest;
                if (move.isPromotion) {
                    san += '=' + (move.promotion || 'q').toUpperCase();
                }
            } else {
                san += move.piece.type.toUpperCase();
                // 동종 기물 구분
                const ambiguous = (allMovesBefore || []).filter(m =>
                    m.piece.type === move.piece.type &&
                    (m.from.r !== move.from.r || m.from.c !== move.from.c) &&
                    m.to.r === move.to.r && m.to.c === move.to.c
                );
                if (ambiguous.length > 0) {
                    const sameFile = ambiguous.some(m => m.from.c === move.from.c);
                    const sameRank = ambiguous.some(m => m.from.r === move.from.r);
                    if (!sameFile) san += FILES[move.from.c];
                    else if (!sameRank) san += String(8 - move.from.r);
                    else san += sqToCoord(move.from.r, move.from.c);
                }
                if (move.isCapture) san += 'x';
                san += dest;
            }
            return san;
        }

        makeMove(move, promotionChoice = null, fast = false) {
            let legal = move;
            if (!fast) {
                legal = this.getLegalMovesFrom(move.from.r, move.from.c).find(
                    m => m.to.r === move.to.r && m.to.c === move.to.c
                );
                if (!legal) return null;
            }

            const chosenPromo = legal.isPromotion ? (promotionChoice || move.promotion || 'q') : null;
            const actualMove = fast ? legal : Object.assign({}, legal, { promotion: chosenPromo });
            let san = '';
            if (!fast) {
                const allMovesBefore = this.getAllLegalMoves(this.turn);
                san = this.formatSAN(actualMove, allMovesBefore);
            }

            // Undo용 스냅샷 저장
            const snapshot = fast ? {
                board: cloneBoard(this.board),
                turn: this.turn,
                castling: Object.assign({}, this.castling),
                enPassant: this.enPassant ? { r: this.enPassant.r, c: this.enPassant.c } : null,
                halfMoveClock: this.halfMoveClock,
                fullMoveNumber: this.fullMoveNumber,
                fast: true
            } : {
                fen: this.toFEN(),
                capturedW: this.captured.w.slice(),
                capturedB: this.captured.b.slice(),
                lastMove: this.lastMove ? Object.assign({}, this.lastMove) : null,
                positionCounts: Object.assign({}, this.positionCounts),
                fast: false
            };

            const { from, to, piece, isEnPassant, isCastle, captured } = actualMove;

            // 보드 갱신
            this.board[to.r][to.c] = {
                type: actualMove.isPromotion ? chosenPromo : piece.type,
                color: piece.color
            };
            this.board[from.r][from.c] = null;

            if (isEnPassant) {
                this.board[from.r][to.c] = null;
            }
            if (isCastle === 'K') {
                this.board[from.r][5] = this.board[from.r][7];
                this.board[from.r][7] = null;
            } else if (isCastle === 'Q') {
                this.board[from.r][3] = this.board[from.r][0];
                this.board[from.r][0] = null;
            }

            // 잡은 기물 기록
            if (!fast && captured) {
                this.captured[piece.color].push(captured.type);
            }

            // 캐슬링 권리 갱신
            if (piece.type === 'k') {
                if (piece.color === 'w') { this.castling.wK = false; this.castling.wQ = false; }
                else { this.castling.bK = false; this.castling.bQ = false; }
            }
            if (from.r === 7 && from.c === 0) this.castling.wQ = false;
            if (from.r === 7 && from.c === 7) this.castling.wK = false;
            if (from.r === 0 && from.c === 0) this.castling.bQ = false;
            if (from.r === 0 && from.c === 7) this.castling.bK = false;
            if (to.r === 7 && to.c === 0) this.castling.wQ = false;
            if (to.r === 7 && to.c === 7) this.castling.wK = false;
            if (to.r === 0 && to.c === 0) this.castling.bQ = false;
            if (to.r === 0 && to.c === 7) this.castling.bK = false;

            // 앙파상 타깃 갱신
            if (piece.type === 'p' && Math.abs(to.r - from.r) === 2) {
                this.enPassant = { r: (from.r + to.r) / 2, c: from.c };
            } else {
                this.enPassant = null;
            }

            // 50수 규칙 & 턴 전환
            if (piece.type === 'p' || captured) {
                this.halfMoveClock = 0;
            } else {
                this.halfMoveClock++;
            }

            if (this.turn === 'b') {
                this.fullMoveNumber++;
            }
            this.turn = this.turn === 'w' ? 'b' : 'w';

            if (!fast) {
                // 체크 / 체크메이트 표기 추가
                const status = this.getGameStatus();
                if (status.status === 'checkmate') san += '#';
                else if (status.inCheck) san += '+';

                actualMove.san = san;
                actualMove.inCheck = status.inCheck;
                actualMove.status = status.status;

                // 반복 포지션 카운트
                const key = this.getPositionKey();
                this.positionCounts[key] = (this.positionCounts[key] || 0) + 1;

                this.lastMove = actualMove;
            }

            this.history.push({ move: actualMove, snapshot });

            return actualMove;
        }

        undo() {
            if (!this.history.length) return false;
            const entry = this.history.pop();
            const snap = entry.snapshot;
            if (snap.fast) {
                this.board = snap.board;
                this.turn = snap.turn;
                this.castling = snap.castling;
                this.enPassant = snap.enPassant;
                this.halfMoveClock = snap.halfMoveClock;
                this.fullMoveNumber = snap.fullMoveNumber;
            } else {
                this.loadFEN(snap.fen);
                this.captured = { w: snap.capturedW.slice(), b: snap.capturedB.slice() };
                this.lastMove = snap.lastMove;
                this.positionCounts = Object.assign({}, snap.positionCounts);
            }
            return entry.move;
        }

        isInsufficientMaterial() {
            const pieces = [];
            for (let r = 0; r < 8; r++) {
                for (let c = 0; c < 8; c++) {
                    const p = this.board[r][c];
                    if (p && p.type !== 'k') {
                        pieces.push({ type: p.type, color: p.color, sqColor: (r + c) % 2 });
                    }
                }
            }
            if (pieces.length === 0) return true; // K vs K
            if (pieces.length === 1 && (pieces[0].type === 'b' || pieces[0].type === 'n')) return true; // K+B or K+N vs K
            if (pieces.length === 2 && pieces[0].type === 'b' && pieces[1].type === 'b' &&
                pieces[0].color !== pieces[1].color && pieces[0].sqColor === pieces[1].sqColor) {
                return true; // K+B vs K+B (같은 색 칸 비숍)
            }
            return false;
        }

        getGameStatus() {
            const legalMoves = this.getAllLegalMoves(this.turn);
            const inCheck = this.isInCheck(this.turn);

            if (legalMoves.length === 0) {
                if (inCheck) {
                    return {
                        over: true,
                        status: 'checkmate',
                        winner: this.turn === 'w' ? 'b' : 'w',
                        inCheck: true,
                        reason: '체크메이트!'
                    };
                }
                return {
                    over: true,
                    status: 'stalemate',
                    winner: null,
                    inCheck: false,
                    reason: '스테일메이트 (무승부)'
                };
            }

            if (this.isInsufficientMaterial()) {
                return {
                    over: true,
                    status: 'draw_material',
                    winner: null,
                    inCheck,
                    reason: '기물 부족 무승부'
                };
            }

            if (this.halfMoveClock >= 100) {
                return {
                    over: true,
                    status: 'draw_50move',
                    winner: null,
                    inCheck,
                    reason: '50수 규칙 무승부'
                };
            }

            const key = this.getPositionKey();
            if ((this.positionCounts[key] || 0) >= 3) {
                return {
                    over: true,
                    status: 'draw_repetition',
                    winner: null,
                    inCheck,
                    reason: '3회 동형 반복 무승부'
                };
            }

            return {
                over: false,
                status: inCheck ? 'check' : 'playing',
                winner: null,
                inCheck,
                reason: ''
            };
        }

        getMaterialAdvantage() {
            let wScore = 0;
            let bScore = 0;
            for (let r = 0; r < 8; r++) {
                for (let c = 0; c < 8; c++) {
                    const p = this.board[r][c];
                    if (!p) continue;
                    const val = PIECE_SCORE_POINTS[p.type] || 0;
                    if (p.color === 'w') wScore += val;
                    else bScore += val;
                }
            }
            return { w: wScore, b: bScore, diff: wScore - bScore };
        }

        // ─────────────────────────────────────────────
        // AI 평가 함수 & Minimax Alpha-Beta 탐색
        // ─────────────────────────────────────────────
        evaluateBoard() {
            let total = 0;
            for (let r = 0; r < 8; r++) {
                for (let c = 0; c < 8; c++) {
                    const p = this.board[r][c];
                    if (!p) continue;
                    const base = PIECE_VALUES[p.type] || 0;
                    const pstRow = p.color === 'w' ? r : (7 - r);
                    const positional = (PST[p.type] && PST[p.type][pstRow]) ? PST[p.type][pstRow][c] : 0;
                    if (p.color === 'w') total += (base + positional);
                    else total -= (base + positional);
                }
            }
            return total;
        }

        orderMoves(moves) {
            return moves.slice().sort((a, b) => {
                const scoreA = (a.captured ? (PIECE_VALUES[a.captured.type] * 10 - PIECE_VALUES[a.piece.type]) : 0) + (a.isPromotion ? 800 : 0) + (a.isCastle ? 60 : 0);
                const scoreB = (b.captured ? (PIECE_VALUES[b.captured.type] * 10 - PIECE_VALUES[b.piece.type]) : 0) + (b.isPromotion ? 800 : 0) + (b.isCastle ? 60 : 0);
                return scoreB - scoreA;
            });
        }

        minimax(depth, alpha, beta, maximizingWhite) {
            const legal = this.getAllLegalMoves(this.turn);
            if (legal.length === 0) {
                if (this.isInCheck(this.turn)) {
                    // 체크메이트: 빨리 이길수록 높은 점수
                    return maximizingWhite ? (-99999 - depth) : (99999 + depth);
                }
                return 0; // 스테일메이트
            }
            if (depth === 0) {
                return this.evaluateBoard();
            }

            const ordered = this.orderMoves(legal);

            if (maximizingWhite) {
                let maxEval = -Infinity;
                for (let i = 0; i < ordered.length; i++) {
                    this.makeMove(ordered[i], ordered[i].isPromotion ? 'q' : null, true);
                    const ev = this.minimax(depth - 1, alpha, beta, false);
                    this.undo();
                    if (ev > maxEval) maxEval = ev;
                    if (ev > alpha) alpha = ev;
                    if (beta <= alpha) break;
                }
                return maxEval;
            } else {
                let minEval = Infinity;
                for (let i = 0; i < ordered.length; i++) {
                    this.makeMove(ordered[i], ordered[i].isPromotion ? 'q' : null, true);
                    const ev = this.minimax(depth - 1, alpha, beta, true);
                    this.undo();
                    if (ev < minEval) minEval = ev;
                    if (ev < beta) beta = ev;
                    if (beta <= alpha) break;
                }
                return minEval;
            }
        }

        chooseBestMove(difficulty = 'normal') {
            const legal = this.getAllLegalMoves(this.turn);
            if (legal.length === 0) return null;
            if (legal.length === 1) return legal[0];

            const isWhite = this.turn === 'w';
            const depthMap = { easy: 1, normal: 2, hard: 3 };
            const noiseMap = { easy: 110, normal: 18, hard: 4 };
            const depth = depthMap[difficulty] || 2;
            const noise = noiseMap[difficulty] != null ? noiseMap[difficulty] : 18;

            const ordered = this.orderMoves(legal);
            const scored = [];

            for (let i = 0; i < ordered.length; i++) {
                const mv = ordered[i];
                this.makeMove(mv, mv.isPromotion ? 'q' : null, true);
                const val = this.minimax(depth - 1, -Infinity, Infinity, !isWhite);
                this.undo();
                const jitter = (Math.random() - 0.5) * 2 * noise;
                scored.push({
                    move: mv,
                    score: isWhite ? (val + jitter) : (-val + jitter)
                });
            }

            scored.sort((a, b) => b.score - a.score);

            // 순한맛(easy)에서는 가끔 상위 2~3번째 수를 선택해 초등학생 입문자가 재밌게 이길 수 있도록 배려
            if (difficulty === 'easy' && scored.length >= 3 && Math.random() < 0.32) {
                const pickIdx = Math.floor(Math.random() * Math.min(3, scored.length));
                return scored[pickIdx].move;
            }

            return scored[0].move;
        }
    }

    global.ChessEngine = ChessEngine;
    global.ChessMeta = {
        INITIAL_FEN,
        FILES,
        PIECE_VALUES,
        PIECE_SCORE_POINTS,
        PIECE_META,
        getPieceSvg,
        sqToCoord,
        coordToSq
    };
})(typeof window !== 'undefined' ? window : globalThis);
