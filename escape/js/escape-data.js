/**
 * 와우리말 영어 방탈출: Escape the Weekend Festival!
 * 6학년 영어 천재(함순애) 2022 개정 · 2학기 Lesson 7~12 (+ 1학기 Lesson 5 길 안내)
 * 모든 방탈출 단서, 정답표, 지도 좌표, 문화 소개, 습관표, 학급 앨범, 보너스 퍼즐 데이터 정의
 */
(function (global) {
    'use strict';

    const ANIMALS = [
        { id: 'lion',   name: 'lion',   kr: '사자',   img: 'assets/animal_lion.png',  rank: 1, ordinal: 'first' },
        { id: 'tiger',  name: 'tiger',  kr: '호랑이', img: 'assets/animal_tiger.png', rank: 2, ordinal: 'second' },
        { id: 'dog',    name: 'dog',    kr: '강아지', img: 'assets/animal_dog.png',   rank: 3, ordinal: 'third' },
        { id: 'cat',    name: 'cat',    kr: '고양이', img: 'assets/animal_cat.png',   rank: 4, ordinal: 'fourth' },
        { id: 'bear',   name: 'bear',   kr: '곰',     img: 'assets/animal_bear.png',  rank: 5, ordinal: 'fifth' },
        { id: 'pig',    name: 'pig',    kr: '돼지',   img: 'assets/animal_pig.png',   rank: 6, ordinal: 'sixth' }
    ];

    const RACE_REPORT = [
        { num: 1, text: 'The pig was slower than the bear.', isTrap: false },
        { num: 2, text: 'The tiger was faster than the dog, but the lion was faster than the tiger.', isTrap: false },
        { num: 3, text: 'The bear is heavier than the lion.', isTrap: true },
        { num: 4, text: 'The cat was slower than the dog.', isTrap: false },
        { num: 5, text: 'The pig is shorter than the cat.', isTrap: true },
        { num: 6, text: 'The bear was slower than the cat.', isTrap: false }
    ];

    const INVITATIONS = [
        {
            animal: 'cat',
            img: 'assets/animal_cat.png',
            lines: [
                'What are you going to do this weekend?',
                'Can you come to the cooking class party?',
                'We will make pizza.',
                "It's on Saturday at 4."
            ],
            event: 'The cooking class party',
            day: 'Saturday',
            time: '4:00',
            place: 'Cooking School'
        },
        {
            animal: 'pig',
            img: 'assets/animal_pig.png',
            lines: [
                'What are you going to do this weekend?',
                'Can you come to the movie festival?',
                'We will watch fun movies.',
                "It's on Sunday at 6."
            ],
            event: 'The movie festival',
            day: 'Sunday',
            time: '6:00',
            place: 'Cinema'
        },
        {
            animal: 'tiger',
            img: 'assets/animal_tiger.png',
            lines: [
                'What are you going to do this weekend?',
                'Can you come to the taekwondo show?',
                'We will break boards.',
                "It's on Sunday at 3."
            ],
            event: 'The taekwondo show',
            day: 'Sunday',
            time: '3:00',
            place: 'Sports Park'
        },
        {
            animal: 'bear',
            img: 'assets/animal_bear.png',
            lines: [
                'What are you going to do this weekend?',
                'Can you come to the laser show?',
                'We will see beautiful lights.',
                "It's on Saturday at 7."
            ],
            event: 'The laser show',
            day: 'Saturday',
            time: '7:00',
            place: 'Lake Park'
        },
        {
            animal: 'lion',
            img: 'assets/animal_lion.png',
            lines: [
                'What are you going to do this weekend?',
                'Can you come to the book festival?',
                'We will read many books.',
                "It's on Saturday at 2."
            ],
            event: 'The book festival',
            day: 'Saturday',
            time: '2:00',
            place: 'Library'
        },
        {
            animal: 'dog',
            img: 'assets/animal_dog.png',
            lines: [
                'What are you going to do this weekend?',
                'Can you come to my birthday party?',
                'We will eat a big cake.',
                "It's on Sunday at 5."
            ],
            event: "Dog's birthday party",
            day: 'Sunday',
            time: '5:00',
            place: 'Restaurant'
        }
    ];

    const FESTIVAL_GUIDE = [
        { id: 1,  event: 'The laser show',          day: 'Saturday', time: '7:00',  place: 'Lake Park',      isTrap: false },
        { id: 2,  event: 'The book festival',       day: 'Saturday', time: '2:00',  place: 'Library',        isTrap: false },
        { id: 3,  event: 'The movie festival',      day: 'Saturday', time: '6:00',  place: 'Restroom',       isTrap: true },
        { id: 4,  event: "Dog's birthday party",    day: 'Sunday',   time: '5:00',  place: 'Restaurant',     isTrap: false },
        { id: 5,  event: 'The taekwondo show',      day: 'Saturday', time: '3:00',  place: 'Hotel',          isTrap: true },
        { id: 6,  event: 'The book festival',       day: 'Sunday',   time: '11:00', place: 'School',         isTrap: true },
        { id: 7,  event: 'The laser show',          day: 'Sunday',   time: '7:00',  place: 'Bus Stop',       isTrap: true },
        { id: 8,  event: 'The cooking class party', day: 'Saturday', time: '4:00',  place: 'Cooking School', isTrap: false },
        { id: 9,  event: "Dog's birthday party",    day: 'Saturday', time: '1:00',  place: 'Bank',           isTrap: true },
        { id: 10, event: 'The movie festival',      day: 'Sunday',   time: '6:00',  place: 'Cinema',         isTrap: false },
        { id: 11, event: 'The cooking class party', day: 'Sunday',   time: '10:00', place: 'Hospital',       isTrap: true },
        { id: 12, event: 'The taekwondo show',      day: 'Sunday',   time: '3:00',  place: 'Sports Park',    isTrap: false }
    ];

    // Town Map: 4 rows (r: 0..3) x 6 cols (c: 0..5)
    // START arrow at intersection (x=3, y=0) facing South (dy=+1)
    const TOWN_MAP_GRID = [
        [
            { label: 'School',         icon: '🏫', isBuilding: true },
            { label: 'Bank',           icon: '🏦', isBuilding: true },
            { label: 'Restroom',       icon: '🚻', isBuilding: true },
            { label: '',               icon: '',   isBuilding: false },
            { label: '',               icon: '🌳', isBuilding: false },
            { label: 'Cooking School', icon: '🍳', isBuilding: true }
        ],
        [
            { label: 'Pink tree',      icon: '🌸', isBuilding: true, isExample: true },
            { label: 'Library',        icon: '📚', isBuilding: true },
            { label: '',               icon: '🌳', isBuilding: false },
            { label: '',               icon: '🌳', isBuilding: false },
            { label: 'Cinema',         icon: '🎬', isBuilding: true },
            { label: '',               icon: '🌳', isBuilding: false }
        ],
        [
            { label: 'Restaurant',     icon: '🍽️', isBuilding: true },
            { label: '',               icon: '🌳', isBuilding: false },
            { label: '',               icon: '🌳', isBuilding: false },
            { label: 'Hospital',       icon: '🏥', isBuilding: true },
            { label: '',               icon: '🌳', isBuilding: false },
            { label: 'Bus Stop',       icon: '🚏', isBuilding: true }
        ],
        [
            { label: '',               icon: '🌳', isBuilding: false },
            { label: '',               icon: '🌳', isBuilding: false },
            { label: 'Lake Park',      icon: '🏞️', isBuilding: true },
            { label: '',               icon: '🌳', isBuilding: false },
            { label: 'Sports Park',    icon: '🏟️', isBuilding: true },
            { label: 'Hotel',          icon: '🏨', isBuilding: true }
        ]
    ];

    // 12 Direction Cipher sentences (exact order from 4._길찾기_암호.hwpx)
    const DIRECTION_CIPHERS = [
        {
            id: 1,
            text: "Go straight one block and turn left. Go straight one block and turn right. Go straight one block and turn left. Go straight two blocks. It's on your right.",
            item: 'matryoshkas',
            code: 'S1LS1RS1LS2+R',
            isTrap: true
        },
        {
            id: 2,
            text: "Go straight one block and turn right. Go straight one block and turn right. Go straight one block. It's on your left.",
            item: 'sombreros',
            code: 'S1RS1RS1+L',
            isTrap: true
        },
        {
            id: 3,
            text: "Go straight one block and turn left. Go straight two blocks and turn left. Go straight one block and turn right. Go straight one block. It's on your right.",
            item: 'non la',
            code: 'S1LS2LS1RS1+R',
            place: 'Cooking School',
            isTrap: false
        },
        {
            id: 4,
            text: "Go straight two blocks and turn left. Go straight one block and turn right. Go straight one block and turn left. Go straight two blocks. It's on your right.",
            item: 'croissants',
            code: 'S2LS1RS1LS2+R',
            isTrap: true
        },
        {
            id: 5,
            text: "Go straight one block and turn right. Go straight one block and turn left. Go straight one block and turn right. Go straight one block. It's on your right.",
            item: 'saris',
            code: 'S1RS1LS1RS1+R',
            place: 'Library',
            isTrap: false
        },
        {
            id: 6,
            text: "Go straight one block and turn right. Go straight two blocks and turn right. Go straight one block. It's on your left.",
            item: 'kilts',
            code: 'S1RS2RS1+L',
            isTrap: true
        },
        {
            id: 7,
            text: "Go straight two blocks and turn left. Go straight one block and turn right. Go straight one block and turn left. Go straight one block. It's on your right.",
            item: 'boomerangs',
            code: 'S2LS1RS1LS1+R',
            place: 'Sports Park',
            isTrap: false
        },
        {
            id: 8,
            text: "Go straight one block and turn right. Go straight two blocks and turn left. Go straight one block and turn right. Go straight one block. It's on your left.",
            item: 'yakgwa',
            code: 'S1RS2LS1RS1+L',
            place: 'Restaurant',
            isTrap: false
        },
        {
            id: 9,
            text: "Go straight one block and turn right. Go straight one block and turn left. Go straight two blocks and turn left. Go straight one block. It's on your right.",
            item: 'djembes',
            code: 'S1RS1LS2LS1+R',
            place: 'Lake Park',
            isTrap: false
        },
        {
            id: 10,
            text: "Go straight one block and turn left. Go straight one block and turn right. Go straight one block and turn left. Go straight one block. It's on your left.",
            item: 'Tuho',
            code: 'S1LS1RS1LS1+L',
            place: 'Cinema',
            isTrap: false
        },
        {
            id: 11,
            text: "Go straight one block and turn left. Go straight two blocks and turn left. Go straight one block and turn left. Go straight three blocks. It's on your left.",
            item: 'maracas',
            code: 'S1LS2LS1LS3+L',
            isTrap: true
        },
        {
            id: 12,
            text: "Go straight two blocks and turn left. Go straight one block and turn right. Go straight one block. It's on your right.",
            item: 'kimonos',
            code: 'S2LS1RS1+R',
            isTrap: true
        }
    ];

    const CULTURE_CARDS = [
        {
            id: 'minjun',
            name: 'Minjun',
            country: 'Korea',
            flag: '🇰🇷',
            img: 'assets/friend_minjun.png',
            intro: "Hi! I'm Minjun. I'm from Korea. Do you know anything about this?",
            itemDesc: "It's a Korean game. You throw arrows into a tall jar.",
            habitRiddle: 'Guess my good habit: I do it after meals with a toothbrush and toothpaste.',
            closing: 'How often do I do it? Check our Healthy Habit Chart!',
            answerItem: 'Tuho',
            answerHabit: 'brush my teeth'
        },
        {
            id: 'kofi',
            name: 'Kofi',
            country: 'Ghana',
            flag: '🇬🇭',
            img: 'assets/friend_kofi.png',
            intro: "Hi! I'm Kofi. I'm from Ghana. Do you know anything about these?",
            itemDesc: "They're African drums. You play them with your hands, not with sticks.",
            habitRiddle: "Guess my good habit: When I'm thirsty, I don't drink soda or juice. I have a big glass of something clear.",
            closing: 'How often do I do it? Check our Healthy Habit Chart!',
            answerItem: 'djembes',
            answerHabit: 'drink water'
        },
        {
            id: 'priya',
            name: 'Priya',
            country: 'India',
            flag: '🇮🇳',
            img: 'assets/friend_priya.png',
            intro: "Hi! I'm Priya. I'm from India. Do you know anything about these?",
            itemDesc: "They're Indian dresses. They are long and colorful. Women wrap them around the body.",
            habitRiddle: 'Guess my good habit: I use soap and water before every meal.',
            closing: 'How often do I do it? Check our Healthy Habit Chart!',
            answerItem: 'saris',
            answerHabit: 'wash my hands'
        },
        {
            id: 'linh',
            name: 'Linh',
            country: 'Vietnam',
            flag: '🇻🇳',
            img: 'assets/friend_linh.png',
            intro: "Hi! I'm Linh. I'm from Vietnam. Do you know anything about this?",
            itemDesc: "It's a Vietnamese hat. It looks like a cone. It keeps the sun and rain off.",
            habitRiddle: 'Guess my good habit: I go there to borrow books. It is a big, quiet place.',
            closing: 'How often do I do it? Check our Healthy Habit Chart!',
            answerItem: 'non la',
            answerHabit: 'go to the library'
        },
        {
            id: 'liam',
            name: 'Liam',
            country: 'Australia',
            flag: '🇦🇺',
            img: 'assets/friend_liam.png',
            intro: "Hi! I'm Liam. I'm from Australia. Do you know anything about these?",
            itemDesc: "They're Australian toys. When you throw them, they come back to you!",
            habitRiddle: 'Guess my good habit: I run and jump every morning to make my body strong.',
            closing: 'How often do I do it? Check our Healthy Habit Chart!',
            answerItem: 'boomerangs',
            answerHabit: 'exercise'
        },
        {
            id: 'jiwoo',
            name: 'Jiwoo',
            country: 'Korea',
            flag: '🇰🇷',
            img: 'assets/friend_jiwoo.png',
            intro: "Hi! I'm Jiwoo. I'm from Korea. Do you know anything about this?",
            itemDesc: "It's a Korean cookie. It is sweet and made with honey.",
            habitRiddle: "Guess my good habit: Carrots, cucumbers and spinach are on my plate. I don't leave them!",
            closing: 'How often do I do it? Check our Healthy Habit Chart!',
            answerItem: 'yakgwa',
            answerHabit: 'eat vegetables'
        }
    ];

    const HABIT_DAYS = ['MON', 'TUE', 'WED', 'THU', 'FRI', 'SAT', 'SUN'];
    const HABIT_CHART = [
        // Row 1
        ['drink water', 'draw pictures', 'draw pictures', 'exercise', 'listen to music', 'go to the library', 'take a walk'],
        // Row 2
        ['exercise', 'exercise', 'read books', 'watch TV', 'wash my hands', 'drink water', 'go to the library'],
        // Row 3
        ['ride a bike', 'go to the library', 'ride a bike', 'wash my hands', 'take a walk', 'eat vegetables', 'watch TV'],
        // Row 4
        ['eat vegetables', 'read books', 'play games', 'drink water', 'play games', 'wash my hands', 'exercise'],
        // Row 5
        ['brush my teeth', 'ride a bike', 'brush my teeth', 'go to the library', 'listen to music', 'read books', 'play games']
    ];

    const HABIT_CODE_EXAMPLES = [
        { habit: 'read books',  freq: 'three times a week', code: 40 },
        { habit: 'play games',  freq: 'three times a week', code: 80 },
        { habit: 'ride a bike', freq: 'three times a week', code: 45 }
    ];

    const CLASS_ALBUM = [
        { no: 1,  name: 'Olivia',  sentence: 'I took pictures.' },
        { no: 2,  name: 'Tom',     sentence: 'I painted the wall.' },
        { no: 3,  name: 'Minji',   sentence: 'I won the quiz.' },
        { no: 4,  name: 'Leo',     sentence: 'I cleaned the street.' },
        { no: 5,  name: 'Chloe',   sentence: 'I wrote a book.' },
        { no: 6,  name: 'Siwoo',   sentence: 'I wrote a book.' },
        { no: 7,  name: 'Ethan',   sentence: 'I took pictures.' },
        { no: 8,  name: 'Amy',     sentence: 'I won the quiz.' },
        { no: 9,  name: 'Daniel',  sentence: 'I won the quiz.' },
        { no: 10, name: 'Rachel',  sentence: 'I won the quiz.' },
        { no: 11, name: 'Jiho',    sentence: 'I wrote a book.' },
        { no: 12, name: 'Emma',    sentence: 'I made a class album.' },
        { no: 13, name: 'Noah',    sentence: 'I painted the wall.' },
        { no: 14, name: 'Hana',    sentence: 'I won the quiz.' },
        { no: 15, name: 'Dohyun',  sentence: 'I took pictures.' },
        { no: 16, name: 'Paul',    sentence: 'I made a class album.' },
        { no: 17, name: 'Yujin',   sentence: 'I made a class album.' },
        { no: 18, name: 'Grace',   sentence: 'I painted the wall.' },
        { no: 19, name: 'Seoyeon', sentence: 'I painted the wall.' },
        { no: 20, name: 'Ryan',    sentence: 'I took pictures.' },
        { no: 21, name: 'Lucy',    sentence: 'I won the quiz.' },
        { no: 22, name: 'Mia',     sentence: 'I painted the wall.' },
        { no: 23, name: 'Yuna',    sentence: 'I took pictures.' },
        { no: 24, name: 'Chris',   sentence: 'I won the quiz.' },
        { no: 25, name: 'Sora',    sentence: 'I cleaned the street.' },
        { no: 26, name: 'Jake',    sentence: 'I painted the wall.' },
        { no: 27, name: 'Ben',     sentence: 'I painted the wall.' },
        { no: 28, name: 'Kevin',   sentence: 'I took pictures.' },
        { no: 29, name: 'Junho',   sentence: 'I took pictures.' },
        { no: 30, name: 'Ella',    sentence: 'I painted the wall.' }
    ];

    // 6 Mystery Cards (A~F) — exact answers from 0-1._교사용_안내_정답_2.hwpx
    const MYSTERY_CARDS = [
        {
            card: 'A',
            ordinal: 'third',
            prompt: 'My animal friend finished third in the race.',
            animal: 'dog',
            eventWhen: 'my birthday party · Sunday 5:00',
            place: 'Restaurant',
            routeCode: 'S1RS2LS1RS1+L',
            item: 'yakgwa',
            friend: 'Jiwoo (Korea)',
            habit: 'eat vegetables',
            habitCalc: '3 × 4',
            number: 12,
            name: 'Emma',
            letter: 'E',
            albumSentence: 'I made a class album.'
        },
        {
            card: 'B',
            ordinal: 'sixth',
            prompt: 'My animal friend finished sixth in the race.',
            animal: 'pig',
            eventWhen: 'the movie festival · Sunday 6:00',
            place: 'Cinema',
            routeCode: 'S1LS1RS1LS1+L',
            item: 'Tuho',
            friend: 'Minjun (Korea)',
            habit: 'brush my teeth',
            habitCalc: '5 × 5',
            number: 25,
            name: 'Sora',
            letter: 'S',
            albumSentence: 'I cleaned the street.'
        },
        {
            card: 'C',
            ordinal: 'first',
            prompt: 'My animal friend finished first in the race.',
            animal: 'lion',
            eventWhen: 'the book festival · Saturday 2:00',
            place: 'Library',
            routeCode: 'S1RS1LS1RS1+R',
            item: 'saris',
            friend: 'Priya (India)',
            habit: 'wash my hands',
            habitCalc: '2 × 3 × 4',
            number: 24,
            name: 'Chris',
            letter: 'C',
            albumSentence: 'I won the quiz.'
        },
        {
            card: 'D',
            ordinal: 'fifth',
            prompt: 'My animal friend finished fifth in the race.',
            animal: 'bear',
            eventWhen: 'the laser show · Saturday 7:00',
            place: 'Lake Park',
            routeCode: 'S1RS1LS2LS1+R',
            item: 'djembes',
            friend: 'Kofi (Ghana)',
            habit: 'drink water',
            habitCalc: '1 × 2 × 4',
            number: 8,
            name: 'Amy',
            letter: 'A',
            albumSentence: 'I won the quiz.'
        },
        {
            card: 'E',
            ordinal: 'second',
            prompt: 'My animal friend finished second in the race.',
            animal: 'tiger',
            eventWhen: 'the taekwondo show · Sunday 3:00',
            place: 'Sports Park',
            routeCode: 'S2LS1RS1LS1+R',
            item: 'boomerangs',
            friend: 'Liam (Australia)',
            habit: 'exercise',
            habitCalc: '1 × 2 × 2 × 4',
            number: 16,
            name: 'Paul',
            letter: 'P',
            albumSentence: 'I made a class album.'
        },
        {
            card: 'F',
            ordinal: 'fourth',
            prompt: 'My animal friend finished fourth in the race.',
            animal: 'cat',
            eventWhen: 'the cooking class party · Saturday 4:00',
            place: 'Cooking School',
            routeCode: 'S1LS2LS1RS1+R',
            item: 'non la',
            friend: 'Linh (Vietnam)',
            habit: 'go to the library',
            habitCalc: '1 × 2 × 3 × 5',
            number: 30,
            name: 'Ella',
            letter: 'E',
            albumSentence: 'I painted the wall.'
        }
    ];

    const FINAL_CODE = 'ESCAPE';

    // 4 Official Teacher Hints (from 0-1._교사용_안내_정답_2.hwpx)
    const OFFICIAL_HINTS = [
        {
            id: 'hint_race',
            step: '1단계 · 경주 기록 (Race Report)',
            icon: '🏁',
            title: '함정 문장 거르기 힌트',
            text: "'키·무게(heavier, shorter)'를 비교하는 문장은 달리기 경주 순위와 상관없는 함정이에요! faster / slower 문장 4개만 연결해 보세요."
        },
        {
            id: 'hint_invite',
            step: '2단계 · 초대장과 축제 안내문',
            icon: '✉️',
            title: '진짜 장소 찾기 힌트',
            text: "같은 행사가 토요일·일요일 두 번 열려요! 행사 이름만 보지 말고, 초대장에 적힌 '요일과 시간'이 모두 일치하는 줄을 찾으세요."
        },
        {
            id: 'hint_map',
            step: '3단계 · 마을 지도와 길 안내',
            icon: '🗺️',
            title: '좌·우 방향 판별 힌트',
            text: "START 화살표에서 아래쪽(남쪽)을 보고 출발해요! 마지막 문장의 'It's on your left/right.'는 내가 걸어온 방향 기준으로 마지막 블록의 왼쪽/오른쪽을 뜻해요."
        },
        {
            id: 'hint_habit',
            step: '5단계 · 습관표 비밀 숫자 규칙',
            icon: '📅',
            title: '숫자 암호 규칙 발견 힌트',
            text: "예시 3개(read books=40, play games=80, ride a bike=45)는 횟수(three times a week)가 모두 같은데 숫자가 달라요! 그 습관이 들어 있는 칸의 '가로 줄 번호(1~5)'를 모두 곱해 보세요!"
        }
    ];

    // 12 Bonus Puzzles (Set 1 & Set 2 from 8._보너스_퍼즐.pptx)
    const BONUS_PUZZLES = [
        // Set 1
        {
            id: 'b1_1',
            set: 1,
            num: 1,
            lesson: 'L8',
            title: "What's this word?",
            type: 'image_clipped',
            img: 'assets/bonus_taller.png',
            prompt: '글자의 아랫부분이 가려져 있어요! 어떤 영어 단어일까요?',
            answers: ['taller'],
            displayAnswer: 'TALLER',
            explanation: '가려진 아래쪽을 이어 보면 L8 비교급 단어 TALLER가 됩니다!'
        },
        {
            id: 'b1_2',
            set: 1,
            num: 2,
            lesson: 'L10',
            title: '빈도 표현 암호 계산',
            type: 'text',
            lines: [
                'twice a week = A',
                'once a day = B',
                'five times a day = C',
                'A × C + B = ?'
            ],
            answers: ['11'],
            displayAnswer: '11',
            explanation: 'twice(2) × five times(5) + once(1) = 2 × 5 + 1 = 11'
        },
        {
            id: 'b1_3',
            set: 1,
            num: 3,
            lesson: 'L8',
            title: '비교급 규칙 완성하기',
            type: 'text',
            lines: [
                'big - bigger',
                'tall - taller',
                'fast - faster',
                'heavy - ?'
            ],
            answers: ['heavier'],
            displayAnswer: 'heavier',
            explanation: '자음 + y로 끝나는 형용사는 y를 i로 바꾸고 -er을 붙여 heavier가 됩니다!'
        },
        {
            id: 'b1_4',
            set: 1,
            num: 4,
            lesson: 'L12',
            title: '알파벳 숫자 암호 해독',
            type: 'text',
            lines: [
                'A=1, B=2, C=3 ... Z=26',
                'I  ( 23 - 15 - 14 )  the quiz!',
                "What's the word?"
            ],
            answers: ['won'],
            displayAnswer: 'WON',
            explanation: '23=W, 15=O, 14=N → I won the quiz!'
        },
        {
            id: 'b1_5',
            set: 1,
            num: 5,
            lesson: 'L10',
            title: '그림 합치기 표현',
            type: 'soap_hands',
            imgs: ['assets/bonus_soap.png', 'assets/bonus_hands.png'],
            prompt: 'wash my ____',
            answers: ['hands'],
            displayAnswer: 'hands',
            explanation: '비누 + 손 → wash my hands (손을 씻다)'
        },
        {
            id: 'b1_6',
            set: 1,
            num: 6,
            lesson: 'L12',
            title: 'Find the Alphabet!',
            type: 'sequences',
            sequences: [
                ['S', 'U', '?', 'Y'],
                ['C', 'F', '?', 'L', 'O'],
                ['E', 'H', 'K', '?', 'Q']
            ],
            prompt: '세 줄의 ?에 들어갈 알파벳을 차례대로 이어 쓰면?',
            answers: ['win'],
            displayAnswer: 'WIN',
            explanation: '첫 줄(+2): W, 둘째 줄(+3): I, 셋째 줄(+3): N → WIN!'
        },
        // Set 2
        {
            id: 'b2_1',
            set: 2,
            num: 1,
            lesson: 'L7·L9',
            title: '요일 추리 수수께끼',
            type: 'text',
            lines: [
                'Today is Friday.',
                'What day comes after',
                'the day before yesterday?'
            ],
            answers: ['thursday'],
            displayAnswer: 'Thursday',
            explanation: '금요일의 그저께(the day before yesterday)는 수요일(Wednesday), 그 다음 날은 목요일(Thursday)!'
        },
        {
            id: 'b2_2',
            set: 2,
            num: 2,
            lesson: 'L11',
            title: '숨은 단어 찾기',
            type: 'strike_letters',
            prompt: 'TIGERS의 6글자를 지워서 한 단어를 만들어 보세요! (글자를 눌러 지워 볼 수 있어요)',
            letters: ['T', 'C', 'I', 'O', 'G', 'O', 'E', 'K', 'R', 'I', 'E', 'S'],
            answers: ['cookie'],
            displayAnswer: 'COOKIE',
            explanation: 'T, I, G, E, R, S를 지우면 C-O-O-K-I-E (COOKIE)가 남습니다!'
        },
        {
            id: 'b2_3',
            set: 2,
            num: 3,
            lesson: '어휘',
            title: '알파벳 뺄셈·덧셈',
            type: 'text',
            lines: ['FALL − F + B = ?'],
            answers: ['ball'],
            displayAnswer: 'BALL',
            explanation: 'FALL에서 F를 빼고 B를 넣으면 BALL!'
        },
        {
            id: 'b2_4',
            set: 2,
            num: 4,
            lesson: 'L8',
            title: '두 번째로 큰 동물은?',
            type: 'text',
            lines: [
                'The cow is bigger than the pig.',
                'The elephant is bigger than the cow.',
                'The pig is bigger than the cat.',
                'Who is the second biggest?'
            ],
            answers: ['cow', 'the cow'],
            displayAnswer: 'cow',
            explanation: '크기 순서: elephant > cow > pig > cat → 두 번째로 큰 동물은 cow!'
        },
        {
            id: 'b2_5',
            set: 2,
            num: 5,
            lesson: 'L10',
            title: '공통 알파벳 찾기',
            type: 'text',
            lines: [
                'WEEK    TWICE    WATER',
                '세 단어에 모두 있지만',
                'TIMES에는 없는 알파벳은?'
            ],
            answers: ['w'],
            displayAnswer: 'W',
            explanation: 'WEEK, TWICE, WATER에 공통으로 있고 TIMES에 없는 알파벳은 W!'
        },
        {
            id: 'b2_6',
            set: 2,
            num: 6,
            lesson: 'L10',
            title: '대각선 숨은 단어',
            type: 'grid5',
            grid: [
                ['T', 'Q', 'B', 'R', 'A'],
                ['M', 'W', 'Z', 'P', 'L'],
                ['S', 'K', 'I', 'U', 'D'],
                ['H', 'N', 'O', 'C', 'Y'],
                ['F', 'J', 'G', 'V', 'E']
            ],
            prompt: '↘ 왼쪽 위에서 오른쪽 아래 대각선으로 읽어 보세요!',
            answers: ['twice'],
            displayAnswer: 'TWICE',
            explanation: '대각선 글자를 읽으면 T - W - I - C - E (TWICE)!'
        }
    ];

    const DROPDOWN_OPTIONS = {
        animals: ['lion', 'tiger', 'dog', 'cat', 'bear', 'pig'],
        places: [
            'Lake Park', 'Library', 'Restaurant', 'Cooking School', 'Cinema', 'Sports Park',
            'School', 'Bank', 'Restroom', 'Hospital', 'Bus Stop', 'Hotel'
        ],
        items: [
            'yakgwa', 'Tuho', 'saris', 'djembes', 'boomerangs', 'non la',
            'matryoshkas', 'sombreros', 'croissants', 'kilts', 'maracas', 'kimonos'
        ],
        friends: [
            'Jiwoo (Korea)', 'Minjun (Korea)', 'Priya (India)',
            'Kofi (Ghana)', 'Liam (Australia)', 'Linh (Vietnam)'
        ],
        habits: [
            'eat vegetables', 'brush my teeth', 'wash my hands',
            'drink water', 'exercise', 'go to the library',
            'read books', 'play games', 'ride a bike',
            'draw pictures', 'listen to music', 'take a walk', 'watch TV'
        ]
    };

    global.EscapeData = {
        ANIMALS,
        RACE_REPORT,
        INVITATIONS,
        FESTIVAL_GUIDE,
        TOWN_MAP_GRID,
        DIRECTION_CIPHERS,
        CULTURE_CARDS,
        HABIT_DAYS,
        HABIT_CHART,
        HABIT_CODE_EXAMPLES,
        CLASS_ALBUM,
        MYSTERY_CARDS,
        FINAL_CODE,
        OFFICIAL_HINTS,
        BONUS_PUZZLES,
        DROPDOWN_OPTIONS
    };
})(typeof window !== 'undefined' ? window : globalThis);
