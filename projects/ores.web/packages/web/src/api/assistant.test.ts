/** -*- mode: typescript-ts-mode; tab-width: 4; indent-tabs-mode: nil -*-
 *
 * Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU General Public License as published by the Free Software
 * Foundation; either version 3 of the License, or (at your option) any later
 * version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
 * details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 *
 */

import { describe, expect, it } from 'vitest';
import {
    askAssistant,
    AssistantRefusal,
    createFrameReader,
    type AssistantEvent,
} from './assistant.js';

function streamOf(pieces: readonly string[], status = 200): typeof fetch {
    return () =>
        Promise.resolve(
            new Response(
                new ReadableStream<Uint8Array>({
                    start(controller) {
                        for (const piece of pieces) {
                            controller.enqueue(new TextEncoder().encode(piece));
                        }
                        controller.close();
                    },
                }),
                { status },
            ),
        );
}

async function eventsOf(fetchImpl: typeof fetch): Promise<AssistantEvent[]> {
    const events: AssistantEvent[] = [];
    for await (const event of askAssistant('c-1', 'q', new AbortController().signal, fetchImpl)) {
        events.push(event);
    }
    return events;
}

const DONE =
    '{"cited":[1],"dropped":[],"answered":true,"truncated":false,"finishReason":"stop",' +
    '"firstTokenMs":900,"totalMs":4000,"promptTokens":700,"generatedTokens":120,' +
    '"tokensPerSecond":23.5,"contextTokens":524288,"historyTurns":0,"droppedTurns":0}';

describe('the frames of a stream', () => {
    it('gives a frame once, however the stream cuts it', () => {
        const read = createFrameReader();
        expect(read('event: token\nda')).toEqual([]);
        expect(read('ta: {"text":"a"}\n')).toEqual([]);
        expect(read('\n')).toEqual([{ event: 'token', data: '{"text":"a"}' }]);
    });

    it('reads the lines a server ends with a carriage return', () => {
        const read = createFrameReader();
        expect(read('event: token\r\ndata: 1\r')).toEqual([]);
        expect(read('\n\r\n')).toEqual([{ event: 'token', data: '1' }]);
    });

    it('gives nothing for the comment that keeps the stream open', () => {
        expect(createFrameReader()(': waiting\n\n')).toEqual([]);
    });
});

describe('one answer', () => {
    it('yields the events in the order the server sent them', async () => {
        const events = await eventsOf(
            streamOf([
                'event: passages\ndata: {"queries":["roles"],"retrievalMs":2,"passages":[' +
                    '{"number":1,"tool":"list_roles","area":"access","entity":"roles",' +
                    '"summary":"Lists roles.","writes":false}]}\n\n: waiting\n\n',
                'event: thought\ndata: {"text":"hm"}\n\nevent: token\ndata: {"text":"Use "}\n\n',
                `event: token\ndata: {"text":"[1]."}\n\nevent: done\ndata: ${DONE}\n\n`,
            ]),
        );
        expect(events.map((e) => e.event)).toEqual([
            'passages',
            'thought',
            'token',
            'token',
            'done',
        ]);
        expect(events[0]).toMatchObject({ data: { passages: [{ tool: 'list_roles' }] } });
        expect(events[4]).toMatchObject({ data: { cited: [1], contextTokens: 524288 } });
    });

    it('skips an event of a name this page does not know', async () => {
        const events = await eventsOf(
            streamOf(['event: later\ndata: {}\n\nevent: token\ndata: {"text":"a"}\n\n']),
        );
        expect(events).toEqual([{ event: 'token', data: { text: 'a' } }]);
    });

    it('throws the words of a refusal before any event', async () => {
        const refused: typeof fetch = () =>
            Promise.resolve(
                new Response(
                    '{"code":"busy","message":"The assistant is still answering your last question."}',
                    { status: 429 },
                ),
            );
        const failure = await eventsOf(refused).catch((error: unknown) => error);
        expect(failure).toBeInstanceOf(AssistantRefusal);
        expect(failure).toMatchObject({
            status: 429,
            kind: 'stated',
            message: 'The assistant is still answering your last question.',
        });
    });

    it('says a refusal gave no reason when its body states none', async () => {
        const failure = await eventsOf(streamOf(['<html>'], 502)).catch((error: unknown) => error);
        expect(failure).toMatchObject({ status: 502, kind: 'unstated' });
    });

    it('closes the stream of a reader that leaves before the end', async () => {
        let cancelled = false;
        const fetchImpl: typeof fetch = () =>
            Promise.resolve(
                new Response(
                    new ReadableStream<Uint8Array>({
                        start(controller) {
                            controller.enqueue(
                                new TextEncoder().encode('event: token\ndata: {"text":"a"}\n\n'),
                            );
                        },
                        cancel() {
                            cancelled = true;
                        },
                    }),
                ),
            );
        for await (const event of askAssistant(
            'c-1',
            'q',
            new AbortController().signal,
            fetchImpl,
        )) {
            expect(event.event).toBe('token');
            break;
        }
        expect(cancelled).toBe(true);
    });

    it('refuses an event whose data is not the shape its name states', async () => {
        await expect(
            eventsOf(streamOf(['event: token\ndata: {"words":"a"}\n\n'])),
        ).rejects.toMatchObject({ kind: 'unreadable' });
    });

    it('sends the question as the body of a post this client marks as its own', async () => {
        let sent: RequestInit | undefined;
        let path: unknown;
        const fetchImpl: typeof fetch = (_path, init) => {
            sent = init;
            path = _path;
            return streamOf([])(_path, init);
        };
        for await (const _ of askAssistant(
            'a/b',
            'what?',
            new AbortController().signal,
            fetchImpl,
        )) {
            void _;
        }
        expect(path).toBe('/api/assistant/conversations/a%2Fb/answer');
        expect(sent?.method).toBe('POST');
        expect(sent?.body).toBe('{"question":"what?"}');
        expect(new Headers(sent?.headers).get('x-ores-request')).toBe('1');
    });
});
