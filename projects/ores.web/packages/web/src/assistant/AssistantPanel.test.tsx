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

import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { describe, expect, it } from 'vitest';
import type { ReactNode } from 'react';
import { renderToStaticMarkup } from 'react-dom/server';
import type { AssistantStatus, DoneEvent, PassagesEvent } from '../api/assistant.js';
import { TranslationProvider } from '../i18n/Provider.js';
import {
    ASSISTANT_STATUS_KEY,
    AssistantPanel,
    ContextLine,
    HealthDetail,
    TurnView,
} from './AssistantPanel.js';
import {
    AssistantConversation,
    contextUsageOf,
    NOBODY,
    type ConversationView,
    type Turn,
} from './conversation.js';

const retrieval: PassagesEvent = {
    queries: ['roles'],
    retrievalMs: 2,
    passages: [
        {
            number: 1,
            tool: 'list_roles',
            area: 'access',
            entity: 'roles',
            summary: 'Lists the roles of the tenant.',
            writes: false,
        },
        {
            number: 2,
            tool: 'assign_role',
            area: 'access',
            entity: 'account_roles',
            summary: 'Gives an account a role.',
            writes: true,
        },
    ],
};

const done: DoneEvent = {
    cited: [1],
    dropped: [7],
    answered: true,
    truncated: false,
    finishReason: 'stop',
    firstTokenMs: 900,
    totalMs: 4000,
    promptTokens: 700,
    generatedTokens: 120,
    tokensPerSecond: 23.5,
    contextTokens: 524288,
    historyTurns: 1,
    droppedTurns: 2,
};

const answered: Turn = {
    id: 1,
    question: 'Which roles are there?',
    asked: 0,
    retrieval,
    text: 'Call `list_roles` [1]. Not [7].',
    thought: 'The person asks about roles.',
    held: false,
    end: { kind: 'done', done },
};

/* A panel that is only drawn asks nothing. */
const quiet = new AssistantConversation({
    async *ask() {},
    create: () => Promise.resolve('c-1'),
    list: () => Promise.resolve([]),
    read: () => Promise.reject(new Error('No such conversation.')),
    remove: () => Promise.resolve(),
});

const at = '2026-12-08T10:05:00.000Z';

const empty: ConversationView = { ...NOBODY, owner: 'ana', open: true };

function markup(node: ReactNode, status?: AssistantStatus): string {
    const client = new QueryClient();
    if (status !== undefined) {
        client.setQueryData(ASSISTANT_STATUS_KEY, status);
    }
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>{node}</TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('a turn of the assistant', () => {
    it('names each cited operation with its area and entity', () => {
        const html = markup(<TurnView turn={answered} />);
        const source = /<li[^>]*data-testid="assistant-source".*?<\/li>/s.exec(html)?.[0] ?? '';
        expect(source).toContain('list_roles');
        expect(source).toContain('access › roles');
        expect(source).toContain('Lists the roles of the tenant.');
        expect(html.match(/data-testid="assistant-source"/g)).toHaveLength(1);
    });

    it('strikes a citation of an operation the model was never given', () => {
        const html = markup(<TurnView turn={answered} />);
        expect(html).toMatch(/<s[^>]*data-state="dropped"[^>]*>7<\/s>/);
        expect(html).toMatch(/<span[^>]*data-state="given"[^>]*>1<\/span>/);
    });

    it('folds the thinking into one closed element once the answer started', () => {
        const html = markup(<TurnView turn={answered} />);
        const thinking = /<details[^>]*data-testid="assistant-thinking".*?<\/details>/s.exec(html);
        expect(thinking?.[0]).toContain('Thought for 0.9 s');
        expect(thinking?.[0]).toContain('The person asks about roles.');
        expect(thinking?.[0]).not.toMatch(/<details[^>]* open/);
        expect(html.match(/data-testid="assistant-thinking"/g)).toHaveLength(1);
    });

    it("states in the reader's language a refusal the server gave no words for", () => {
        const html = markup(
            <TurnView
                turn={{
                    ...answered,
                    text: '',
                    end: { kind: 'error', message: 'HTTP 502', refusal: 'unstated', status: 502 },
                }}
            />,
        );
        expect(html).toContain('the server answered 502 and gave no reason.');
        expect(html).not.toContain('HTTP 502');
    });

    it('says a turn waits for the answer before it to stop', () => {
        const html = markup(
            <TurnView turn={{ ...answered, text: '', thought: '', held: true, end: null }} />,
        );
        expect(html).toContain('Waiting for the last answer to stop');
    });

    it('shows the words of a failure and no sources', () => {
        const html = markup(
            <TurnView
                turn={{
                    ...answered,
                    text: '',
                    end: {
                        kind: 'failure',
                        failure: {
                            code: 'not_running',
                            message: 'The model server is not running.',
                        },
                    },
                }}
            />,
        );
        expect(html).toContain('The model server is not running.');
        expect(html).not.toContain('assistant-sources');
    });
});

describe('the context line', () => {
    it('states the tokens the last answer used and the exchanges the model did not read', () => {
        const html = markup(
            <ContextLine usage={contextUsageOf([answered])} contextTokens={524288} />,
        );
        expect(html).toContain('820 of 524,288 tokens');
        expect(html).toContain('700 read, 120 written');
        expect(html).toContain('did not read the 2 oldest exchanges');
    });

    it('says nothing of older exchanges when the model read them all', () => {
        const all: Turn = {
            ...answered,
            end: { kind: 'done', done: { ...done, droppedTurns: 0 } },
        };
        const html = markup(<ContextLine usage={contextUsageOf([all])} contextTokens={524288} />);
        expect(html).toContain('820 of 524,288 tokens');
        expect(html).not.toContain('assistant-context-left-out');
    });

    it('states only the window before an answer', () => {
        const html = markup(<ContextLine usage={null} contextTokens={524288} />);
        expect(html).toContain('up to 524,288 tokens');
        expect(html).not.toContain('assistant-context-left-out');
    });
});

describe('the state of the model server', () => {
    const stopped: AssistantStatus = {
        health: 'not_running',
        model: 'model.gguf',
        server: '127.0.0.1:8081',
        start: 'llama-server --model model.gguf --port 8081',
        detail: '',
        contextTokens: 524288,
    };

    it('gives the command that starts it to an account that was told the address', () => {
        const html = markup(<HealthDetail status={stopped} />);
        expect(html).toContain('No model server runs at 127.0.0.1:8081');
        expect(html).toContain('llama-server --model model.gguf --port 8081');
    });

    it('names who can start it to an account that was told no address', () => {
        const html = markup(<HealthDetail status={{ ...stopped, server: '', start: '' }} />);
        expect(html).toContain('An administrator can start it.');
        expect(html).not.toContain('assistant-start');
    });

    it('says nothing more when the server is ready', () => {
        expect(markup(<HealthDetail status={{ ...stopped, health: 'ready' }} />)).toBe('');
    });
});

describe('the panel', () => {
    it('states the model and its health, and offers the question box', () => {
        const html = markup(<AssistantPanel view={empty} conversation={quiet} />, {
            health: 'ready',
            model: 'qwen4.gguf',
            server: '',
            start: '',
            detail: '',
            contextTokens: 524288,
        });
        expect(html).toContain('qwen4.gguf');
        expect(html).toContain('data-health="ready"');
        expect(html).toContain('Ask the assistant');
        expect(html).not.toContain('assistant-stop');
    });

    it('offers to stop, and not to ask, while an answer is being written', () => {
        const html = markup(
            <AssistantPanel
                view={{ ...empty, busy: true, turns: [{ ...answered, text: 'Call', end: null }] }}
                conversation={quiet}
            />,
        );
        expect(html).toContain('data-testid="assistant-stop"');
        expect(html).not.toContain('type="submit"');
        expect(html).toContain('Writing');
    });

    it('lists the stored conversations in place of the turns, and marks the one shown', () => {
        const html = markup(
            <AssistantPanel
                view={{
                    ...empty,
                    listing: true,
                    listState: 'read',
                    conversation: 'c-2',
                    turns: [answered],
                    conversations: [
                        { id: 'c-1', title: 'How do I list roles?', createdAt: at, updatedAt: at },
                        { id: 'c-2', title: '', createdAt: at, updatedAt: at },
                    ],
                }}
                conversation={quiet}
            />,
        );
        expect(html).toContain('How do I list roles?');
        expect(html).toContain('Untitled conversation');
        expect(html).toContain('Delete the conversation: How do I list roles?');
        expect(html.match(/aria-current="true"/g)).toHaveLength(1);
        expect(html).not.toContain('data-testid="assistant-turn"');
        expect(html).toContain('aria-pressed="true"');
    });

    it('says so when the person has no conversation, and why one was not opened', () => {
        const none = markup(
            <AssistantPanel
                view={{ ...empty, listing: true, listState: 'read' }}
                conversation={quiet}
            />,
        );
        expect(none).toContain('You have no conversations yet');
        const failed = markup(
            <AssistantPanel
                view={{ ...empty, listing: true, listState: 'failed', listError: 'Gone.' }}
                conversation={quiet}
            />,
        );
        expect(failed).toContain('The server did not do that: Gone.');
        expect(failed).not.toContain('You have no conversations yet');
    });
});
