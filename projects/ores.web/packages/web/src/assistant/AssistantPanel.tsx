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

import { useQuery } from '@tanstack/react-query';
import { useEffect, useRef, useState, useSyncExternalStore, type ReactNode } from 'react';
import {
    assistantBackend,
    assistantStatus,
    type AssistantStatus,
    type DoneEvent,
    type PassagesEvent,
} from '../api/assistant.js';
import { useTranslation } from '../i18n/Provider.js';
import {
    answerBlocks,
    AssistantConversation,
    citedOperation,
    clipQuestion,
    contextUsageOf,
    NOBODY,
    formatSeconds,
    sources,
    statusText,
    type ContextUsage,
    type ConversationView,
    type Inline,
    type Turn,
    type TurnEnd,
} from './conversation.js';

const STATUS_POLL_MS = 5000;

const TICK_MS = 100;

/** How near the end of the list a reader is still following the answer. */
const END_PX = 48;

/** The conversation of the page, which every screen shares. */
export const pageConversation = new AssistantConversation(assistantBackend);

/**
 * The conversation as @p owner may read it. The turns of another owner are
 * never drawn: the claim that drops them runs after the first render, so that
 * render is given an empty conversation.
 */
export function useAssistant(
    owner: string,
    conversation: AssistantConversation = pageConversation,
): ConversationView {
    const view = useSyncExternalStore(conversation.subscribe, conversation.view, conversation.view);
    useEffect(() => {
        conversation.claim(owner);
    }, [conversation, owner]);
    return view.owner === owner ? view : { ...NOBODY, owner };
}

/** The key the model server's status is cached under. */
export const ASSISTANT_STATUS_KEY = ['assistant', 'status'] as const;

/**
 * The assistant: its model and whether the model server answers, the
 * conversation so far, oldest first, what the last answer used of the model's
 * context, and a box for the next question.
 */
export function AssistantPanel({
    view,
    conversation = pageConversation,
    onClose,
}: {
    readonly view: ConversationView;
    readonly conversation?: AssistantConversation;
    readonly onClose?: () => void;
}): ReactNode {
    const { t } = useTranslation();
    const status = useQuery({
        queryKey: ASSISTANT_STATUS_KEY,
        queryFn: assistantStatus,
        retry: false,
        refetchInterval: (query) => (query.state.data?.health === 'ready' ? false : STATUS_POLL_MS),
    });
    const list = useRef<HTMLDivElement>(null);
    const atEnd = useRef(true);
    useEffect(() => {
        const element = list.current;
        if (element !== null && atEnd.current) {
            element.scrollTop = element.scrollHeight;
        }
    }, [view.turns]);
    const usage = contextUsageOf(view.turns);
    const contextTokens = usage?.contextTokens ?? status.data?.contextTokens ?? 0;

    return (
        <section
            className="flex h-full flex-col gap-4"
            aria-label={t('assistant.panel')}
            data-testid="assistant-panel"
        >
            <header className="flex min-w-0 flex-col gap-2" data-testid="assistant-header">
                <div className="flex min-w-0 items-center gap-2">
                    <div className="flex min-w-0 flex-1 items-center gap-2">
                        <span className="font-semibold">{t('assistant.name')}</span>
                        {status.data === undefined ? null : (
                            <HealthChip health={status.data.health} />
                        )}
                    </div>
                    <button
                        type="button"
                        aria-pressed={view.listing}
                        className="shrink-0 rounded-md px-2 text-xs text-ink-muted hover:text-ink aria-pressed:text-accent-bright"
                        data-testid="assistant-conversations"
                        onClick={() => {
                            conversation.setListing(!view.listing);
                        }}
                    >
                        {t('assistant.conversations')}
                    </button>
                    {view.turns.length === 0 ? null : (
                        <button
                            type="button"
                            className="shrink-0 rounded-md px-2 text-xs text-ink-muted hover:text-ink"
                            data-testid="assistant-new"
                            onClick={() => {
                                conversation.clear();
                                conversation.setListing(false);
                            }}
                        >
                            {t('assistant.new')}
                        </button>
                    )}
                    {onClose === undefined ? null : (
                        <button
                            type="button"
                            aria-label={t('assistant.close')}
                            title={t('assistant.close')}
                            className="shrink-0 rounded-md px-2 text-ink-muted hover:text-ink"
                            onClick={onClose}
                        >
                            ×
                        </button>
                    )}
                </div>
                {status.data === undefined ? null : (
                    <span
                        className="max-w-full self-start truncate rounded-full border border-line px-2 font-mono text-micro text-ink-muted"
                        title={status.data.model}
                        data-testid="assistant-model"
                    >
                        {status.data.model}
                    </span>
                )}
                {status.isPending ? (
                    <p className="text-xs text-ink-faint">{t('assistant.statusReading')}</p>
                ) : status.isError ? (
                    <p
                        role="alert"
                        className="text-xs text-down"
                        data-testid="assistant-status-failed"
                    >
                        {t('assistant.statusFailed', { reason: status.error.message })}
                    </p>
                ) : (
                    <HealthDetail status={status.data} />
                )}
            </header>
            {/*
             * The list follows the answer while the reader is at its end, and
             * stays where it is once they scroll up to read.
             */}
            <div
                ref={list}
                className="min-h-0 flex-1 overflow-y-auto"
                onScroll={(event) => {
                    const element = event.currentTarget;
                    atEnd.current =
                        element.scrollHeight - element.scrollTop - element.clientHeight < END_PX;
                }}
            >
                {view.listing ? (
                    <ConversationList view={view} conversation={conversation} />
                ) : view.turns.length === 0 ? (
                    <p className="text-sm text-ink-muted">{t('assistant.home')}</p>
                ) : (
                    <ol className="grid gap-6">
                        {view.turns.map((turn) => (
                            <TurnView key={turn.id} turn={turn} />
                        ))}
                    </ol>
                )}
            </div>
            <ContextLine usage={usage} contextTokens={contextTokens} />
            <form
                className="flex items-center gap-2 rounded-tile border border-line bg-surface-raised py-2 pr-2 pl-4 focus-within:border-accent-line focus-within:shadow-glow"
                onSubmit={(event) => {
                    event.preventDefault();
                    const question = view.draft.trim();
                    if (question !== '' && !view.busy) {
                        atEnd.current = true;
                        conversation.setListing(false);
                        conversation.ask(question);
                        conversation.setDraft('');
                    }
                }}
            >
                <input
                    name="question"
                    value={view.draft}
                    aria-label={t('assistant.question')}
                    placeholder={t('assistant.question')}
                    autoComplete="off"
                    autoFocus
                    className="min-w-0 flex-1 bg-transparent text-[15px] outline-none placeholder:text-ink-faint"
                    onChange={(event) => {
                        conversation.setDraft(clipQuestion(event.target.value));
                    }}
                />
                {view.busy ? (
                    <button
                        type="button"
                        className="rounded-chip border border-line px-3 py-1 text-ink-muted hover:text-ink"
                        data-testid="assistant-stop"
                        onClick={() => {
                            conversation.stop();
                        }}
                    >
                        {t('assistant.stop')}
                    </button>
                ) : (
                    <button
                        type="submit"
                        className="rounded-chip border border-accent-line bg-accent-dim px-3 py-1 text-accent-bright"
                    >
                        {t('assistant.ask')}
                    </button>
                )}
            </form>
        </section>
    );
}

/**
 * The conversations the gateway keeps for the person, the one last asked in
 * first. A row opens its conversation, and its button deletes it.
 */
export function ConversationList({
    view,
    conversation,
}: {
    readonly view: ConversationView;
    readonly conversation: AssistantConversation;
}): ReactNode {
    const { t, language } = useTranslation();
    const when = new Intl.DateTimeFormat(language, { dateStyle: 'medium', timeStyle: 'short' });
    return (
        <div className="grid gap-3 text-sm" data-testid="assistant-list">
            {view.listError === null ? null : (
                <p role="alert" className="text-xs text-down" data-testid="assistant-list-failed">
                    {t('assistant.list.failed', { reason: view.listError })}
                </p>
            )}
            {view.listState === 'reading' && view.conversations.length === 0 ? (
                <p className="text-xs text-ink-faint">{t('assistant.list.reading')}</p>
            ) : null}
            {view.listState === 'read' && view.conversations.length === 0 ? (
                <p className="text-ink-muted" data-testid="assistant-list-empty">
                    {t('assistant.list.empty')}
                </p>
            ) : null}
            <ul className="grid gap-1">
                {view.conversations.map((kept) => {
                    const title = kept.title === '' ? t('assistant.list.untitled') : kept.title;
                    return (
                        <li
                            key={kept.id}
                            className="flex min-w-0 items-center gap-1 rounded-card hover:bg-surface-raised"
                            data-testid="assistant-list-item"
                        >
                            <button
                                type="button"
                                aria-current={kept.id === view.conversation}
                                className="grid min-w-0 flex-1 gap-0.5 px-2 py-1.5 text-left aria-[current=true]:text-accent-bright"
                                data-testid="assistant-list-open"
                                onClick={() => {
                                    void conversation.open(kept.id);
                                }}
                            >
                                <span className="truncate">{title}</span>
                                <span className="text-micro text-ink-faint">
                                    {when.format(new Date(kept.updatedAt))}
                                </span>
                            </button>
                            <button
                                type="button"
                                aria-label={t('assistant.list.delete', { title })}
                                title={t('assistant.list.delete', { title })}
                                className="shrink-0 rounded-md px-2 text-ink-muted hover:text-down"
                                data-testid="assistant-list-delete"
                                onClick={() => {
                                    void conversation.remove(kept.id);
                                }}
                            >
                                ×
                            </button>
                        </li>
                    );
                })}
            </ul>
        </div>
    );
}

const HEALTH_DOT = {
    ready: 'bg-up',
    loading: 'bg-warn animate-pulse',
    not_running: 'bg-down',
    failing: 'bg-down',
} as const;

function HealthChip({ health }: { readonly health: AssistantStatus['health'] }): ReactNode {
    const { t } = useTranslation();
    return (
        <span
            className="flex items-center gap-1.5 text-xs text-ink-muted"
            data-testid="assistant-health"
            data-health={health}
        >
            <span className={`size-2 rounded-full ${HEALTH_DOT[health]}`} aria-hidden="true" />
            {t(`assistant.health.${health}`)}
        </span>
    );
}

/**
 * What a model server that is not ready needs from the reader. An account that
 * does not run the deployment is given no address and no command, so it is told
 * who can act.
 */
export function HealthDetail({ status }: { readonly status: AssistantStatus }): ReactNode {
    const { t } = useTranslation();
    if (status.health === 'ready') {
        return null;
    }
    if (status.server === '') {
        const unnamed = {
            loading: 'assistant.loadingUnnamed',
            failing: 'assistant.failingUnnamed',
            not_running: 'assistant.notRunningUnnamed',
        } as const;
        return (
            <p
                className={`text-xs ${status.health === 'loading' ? 'text-warn' : 'text-down'}`}
                data-testid="assistant-health-detail"
            >
                {t(unnamed[status.health])}
            </p>
        );
    }
    switch (status.health) {
        case 'loading':
            return (
                <p className="text-xs text-warn" data-testid="assistant-health-detail">
                    {t('assistant.loading', { server: status.server })}
                </p>
            );
        case 'failing':
            return (
                <p className="text-xs text-down" data-testid="assistant-health-detail">
                    {t('assistant.failing', { server: status.server, detail: status.detail })}
                </p>
            );
        case 'not_running':
            return (
                <div className="grid gap-1 text-xs" data-testid="assistant-health-detail">
                    <p className="text-down">
                        {t('assistant.notRunning', { server: status.server })}
                    </p>
                    <StartCommand command={status.start} />
                </div>
            );
    }
}

function StartCommand({ command }: { readonly command: string }): ReactNode {
    const { t } = useTranslation();
    const [copied, setCopied] = useState(false);
    return (
        <div className="flex items-start gap-2">
            <code
                className="min-w-0 flex-1 rounded-chip bg-surface-overlay px-2 py-1 font-mono text-[11px] [overflow-wrap:anywhere] select-all"
                data-testid="assistant-start"
            >
                {command}
            </code>
            <button
                type="button"
                className="shrink-0 rounded-chip border border-line px-2 py-0.5 text-ink-muted hover:text-ink"
                onClick={() => {
                    void globalThis.navigator?.clipboard?.writeText(command).then(() => {
                        setCopied(true);
                    });
                }}
            >
                {copied ? t('assistant.copied') : t('assistant.copy')}
            </button>
        </div>
    );
}

export function TurnView({ turn }: { readonly turn: Turn }): ReactNode {
    return (
        <li className="grid gap-3" data-testid="assistant-turn">
            <p className="max-w-[85%] justify-self-end rounded-tile rounded-br-chip border border-accent-line bg-accent-dim px-3.5 py-2 [overflow-wrap:anywhere]">
                {turn.question}
            </p>
            <TurnStatus turn={turn} />
            <Thinking turn={turn} />
            {turn.text === '' ? null : <Answer turn={turn} />}
            {turn.end === null ? null : <Ending turn={turn} end={turn.end} />}
            {turn.end !== null && turn.retrieval !== null ? (
                <Given retrieval={turn.retrieval} />
            ) : null}
        </li>
    );
}

/**
 * The model's reasoning, folded into one element: a one-line summary while it
 * thinks and after it settles, which opens to the whole reasoning. It is never
 * part of the answer and never cites anything.
 */
function Thinking({ turn }: { readonly turn: Turn }): ReactNode {
    const { t, language } = useTranslation();
    if (turn.thought === '') {
        return null;
    }
    const live = turn.end === null && turn.text === '';
    const summary = live
        ? t('assistant.thinking')
        : turn.end?.kind === 'done'
          ? t('assistant.thought', {
                seconds: formatSeconds(turn.end.done.firstTokenMs, language),
            })
          : t('assistant.thoughts');
    return (
        <details
            className="border-l-2 border-line pl-3 text-xs text-ink-muted"
            data-testid="assistant-thinking"
            data-live={live ? '' : undefined}
        >
            <summary className="cursor-pointer select-none">
                <span className={live ? 'animate-pulse' : undefined}>{summary}</span>
            </summary>
            <div
                className="mt-2 max-h-64 overflow-y-auto whitespace-pre-wrap [overflow-wrap:anywhere] text-ink-faint"
                data-testid="assistant-thought"
            >
                {turn.thought}
            </div>
        </details>
    );
}

function Ending({ turn, end }: { readonly turn: Turn; readonly end: TurnEnd }): ReactNode {
    const { t } = useTranslation();
    switch (end.kind) {
        case 'done':
            return <Finished turn={turn} done={end.done} />;
        case 'stopped':
            return null;
        case 'failure':
        case 'error':
        case 'cut':
            return (
                <p role="alert" className="text-down" data-testid="assistant-failure">
                    {end.kind === 'failure'
                        ? end.failure.message
                        : end.kind === 'error'
                          ? t('assistant.failed', { reason: reasonOf(end, t) })
                          : t('assistant.cut')}
                </p>
            );
    }
}

/** Why a question got no stream: the server's words, or this page's when it gave none. */
function reasonOf(
    end: Extract<TurnEnd, { kind: 'error' }>,
    t: (key: string, values?: Record<string, string | number>) => string,
): string {
    switch (end.refusal) {
        case 'unreadable':
            return t('assistant.unreadable');
        case 'unstated':
            return t('assistant.unstated', { status: end.status ?? 0 });
        default:
            return end.message;
    }
}

function TurnStatus({ turn }: { readonly turn: Turn }): ReactNode {
    const translator = useTranslation();
    const waiting = turn.end === null && turn.text === '';
    const [now, setNow] = useState(() => Date.now());
    useEffect(() => {
        if (!waiting) {
            return undefined;
        }
        const timer = setInterval(() => {
            setNow(Date.now());
        }, TICK_MS);
        return () => {
            clearInterval(timer);
        };
    }, [waiting]);
    const text = statusText(turn, Math.max(0, now - turn.asked), translator);
    if (text === null) {
        return null;
    }
    return (
        <p
            className="flex items-center gap-2 text-xs text-ink-faint"
            data-testid="assistant-status"
            aria-live="polite"
        >
            <span
                aria-hidden="true"
                className={
                    'size-2 rounded-full ' +
                    (turn.end === null
                        ? 'animate-pulse bg-flow'
                        : turn.end.kind === 'done'
                          ? 'bg-up'
                          : 'bg-ink-faint')
                }
            />
            {text}
        </p>
    );
}

const CHIP =
    'mx-px inline-grid h-[1.15rem] min-w-[1.15rem] place-items-center rounded-chip border px-1 align-[0.15em] text-[11px] leading-none font-semibold';

function Cite({ turn, number }: { readonly turn: Turn; readonly number: number }): ReactNode {
    const { t } = useTranslation();
    const operation = citedOperation(turn, number);
    if (operation === undefined) {
        return (
            <s
                className={`${CHIP} border-dashed border-line text-ink-faint`}
                title={t('assistant.dropped', { number })}
                data-testid="assistant-cite"
                data-state="dropped"
            >
                {number}
            </s>
        );
    }
    return (
        <span
            className={`${CHIP} border-accent-line bg-accent-dim text-accent-bright`}
            title={`${operation.tool} · ${operation.area} › ${operation.entity}`}
            data-testid="assistant-cite"
            data-state="given"
        >
            {number}
        </span>
    );
}

function InlineView({ part, turn }: { readonly part: Inline; readonly turn: Turn }): ReactNode {
    switch (part.kind) {
        case 'text':
            return part.text;
        case 'strong':
            return <strong>{part.text}</strong>;
        case 'code':
            return (
                <code className="rounded-chip bg-surface-overlay px-1 font-mono text-xs">
                    {part.text}
                </code>
            );
        case 'cite':
            return <Cite turn={turn} number={part.number} />;
    }
}

function Answer({ turn }: { readonly turn: Turn }): ReactNode {
    const line = (parts: readonly Inline[]) =>
        parts.map((part, i) => <InlineView key={i} part={part} turn={turn} />);
    return (
        <div className="grid gap-2.5 text-sm leading-[1.7]" data-testid="assistant-answer">
            {answerBlocks(turn.text).map((block, b) =>
                block.kind === 'paragraph' ? (
                    <p key={b}>
                        {block.lines.map((parts, l) => (
                            <span key={l}>
                                {l > 0 ? <br /> : null}
                                {line(parts)}
                            </span>
                        ))}
                    </p>
                ) : block.ordered ? (
                    <ol key={b} start={block.start} className="list-decimal pl-5">
                        {block.items.map((parts, i) => (
                            <li key={i}>{line(parts)}</li>
                        ))}
                    </ol>
                ) : (
                    <ul key={b} className="list-disc pl-5">
                        {block.items.map((parts, i) => (
                            <li key={i}>{line(parts)}</li>
                        ))}
                    </ul>
                ),
            )}
        </div>
    );
}

function Finished({ turn, done }: { readonly turn: Turn; readonly done: DoneEvent }): ReactNode {
    const { t, language } = useTranslation();
    const cited = sources(turn);
    return (
        <div className="grid gap-3">
            <span className="text-micro font-semibold uppercase tracking-label text-ink-faint">
                {t('assistant.sources')}
            </span>
            {cited.length === 0 ? (
                <p className="text-xs text-ink-faint" data-testid="assistant-no-sources">
                    {t('assistant.noSources')}
                </p>
            ) : (
                <ul className="grid gap-2" data-testid="assistant-sources">
                    {cited.map((operation) => (
                        <li
                            key={operation.number}
                            className="grid grid-cols-[auto_minmax(0,1fr)] gap-x-2.5 gap-y-0.5 rounded-card border border-line bg-surface-raised px-3 py-2"
                            data-testid="assistant-source"
                        >
                            <span className="row-span-3 mt-0.5 self-start">
                                <Cite turn={turn} number={operation.number} />
                            </span>
                            <span className="font-mono text-xs font-semibold [overflow-wrap:anywhere]">
                                {operation.tool}
                            </span>
                            <span className="flex flex-wrap items-center gap-2 text-xs text-ink-muted">
                                <span
                                    className={
                                        'rounded-chip border px-1.5 text-micro font-semibold uppercase tracking-label ' +
                                        (operation.writes
                                            ? 'border-roadmap-line bg-roadmap-dim text-roadmap'
                                            : 'border-flow-line bg-flow-dim text-flow')
                                    }
                                >
                                    {t(operation.writes ? 'assistant.writes' : 'assistant.reads')}
                                </span>
                                {operation.area} › {operation.entity}
                            </span>
                            <span className="text-xs text-ink-faint [overflow-wrap:anywhere]">
                                {operation.summary}
                            </span>
                        </li>
                    ))}
                </ul>
            )}
            <p
                className="flex flex-wrap gap-x-4 gap-y-1 text-xs text-ink-faint"
                data-testid="assistant-times"
            >
                <span>
                    {t('assistant.firstToken', {
                        seconds: formatSeconds(done.firstTokenMs, language),
                    })}
                </span>
                <span>
                    {t('assistant.tokensPerSecond', {
                        rate: new Intl.NumberFormat(language, { maximumFractionDigits: 1 }).format(
                            done.tokensPerSecond,
                        ),
                    })}
                </span>
                {done.truncated ? (
                    <span className="text-warn" data-testid="assistant-truncated">
                        {t('assistant.truncated')}
                    </span>
                ) : null}
            </p>
        </div>
    );
}

function Given({ retrieval }: { readonly retrieval: PassagesEvent }): ReactNode {
    const { t } = useTranslation();
    return (
        <details className="border-t border-line-subtle pt-2 text-xs" data-testid="assistant-given">
            <summary className="cursor-pointer text-ink-muted">{t('assistant.given')}</summary>
            <p className="mt-2 text-ink-faint">
                {retrieval.queries.length === 0
                    ? t('assistant.noQueries')
                    : t('assistant.queries', {
                          queries: retrieval.queries.map((q) => `“${q}”`).join(', '),
                      })}
            </p>
            {retrieval.passages.length === 0 ? (
                <p className="mt-1 text-ink-faint">{t('assistant.noPassages')}</p>
            ) : (
                <ol className="mt-2 grid list-decimal gap-1 pl-5">
                    {retrieval.passages.map((operation) => (
                        <li key={operation.number} value={operation.number}>
                            <b className="font-mono">{operation.tool}</b>{' '}
                            <span className="text-ink-faint">
                                {operation.area} › {operation.entity}
                            </span>
                        </li>
                    ))}
                </ol>
            )}
        </details>
    );
}

/**
 * What the last answer used of the model's context and what it left. The
 * gateway gives the model the newest exchanges of the conversation that fit,
 * and the line says how many older ones the last answer was written without.
 */
export function ContextLine({
    usage,
    contextTokens,
}: {
    readonly usage: ContextUsage | null;
    readonly contextTokens: number;
}): ReactNode {
    const { t, language, plural } = useTranslation();
    const number = (value: number) => new Intl.NumberFormat(language).format(value);
    if (contextTokens === 0 && usage === null) {
        return null;
    }
    const leftOut = usage?.droppedTurns ?? 0;
    const share = usage === null ? 0 : Math.min(1, usage.usedTokens / usage.contextTokens);
    return (
        <section
            className="grid gap-1 border-t border-line pt-2 text-xs text-ink-muted"
            aria-label={t('assistant.context.title')}
            data-testid="assistant-context"
        >
            {usage === null ? (
                <p data-testid="assistant-context-window">
                    {t('assistant.context.window', { tokens: number(contextTokens) })}
                </p>
            ) : (
                <>
                    <p data-testid="assistant-context-last">
                        {t('assistant.context.last', {
                            used: number(usage.usedTokens),
                            window: number(usage.contextTokens),
                            prompt: number(usage.promptTokens),
                            generated: number(usage.generatedTokens),
                        })}
                    </p>
                    <div
                        className="h-1 overflow-hidden rounded-full bg-surface-overlay"
                        aria-hidden="true"
                    >
                        <div
                            className="h-full bg-accent"
                            style={{ width: `${Math.max(0.5, share * 100)}%` }}
                        />
                    </div>
                </>
            )}
            {leftOut === 0 ? null : (
                <p className="text-ink-faint" data-testid="assistant-context-left-out">
                    {plural('assistant.context.leftOut', leftOut)}
                </p>
            )}
        </section>
    );
}
