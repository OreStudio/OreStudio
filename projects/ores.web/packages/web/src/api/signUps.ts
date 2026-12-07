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

import { z } from 'zod';
import { request } from './transport.js';

/*
 * The accounts a registration left waiting, and the one act that finishes them.
 *
 * A waiting account signs in and holds nothing: its session reaches only its own
 * state, which is the read the person's own screen makes. The decider's read
 * joins the account to the link its provider made, because nothing else does;
 * the decision names the parties and the roles, and the server refuses an
 * approval that names no party, since an active account without one is the state
 * the sign-in refuses.
 */

/** The envelope every operation route answers with. */
const envelope = {
    result: z.looseObject({
        outcome: z.enum([
            'ok',
            'invalid',
            'denied',
            'missing',
            'conflict',
            'unavailable',
            'failed',
        ]),
        code: z.string(),
        message: z.string(),
    }),
};

const waitingRowSchema = z.looseObject({
    account_id: z.string(),
    username: z.string(),
    email: z.string(),
    provider_code: z.string(),
    provider_display_name: z.string(),
    issuer: z.string(),
    subject: z.string(),
    email_verified: z.boolean(),
    linked_at: z.string(),
});

export type WaitingAccount = z.infer<typeof waitingRowSchema>;

/** One answer to the question a waiting account asks. */
export interface SignUpDecision {
    readonly accountId: string;
    readonly approve: boolean;
    readonly partyIds: readonly string[];
    readonly roleIds: readonly string[];
    readonly reasonCode: string;
    readonly note: string;
}

async function post<T extends z.ZodType>(
    path: string,
    body: unknown,
    schema: T,
): Promise<z.infer<T>> {
    const reply = schema.parse(await request(path, { method: 'POST', body: JSON.stringify(body) }));
    const result = (reply as { result: { outcome: string; code: string; message: string } }).result;
    if (result.outcome !== 'ok')
        throw new Error(result.message !== '' ? result.message : result.code);
    return reply;
}

/**
 * Why the screen will not send this answer, or nothing when it will.
 *
 * An approval must name a party: an account that became active with none is the
 * state the sign-in refuses with no_party_assignment, so sending it would make
 * the server the first to say the account cannot be used. A refusal assigns
 * nothing, so it needs no party. Both need a note, because the note is the
 * reason the record keeps after the account is gone.
 */
export function decisionRefusal(decision: {
    readonly approve: boolean;
    readonly partyIds: readonly string[];
    readonly reasonCode: string;
    readonly note: string;
}): 'no_reason' | 'no_note' | 'no_party' | undefined {
    if (decision.reasonCode.trim() === '') return 'no_reason';
    if (decision.note.trim() === '') return 'no_note';
    if (decision.approve && decision.partyIds.length === 0) return 'no_party';
    return undefined;
}

/** What the signed-in person may know about their own sign-up. */
const mySignUpSchema = z.looseObject({
    result: z.looseObject({
        outcome: z.enum([
            'ok',
            'invalid',
            'denied',
            'missing',
            'conflict',
            'unavailable',
            'failed',
        ]),
        code: z.string(),
        message: z.string(),
    }),
    account_status: z.string(),
    state_code: z.string(),
    /** When somebody was asked, as a wire timestamp. */
    requested_at: z.string(),
    /** When the question lapses unanswered, as a wire timestamp, or empty. */
    expires_at: z.string(),
});

/**
 * A person's own sign-up, as the server states it.
 *
 * The read takes no input: the subject is the session, so an account that holds
 * no permission can still learn its own situation and nothing about anybody
 * else's.
 */
export interface MySignUp {
    readonly accountStatus: string;
    readonly state: string;
    readonly requestedAt: string;
    readonly expiresAt: string;
}

export const signUps = {
    /** A page of the tenant's waiting accounts, with the link that named each. */
    async waiting(page: number, limit: number): Promise<WaitingAccount[]> {
        return (await signUps.waitingPage(page, limit)).rows;
    },
    /** The same page with the total the server states, for a screen that counts. */
    async waitingPage(
        page: number,
        limit: number,
    ): Promise<{ readonly rows: WaitingAccount[]; readonly total: number }> {
        const reply = await post(
            '/api/v1/iam/ops/waiting_accounts',
            { offset: (page - 1) * limit, limit },
            z.object({ ...envelope, rows: z.array(waitingRowSchema), total: z.number() }),
        );
        return { rows: reply.rows, total: reply.total };
    },
    /**
     * The evidence for one waiting account, or nothing when it is not waiting.
     *
     * The read takes a page and no account, because the account is not what it
     * filters on, so this pages to the end rather than taking a cap for the
     * whole list: a person the read does not reach is one the screen would have
     * called waiting and said nothing about.
     */
    async waitingFor(accountId: string): Promise<WaitingAccount | undefined> {
        const page = 50;
        for (let offset = 0; ; offset += page) {
            const rows = await signUps.waiting(offset / page + 1, page);
            const found = rows.find((row) => row.account_id === accountId);
            if (found !== undefined) return found;
            if (rows.length < page) return undefined;
        }
    },
    /**
     * The account a sign-up request is about, or nothing when there is none.
     *
     * The inbox raises the request and cannot name the account: the pair is
     * IAM's own detail row. A request that holds no account, or one the caller
     * may not read, answers nothing, which the screen reads as no link rather
     * than as a failure.
     */
    async requestAccount(
        requestId: string,
    ): Promise<{ readonly accountId: string; readonly username: string } | undefined> {
        const reply = z.object({ ...envelope, account_id: z.string(), username: z.string() }).parse(
            await request('/api/v1/iam/ops/sign_up_account', {
                method: 'POST',
                body: JSON.stringify({ request_id: requestId }),
            }),
        );
        if (reply.result.outcome !== 'ok') return undefined;
        return { accountId: reply.account_id, username: reply.username };
    },
    /**
     * The signed-in person's own sign-up.
     *
     * A person nobody asked about is answered as no sign-up rather than as a
     * failure: the answer is that no question stands.
     */
    async mine(): Promise<MySignUp | undefined> {
        const reply = mySignUpSchema.parse(
            await request('/api/v1/iam/ops/my_sign_up', { method: 'POST', body: '{}' }),
        );
        if (reply.result.outcome !== 'ok') return undefined;
        return {
            accountStatus: reply.account_status,
            state: reply.state_code,
            requestedAt: reply.requested_at,
            expiresAt: reply.expires_at,
        };
    },
    /** Approves or refuses one waiting account, and answers the state it reached. */
    async decide(decision: SignUpDecision): Promise<string> {
        const reply = await post(
            '/api/v1/iam/ops/decide_sign_up',
            {
                account_id: decision.accountId,
                decision: decision.approve ? 'approve' : 'refuse',
                party_ids: decision.partyIds,
                role_ids: decision.roleIds,
                change_reason_code: decision.reasonCode,
                change_commentary: decision.note,
            },
            z.object({ ...envelope, account_status: z.string() }),
        );
        return reply.account_status;
    },
};
