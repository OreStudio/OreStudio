/*
 * Runs the official MCP client SDK through ORE's authorization server.
 *
 * Install and run, in a directory of its own:
 *   npm install @modelcontextprotocol/sdk@1.32.2
 *   PROOF_USER=<account> PROOF_PASSWORD=<password> node oauth_client_sdk_proof.mjs
 *
 * The gateway must serve http://localhost:20401, and the account must have a party.
 */
import { Client } from '@modelcontextprotocol/sdk/client/index.js';
import { StreamableHTTPClientTransport } from '@modelcontextprotocol/sdk/client/streamableHttp.js';
import { UnauthorizedError } from '@modelcontextprotocol/sdk/client/auth.js';

const base = 'http://localhost:20401';
const redirect = 'http://localhost:5000/callback';
const [user, password] = [process.env.PROOF_USER, process.env.PROOF_PASSWORD];

let cookies = '';
async function asPerson(method, path, body) {
    const reply = await fetch(base + path, {
        method,
        redirect: 'manual',
        headers: { 'content-type': 'application/json', 'x-ores-request': '1', origin: base, cookie: cookies },
        body: body === undefined ? undefined : JSON.stringify(body),
    });
    const set = reply.headers.getSetCookie();
    if (set.length > 0) cookies = set.map((c) => c.split(';')[0]).join('; ');
    return reply;
}

if (!user || !password) throw new Error('Set PROOF_USER and PROOF_PASSWORD.');
const session = await asPerson('POST', '/api/session', { username: user, password });
if (!session.ok) throw new Error(`The sign-in was refused: HTTP ${session.status}.`);
const signedIn = await session.json();
if (!signedIn.availableParties?.length) throw new Error('The account has no party to act for.');
const chosen = await asPerson('POST', '/api/session/party', { partyId: signedIn.availableParties[0].id });
if (!chosen.ok) throw new Error(`The party was refused: HTTP ${chosen.status}.`);

const kept = { tokens: undefined, verifier: undefined, client: undefined, code: undefined, asked: [] };
const provider = {
    redirectUrl: redirect,
    clientMetadataUrl: 'https://claude.ai/oauth/claude-code-client-metadata',
    clientMetadata: { client_name: 'Claude Code', redirect_uris: [redirect], token_endpoint_auth_method: 'none' },
    clientInformation: () => kept.client,
    saveClientInformation: (c) => { kept.client = c; },
    tokens: () => kept.tokens,
    saveTokens: (t) => { kept.tokens = t; },
    saveCodeVerifier: (v) => { kept.verifier = v; },
    codeVerifier: () => kept.verifier,
    /* The person's browser: follow the address, approve on the consent page, land on the callback. */
    redirectToAuthorization: async (address) => {
        kept.asked.push([...address.searchParams.keys()].sort().join(','));
        const sent = await asPerson('GET', address.pathname + address.search);
        const request = new URL(sent.headers.get('location'), base).searchParams.get('request');
        const decided = await (await asPerson('POST', `/api/oauth/requests/${request}/decision`,
            { approve: true, role: 'AgentReader', validDays: 1 })).json();
        kept.code = new URL(decided.redirect).searchParams.get('code');
    },
};

const say = (what, value) => console.log(what.padEnd(46), value);
async function connect() {
    const transport = new StreamableHTTPClientTransport(new URL(base + '/mcp'), { authProvider: provider });
    const client = new Client({ name: 'sdk-proof', version: '0' });
    try {
        await client.connect(transport);
    } catch (error) {
        if (!(error instanceof UnauthorizedError)) throw error;
        say('first connect', 'unauthorized; the SDK found the server and asked for a code');
        await transport.finishAuth(kept.code);
        const again = new StreamableHTTPClientTransport(new URL(base + '/mcp'), { authProvider: provider });
        await client.connect(again);
    }
    return client;
}

try {
    const client = await connect();
    say('authorize parameters the SDK sent', kept.asked[0]);
    say('client id the SDK used', kept.client?.client_id);
    say('token type and lifetime', `${kept.tokens.token_type} ${kept.tokens.expires_in}`);
    say('server', JSON.stringify(client.getServerVersion()));
    const tools = await client.listTools();
    say('tools listed', tools.tools.length);
    await client.close();

    const firstRefresh = kept.tokens.refresh_token;
    kept.tokens = { ...kept.tokens, access_token: 'spoiled' };
    const later = await connect();
    say('reconnect with a spoiled access token', 'connected; the SDK refreshed');
    say('refresh token replaced', kept.tokens.refresh_token !== firstRefresh);
    say('tools listed after the refresh', (await later.listTools()).tools.length);
    await later.close();
} finally {
    const grants = await (await asPerson('POST', '/api/v1/iam/ops/list_own_agent_grants', {})).json();
    /* A grant that was never revoked carries the epoch as its revocation time. */
    for (const grant of grants.grants ?? []) {
        if (grant.agent_name.startsWith('Claude-Code') && grant.revoked_at.startsWith('1970')) {
            const revoked = await asPerson('POST', '/api/v1/iam/ops/revoke_agent_grant',
                { grant_id: grant.id, reason: 'Made by a proof with the MCP client SDK.' });
            say('grant revoked after the proof', revoked.status);
        }
    }
}
