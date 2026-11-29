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
 */

import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { renderToStaticMarkup } from 'react-dom/server';
import { MemoryRouter, Route, Routes } from 'react-router';
import type { ReactNode } from 'react';
import { describe, expect, it } from 'vitest';
import type { VaultConsumer, VaultSecret, VaultSecretVersion } from '../api/vault.js';
import { TranslationProvider } from '../i18n/Provider.js';
import { ConsumersPage } from './ConsumersPage.js';
import { SecretPage } from './SecretPage.js';
import { SecretsPage } from './SecretsPage.js';

/**
 * The vault's screens, called the way a person reaches them: the reads in the
 * query cache and the permissions in the person's own access, with the screen
 * drawing what it is given.
 *
 * The value is the one thing no screen holds. The list and the record are asked
 * to say what the vault holds and to leave the ask to the record's own control,
 * which is why the value appears in none of the markup these tests read.
 */

const ROOT_SECRETS: readonly VaultSecret[] = [
    {
        id: '11111111-1111-4111-8111-111111111111',
        name: 'db.marketdata_service.password',
        owner: 'marketdata_service',
        key_version: 2,
        description: 'The market data service connects with it',
        modified_by: 'vault provision',
        written_at: '2026-11-28 09:00:00Z',
        labels: { kind: 'database' },
    },
];

const VENDOR_SECRETS: readonly VaultSecret[] = [
    {
        id: '55555555-5555-4555-8555-555555555555',
        name: 'vendor/bloomberg/production/api_key',
        owner: 'marketdata_service',
        key_version: 1,
        description: 'The vendor key the market data service reads',
        modified_by: 'marco',
        written_at: '2026-11-28 10:00:00Z',
        labels: { environment: 'production', provider: 'bloomberg' },
    },
];

/** The root: two folders and one secret whose name is a single segment. */
const ROOT_LEVEL = {
    path: '',
    folders: [
        { path: 'server/', secrets: 16 },
        { path: 'vendor/', secrets: 3 },
    ],
    secrets: ROOT_SECRETS,
    total: ROOT_SECRETS.length,
};

/** A folder: one folder below it and no secret of its own. */
const VENDOR_LEVEL = {
    path: 'vendor/',
    folders: [{ path: 'vendor/bloomberg/', secrets: 2 }],
    secrets: [],
    total: 0,
};

/** A folder with one secret at it and nothing below. */
const PRODUCTION_LEVEL = {
    path: 'vendor/bloomberg/production/',
    folders: [],
    secrets: VENDOR_SECRETS,
    total: VENDOR_SECRETS.length,
};

const CONSUMERS: readonly VaultConsumer[] = [
    {
        id: '33333333-3333-4333-8333-333333333333',
        name: 'marketdata_service',
        actor: 'marketdata_service@system.ores',
        public_key: '8f2c0d4e6a1b39f0a1b2c3d4e5f60718',
        is_enabled: true,
        description: 'Writes the tick series',
        recorded_at: '2026-11-20 08:00:00Z',
    },
    {
        id: '44444444-4444-4444-8444-444444444444',
        name: 'reporting_service',
        actor: 'reporting_service@system.ores',
        public_key: 'c41b02aa11bb22cc33dd44ee55ff6607',
        is_enabled: false,
        description: '',
        recorded_at: '2026-11-20 08:00:00Z',
    },
];

const VERSIONS: readonly VaultSecretVersion[] = [
    {
        version: '2026-11-28 09:00:00.000000Z',
        key_version: 2,
        modified_by: 'shell@system.ores',
        performed_by: 'shell@system.ores',
        description: '',
        change_commentary: '',
        labels: { kind: 'database' },
    },
    {
        version: '2026-11-27 09:00:00.000000Z',
        key_version: 1,
        modified_by: 'shell@system.ores',
        performed_by: 'shell@system.ores',
        description: '',
        change_commentary: '',
        labels: {},
    },
];

const EVERYTHING = ['*'];

function render(
    children: ReactNode,
    path = '/operations/secrets',
    codes: readonly string[] = EVERYTHING,
): string {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    client.setQueryData(['my-access'], { roles: [{ permissionCodes: codes }] });
    client.setQueryData(['vault-consumers', 0], { consumers: CONSUMERS, total: CONSUMERS.length });
    client.setQueryData(['vault-secret', 'db.marketdata_service.password'], {
        name: 'db.marketdata_service.password',
        owner: 'marketdata_service',
        key_version: 2,
        written_at: '2026-11-28 09:00:00Z',
        labels: { kind: 'database' },
    });
    client.setQueryData(['vault-secret-versions', 'db.marketdata_service.password'], VERSIONS);
    client.setQueryData(['vault-secrets', '', 0], ROOT_LEVEL);
    client.setQueryData(['vault-secrets', 'vendor/', 0], VENDOR_LEVEL);
    client.setQueryData(['vault-secrets', 'vendor/bloomberg/production/', 0], PRODUCTION_LEVEL);
    client.setQueryData(['vault-secrets', 'server/', 0], {
        path: 'server/',
        folders: [],
        secrets: [],
        total: 0,
    });
    return renderToStaticMarkup(
        <QueryClientProvider client={client}>
            <TranslationProvider>
                <MemoryRouter initialEntries={[path]}>{children}</MemoryRouter>
            </TranslationProvider>
        </QueryClientProvider>,
    );
}

describe('the secrets list', () => {
    it('names the screen and lists the folders and secrets at the root', () => {
        const html = render(<SecretsPage />);

        expect(html).toContain('Secrets');
        expect(html).toContain('The values this installation keeps for its own use.');
        // A folder is a row whose name ends in a slash, and the count beside it.
        expect(html).toContain('server/');
        expect(html).toContain('16 secrets');
        expect(html).toContain('vendor/');
        // A secret whose name is one segment sits at the root.
        expect(html).toContain('db.marketdata_service.password');
        expect(html).toContain('marketdata_service');
        expect(html).toContain('key 2');
    });

    it('links a folder to its own address', () => {
        const html = render(<SecretsPage />);

        // The folder's row is the only way down, so its link is the level.
        expect(html).toContain('/operations/secrets?path=vendor%2F');
        expect(html).toContain('folder');
    });

    it('says what sits under a folder, and offers the level above it', () => {
        const html = render(<SecretsPage />, '/operations/secrets?path=vendor%2F');

        expect(html).toContain('What sits under vendor/, and the folders below it.');
        // A folder's row is named relative to the level: the trail says where it is.
        expect(html).toContain('bloomberg/');
        expect(html).toContain('2 secrets');
        // A row above the list steps back to the level above this one.
        expect(html).toContain('Root');
    });

    it('draws the secrets at a folder, with the rest of the path as the name', () => {
        const html = render(
            <SecretsPage />,
            '/operations/secrets?path=vendor%2Fbloomberg%2Fproduction%2F',
        );

        expect(html).toContain('api_key');
        expect(html).toContain('provider: bloomberg');
        expect(html).toContain('environment: production');
    });

    it('says a folder is empty rather than that the installation is', () => {
        const html = render(<SecretsPage />, '/operations/secrets?path=server%2F');

        expect(html).toContain('This folder holds no secret, and no folder below it.');
        expect(html).not.toContain('The installation holds no secret yet.');
    });

    it('says that it shows what the vault holds and never a value', () => {
        const html = render(<SecretsPage />);

        expect(html).toContain('Every value is sealed.');
        expect(html).toContain('a value leaves the vault only through an ask it records');
    });

    it('says what each secret is, from the labels it carries', () => {
        const html = render(<SecretsPage />);

        expect(html).toContain('kind: database');
    });

    it('draws Add for a person who holds the write, and not for one who does not', () => {
        const writer = render(<SecretsPage />, '/operations/secrets', EVERYTHING);
        const reader = render(<SecretsPage />, '/operations/secrets', ['vault::secrets:read']);

        expect(writer).toContain('Add');
        // Not drawn disabled: an action somebody cannot take is not drawn at all.
        expect(reader).not.toContain('>Add<');
        expect(reader).toContain('Consumers');
    });

    it('draws a vault with no secret as a sentence and not as a failure', () => {
        const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
        client.setQueryData(['my-access'], { roles: [{ permissionCodes: EVERYTHING }] });
        client.setQueryData(['vault-secrets', '', 0], {
            path: '',
            folders: [],
            secrets: [],
            total: 0,
        });
        const html = renderToStaticMarkup(
            <QueryClientProvider client={client}>
                <TranslationProvider>
                    <MemoryRouter initialEntries={['/operations/secrets']}>
                        <SecretsPage />
                    </MemoryRouter>
                </TranslationProvider>
            </QueryClientProvider>,
        );

        expect(html).toContain('The installation holds no secret yet.');
    });
});

describe('a secret record', () => {
    const record = (codes: readonly string[] = EVERYTHING): string =>
        render(
            <Routes>
                <Route path="/operations/secrets/:name" element={<SecretPage />} />
            </Routes>,
            '/operations/secrets/db.marketdata_service.password',
            codes,
        );

    it('names the secret and states the key, the owner and when it was written', () => {
        const html = record();

        expect(html).toContain('db.marketdata_service.password');
        expect(html).toContain('marketdata_service');
        expect(html).toContain('Key version');
        expect(html).toContain('Written');
    });

    it('masks the value and offers the one control that asks for it', () => {
        const html = record();

        expect(html).toContain('••••••••••••');
        expect(html).toContain('Reveal');
        expect(html).toContain('Masked until somebody asks for it');
    });

    it('draws the ask only for a person who may make it', () => {
        const html = record(['vault::secrets:read']);

        expect(html).not.toContain('>Reveal<');
        expect(html).toContain('You do not hold vault::secrets:resolve');
    });

    it('draws Change and Delete for a person who holds each, and neither otherwise', () => {
        const reader = record(['vault::secrets:read', 'vault::secrets:resolve']);
        const writer = record(['vault::secrets:read', 'vault::secrets:write']);

        expect(reader).not.toContain('>Change<');
        expect(reader).not.toContain('>Delete<');
        expect(writer).toContain('Change');
        expect(writer).not.toContain('vault::secrets:delete');
    });

    it('states what the secret is, from the labels it carries', () => {
        const html = record();

        expect(html).toContain('kind: database');
    });

    it('states every version of the record, with the key that sealed it', () => {
        const html = record();

        expect(html).toContain('Versions');
        expect(html).toContain('key 2');
        expect(html).toContain('key 1');
        expect(html).toContain('shell@system.ores');
    });

    it('draws the labels control for a person who may restate them, and not otherwise', () => {
        const reader = record(['vault::secrets:read']);
        const writer = record(['vault::secrets:read', 'vault::secrets:write']);

        // Both read the labels; only the writer is offered the control that replaces them.
        expect(reader).toContain('>Labels</h3>');
        expect(reader).not.toContain('Labels</button>');
        expect(writer).toContain('Labels</button>');
    });
});

describe('the consumers list', () => {
    it('names each consumer, its subject, its key and whether the vault will use it', () => {
        const html = render(<ConsumersPage />);

        expect(html).toContain('Consumers');
        expect(html).toContain('marketdata_service');
        expect(html).toContain('marketdata_service@system.ores');
        expect(html).toContain('8f2c0d4e6a1b…');
        expect(html).toContain('enabled');
        expect(html).toContain('disabled');
    });

    it('says that a consumer registers itself, because no screen registers one', () => {
        const html = render(<ConsumersPage />);

        expect(html).toContain('No screen registers one for somebody else.');
    });
});
