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
import { useState } from 'react';
import type { ReactNode } from 'react';
import { Link, useParams } from 'react-router';
import { products, type ProductField } from '../api/products.js';
import { useTranslation } from '../i18n/Provider.js';
import { Crumbs } from '../refdata/shared.js';
import { ScreenFrame } from '../shell/ScreenFrame.js';
import { useAreaParts } from '../shell/AreaTrail.js';
import { PATHS } from '../shell/paths.js';
import { usePaging } from '../ui/Pager.js';
import { Pager } from '../ui/Pager.js';
import { Fact, Input, Notice, Tag } from '../ui/Primitives.js';

/** What a field asks for, in the words that teach it: its description, else its help. */
function meaningOf(field: ProductField): string {
    return field.description !== '' ? field.description : field.help;
}

/**
 * One product the catalogue holds: what it is booked as, and what its form
 * asks for. A person opens this from a set of product types, or from the
 * catalogue, to read what a type means before booking it.
 */
export function ProductPage(): ReactNode {
    const { t } = useTranslation();
    const { code = '' } = useParams();
    const open = useQuery({
        queryKey: ['product', code],
        queryFn: () => products.describe(code),
        enabled: code !== '',
    });
    const trail = useAreaParts('trading', t('trading.product.title'));
    const [query, setQuery] = useState('');
    const paged = usePaging(
        open.data?.fields ?? [],
        15,
        query,
        (field) =>
            `${field.label} ${field.name} ${field.typeName} ${meaningOf(field)} ${field.defaultText}`,
    );

    if (open.isPending) {
        return (
            <ScreenFrame
                trail={<Crumbs parts={trail} />}
                title={t('trading.product.title')}
                description={code}
            >
                <p className="text-sm text-ink-muted" role="status">
                    {t('common.loading')}
                </p>
            </ScreenFrame>
        );
    }

    if (open.isError) {
        return (
            <ScreenFrame
                trail={<Crumbs parts={[...trail, { label: code }]} />}
                title={t('trading.product.title')}
                description={code}
            >
                <div className="space-y-3">
                    <Notice tone="info">{t('trading.product.notFound')}</Notice>
                    <Link
                        to={PATHS.trading}
                        className="text-sm text-accent hover:text-accent-bright"
                    >
                        {t('trading.product.back')}
                    </Link>
                </div>
            </ScreenFrame>
        );
    }

    const { product, element, fields, inputs, forms } = open.data;
    return (
        <ScreenFrame
            trail={<Crumbs parts={[...trail, { label: product.name }]} />}
            title={product.name}
            description={product.code}
        >
            <div className="space-y-4">
                <dl className="grid grid-cols-2 gap-4 md:grid-cols-4">
                    <Fact label={t('trading.product.code')} value={product.code} />
                    <Fact label={t('trading.product.name')} value={product.name} />
                    <Fact label={t('trading.product.construction')} value={product.construction} />
                    <Fact label={t('trading.product.element')} value={element} />
                </dl>

                <section className="rounded-md border border-line">
                    <header className="border-b border-line px-4 py-2">
                        <h3 className="text-sm font-medium">{t('trading.product.fields')}</h3>
                    </header>
                    <div className="px-4 py-3">
                        <Input
                            type="search"
                            value={query}
                            onChange={(event) => setQuery(event.target.value)}
                            placeholder={t('refdata.records.search')}
                            aria-label={t('trading.product.fields')}
                        />
                    </div>
                    {fields.length === 0 ? (
                        <p className="px-4 py-3 text-sm text-ink-muted">
                            {t('trading.product.noFields')}
                        </p>
                    ) : paged.total === 0 ? (
                        <p className="px-4 py-3 text-sm text-ink-muted">
                            {t('refdata.records.noMatch')}
                        </p>
                    ) : (
                        <div className="overflow-x-auto">
                            <table className="w-full text-left text-sm">
                                <thead>
                                    <tr className="border-b border-line text-xs text-ink-muted">
                                        <th className="px-4 py-2 font-medium">
                                            {t('trading.product.field')}
                                        </th>
                                        <th className="px-4 py-2 font-medium">
                                            {t('trading.product.type')}
                                        </th>
                                        <th className="px-4 py-2 font-medium">
                                            {t('trading.product.default')}
                                        </th>
                                        <th className="px-4 py-2 font-medium">
                                            {t('trading.product.means')}
                                        </th>
                                    </tr>
                                </thead>
                                <tbody>
                                    {paged.page.map((field) => (
                                        <tr
                                            key={`${field.typeName}/${field.name}`}
                                            className="border-b border-line-subtle last:border-b-0 align-top"
                                        >
                                            <td className="px-4 py-2">
                                                <span className="block">{field.label}</span>
                                                <span className="font-mono text-xs text-ink-faint">
                                                    {field.name}
                                                </span>
                                            </td>
                                            <td className="px-4 py-2 text-xs text-ink-muted">
                                                {field.typeName}
                                                {field.isRequired && (
                                                    <Tag tone="muted" small>
                                                        {t('trading.product.required')}
                                                    </Tag>
                                                )}
                                            </td>
                                            <td className="px-4 py-2 text-xs text-ink-muted">
                                                {field.defaultText === '' ? '—' : field.defaultText}
                                            </td>
                                            <td className="px-4 py-2 text-ink-muted">
                                                {meaningOf(field)}
                                            </td>
                                        </tr>
                                    ))}
                                </tbody>
                            </table>
                        </div>
                    )}
                    {paged.total > 0 && (
                        <Pager
                            offset={paged.offset}
                            shown={paged.shown}
                            total={paged.total}
                            pageSize={15}
                            showing={t('trading.product.showing', {
                                first: String(paged.offset + 1),
                                last: String(paged.offset + paged.shown),
                                total: String(paged.total),
                            })}
                            onMove={paged.move}
                        />
                    )}
                </section>

                {inputs.length > 0 && (
                    <section className="rounded-md border border-line">
                        <header className="border-b border-line px-4 py-2">
                            <h3 className="text-sm font-medium">{t('trading.product.inputs')}</h3>
                        </header>
                        <ul>
                            {inputs.map((input) => (
                                <li
                                    key={`${input.scriptName}/${input.name}`}
                                    className="border-b border-line-subtle px-4 py-2 text-sm last:border-b-0"
                                >
                                    <span className="font-mono text-xs text-ink-muted">
                                        {input.name}
                                    </span>
                                    <span className="ml-2">{input.description}</span>
                                    <span className="ml-2 text-xs text-ink-faint">
                                        {input.dataType}
                                        {input.isArray ? '[]' : ''} · {input.scriptName}
                                    </span>
                                </li>
                            ))}
                        </ul>
                    </section>
                )}

                {forms.length > 0 && (
                    <section className="space-y-2">
                        <h3 className="text-sm font-medium">{t('trading.product.forms')}</h3>
                        <div className="flex flex-wrap gap-2">
                            {forms.map((form) => (
                                <Tag key={`${form.kind}/${form.scriptName}`}>
                                    {form.kind === '' ? form.scriptName : form.kind}
                                </Tag>
                            ))}
                        </div>
                    </section>
                )}
            </div>
        </ScreenFrame>
    );
}
