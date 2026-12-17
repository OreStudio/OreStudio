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

/** One product a screen can book, as the catalogue names it. */
export interface ProductSummary {
    readonly code: string;
    readonly name: string;
    readonly construction: string;
}

/** One field of a product's ORE element, with what a person must enter and why. */
export interface ProductField {
    readonly typeName: string;
    readonly name: string;
    readonly label: string;
    readonly help: string;
    readonly description: string;
    readonly valueDomain: string;
    readonly isRequired: boolean;
    readonly defaultText: string;
    readonly format: string;
    readonly xpath: string;
}

/** One input of a script a product's form runs. */
export interface ProductInput {
    readonly scriptName: string;
    readonly name: string;
    readonly dataType: string;
    readonly isArray: boolean;
    readonly valueRule: string;
    readonly description: string;
}

/** One code a script input takes, with the words the form shows for it. */
export interface ProductCode {
    readonly scriptName: string;
    readonly inputName: string;
    readonly code: number;
    readonly label: string;
}

/** One form a product is booked through. */
export interface ProductForm {
    readonly kind: string;
    readonly scriptName: string;
    readonly productTag: string;
}

/** Everything the catalogue states about one product. */
export interface ProductDescription {
    readonly product: ProductSummary;
    readonly element: string;
    readonly fields: readonly ProductField[];
    readonly inputs: readonly ProductInput[];
    readonly codes: readonly ProductCode[];
    readonly forms: readonly ProductForm[];
}

const summarySchema = z.object({
    code: z.string(),
    name: z.string(),
    construction: z.string(),
});

/**
 * The description as the service states it. The fields are snake case because
 * the reply is the service's own JSON, forwarded by the gateway rather than
 * remapped, so the page reads the names the wire carries.
 */
const descriptionSchema = z.object({
    product: summarySchema,
    element: z.string().default(''),
    fields: z.array(
        z.looseObject({
            type_name: z.string().default(''),
            name: z.string().default(''),
            label: z.string().default(''),
            help: z.string().default(''),
            description: z.string().default(''),
            value_domain: z.string().default(''),
            is_required: z.boolean().default(false),
            default_text: z.string().default(''),
            format: z.string().default(''),
            xpath: z.string().default(''),
        }),
    ),
    inputs: z.array(
        z.looseObject({
            script_name: z.string().default(''),
            name: z.string().default(''),
            data_type: z.string().default(''),
            is_array: z.boolean().default(false),
            value_rule: z.string().default(''),
            description: z.string().default(''),
        }),
    ),
    codes: z.array(
        z.looseObject({
            script_name: z.string().default(''),
            input_name: z.string().default(''),
            code: z.number().default(0),
            label: z.string().default(''),
        }),
    ),
    forms: z.array(
        z.looseObject({
            kind: z.string().default(''),
            script_name: z.string().default(''),
            product_tag: z.string().default(''),
        }),
    ),
});

const text = (value: unknown): string =>
    value === null || value === undefined ? '' : String(value);

/**
 * The products a screen can book, and the description of one: the fields of its
 * ORE element, the inputs and codes of the scripts its forms run, and the forms.
 */
export const products = {
    /** Every product the catalogue holds, by code and name. */
    async list(): Promise<readonly ProductSummary[]> {
        const answer = z
            .object({ rows: z.array(z.looseObject({})).default([]) })
            .parse(await request('/api/trading/products', { method: 'GET' }));
        return answer.rows.map((row) => ({
            code: text(row['code']),
            name: text(row['name']),
            construction: text(row['construction']),
        }));
    },

    /** One product's description, or a failure the page draws. */
    async describe(code: string): Promise<ProductDescription> {
        const answer = descriptionSchema.parse(
            await request(`/api/trading/products/${encodeURIComponent(code)}`, { method: 'GET' }),
        );
        return {
            product: answer.product,
            element: answer.element,
            fields: answer.fields.map((field) => ({
                typeName: field.type_name,
                name: field.name,
                label: field.label === '' ? field.name : field.label,
                help: field.help,
                description: field.description,
                valueDomain: field.value_domain,
                isRequired: field.is_required,
                defaultText: field.default_text,
                format: field.format,
                xpath: field.xpath,
            })),
            inputs: answer.inputs.map((input) => ({
                scriptName: input.script_name,
                name: input.name,
                dataType: input.data_type,
                isArray: input.is_array,
                valueRule: input.value_rule,
                description: input.description,
            })),
            codes: answer.codes.map((code) => ({
                scriptName: code.script_name,
                inputName: code.input_name,
                code: code.code,
                label: code.label,
            })),
            forms: answer.forms.map((form) => ({
                kind: form.kind,
                scriptName: form.script_name,
                productTag: form.product_tag,
            })),
        };
    },
};

/** The address of a product's page. */
export const productPath = (code: string): string =>
    `/trading/products/${encodeURIComponent(code)}`;
