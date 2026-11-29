/**
 * The label rule, as the vault states it.
 *
 * A label key is a word and a label value is a sentence, and the vault counts a
 * value in bytes because that is what its column holds. The dialog asks the same
 * questions before it sends, so these cases hold the two together: a value the
 * dialog accepts is one the vault accepts.
 */
import { describe, expect, it } from 'vitest';
import { MAX_LABEL_VALUE, isLabelKey, isLabelValue } from './vault.js';

describe('a label key', () => {
    it('is a word of lower case letters, digits and the separators a name uses', () => {
        expect(isLabelKey('environment')).toBe(true);
        expect(isLabelKey('kind.api_key')).toBe(true);
        expect(isLabelKey('Environment')).toBe(false);
        expect(isLabelKey('')).toBe(false);
    });
});

describe('a label value', () => {
    it('is one line of printable text', () => {
        expect(isLabelValue('production')).toBe(true);
        expect(isLabelValue('a\nb')).toBe(false);
        expect(isLabelValue('')).toBe(false);
    });

    it('is counted in bytes, because that is what the vault counts', () => {
        // A letter outside ASCII takes two bytes, so 200 of them are 400 bytes
        // and the vault refuses the value the dialog would otherwise accept.
        expect(isLabelValue('é'.repeat(MAX_LABEL_VALUE / 2))).toBe(true);
        expect(isLabelValue('é'.repeat(MAX_LABEL_VALUE / 2 + 1))).toBe(false);
    });
});
