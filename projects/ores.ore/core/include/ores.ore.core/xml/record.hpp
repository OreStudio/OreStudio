/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#ifndef ORES_ORE_CORE_XML_RECORD_HPP
#define ORES_ORE_CORE_XML_RECORD_HPP

#include "ores.ore.core/export.hpp"
#include "ores.ore.core/xml/binding.hpp"
#include "ores.utility/decimal/decimal.hpp"
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

namespace ores::ore::domain {
class calendar_names;
}

namespace ores::ore::xml {

/**
 * @brief One record read through its table, by the names the document writes.
 *
 * A projection that reads a document names the elements it takes and says
 * nothing about offsets or presence bits: the table it was handed already
 * describes the record, and the reader asks it. The distinction the codec
 * exists to keep is preserved here -- an element that never arrived is
 * `std::nullopt`, and one that arrived empty is an empty string -- because a
 * projection that cannot tell the two apart cannot write a null column.
 *
 * The reader holds a pointer, so it lives no longer than the record it reads.
 */
class ORES_ORE_CORE_EXPORT record_reader {
public:
    /**
     * @param columns The columns struct of the holder of this record, for a
     * record whose type keeps its alternatives there. Null for any other.
     */
    record_reader(const record_type& type, const void* record, const void* columns = nullptr);

    /**
     * @brief This reader, carrying the calendar names its document is read with.
     *
     * Every child reader inherits them, so a projection translates a calendar
     * through the names its caller loaded rather than through a table of its
     * own. The reader holds a pointer, so the names outlive it.
     */
    auto with_calendars(const domain::calendar_names& names) const -> record_reader;

    /**
     * @brief The calendar names the document is read with.
     *
     * @throws std::runtime_error when the document was read with none, naming
     * the element, so an import that loaded no names refuses rather than storing
     * an ORE name.
     */
    auto calendars() const -> const domain::calendar_names&;

    auto type() const -> const record_type&;

    /// Whether the document states this element or attribute at all.
    auto has(std::string_view name) const -> bool;

    /**
     * @brief Whether the table declares this element or attribute.
     *
     * A record read from a document may state nothing for a member the schema
     * allows it to omit, and a projection asks this before it asks `has`: a
     * holder type that has no slot for an element at all is a different
     * question from one that has the slot and did not fill it.
     */
    auto declares(std::string_view name) const -> bool;

    /// The text of a string element or attribute.
    auto text(std::string_view name) const -> std::optional<std::string>;

    /// The value of an integer element.
    auto integer(std::string_view name) const -> std::optional<std::int64_t>;

    /// The value of a continuous element, which stays binary.
    auto real(std::string_view name) const -> std::optional<double>;

    /// The value of a money or other exact decimal element.
    auto decimal(std::string_view name) const -> std::optional<ores::utility::decimal::decimal>;

    /// The schema's spelling of an enumerated element.
    auto spelling(std::string_view name) const -> std::optional<std::string>;

    /**
     * @brief The value of a boolean element, as the document spelled it.
     *
     * ORE writes a boolean as any of Y, YES, TRUE, True, true or 1, so the
     * reading accepts every spelling the schema allows rather than one.
     */
    auto flag(std::string_view name) const -> std::optional<bool>;

    /**
     * @brief The text an element of a type written as xs:simpleContent carries
     * itself, in the spelling its field states.
     *
     * A numeric text is formatted from the number, so a decimal keeps every
     * digit the document wrote.
     */
    auto own_text() const -> std::optional<std::string>;

    /**
     * @brief The exact decimal the element carries as its own text.
     *
     * A field the table types as a decimal is copied, not formatted and parsed
     * again. A field that holds text is parsed. Nothing is returned when the
     * element has no text of its own, or when the text is not an exact decimal.
     */
    auto own_decimal() const -> std::optional<ores::utility::decimal::decimal>;

    /// A child element the document states, or nothing when it is absent.
    auto child(std::string_view name) const -> std::optional<record_reader>;

    /// Every iteration of a repeated child, in the order the document wrote them.
    auto children(std::string_view name) const -> std::vector<record_reader>;

    /// Every iteration of a repeated leaf, in the order the document wrote them.
    auto values(std::string_view name) const -> std::vector<std::string>;

    /// Every value of a repeated enumerated leaf, in the schema's spelling.
    auto spellings(std::string_view name) const -> std::vector<std::string>;

    /**
     * @brief Every value of a repeated exact-decimal leaf, in document order.
     *
     * A money list such as a barrier's levels is a repeated element whose
     * value is a decimal rather than text, so the text accessor refuses it.
     */
    auto decimals(std::string_view name) const -> std::vector<ores::utility::decimal::decimal>;

    /**
     * @brief Every row an indexed member names, in index order.
     *
     * A table whose member names no arena is refused rather than read at the
     * offset the sentinel would produce.
     */
    auto indexed(std::string_view name) const -> std::vector<record_reader>;

    /**
     * @brief The content the schema does not name, in document order.
     *
     * A type with an xs:any keeps the name and the text of every element the
     * table does not declare.
     */
    auto residuals() const -> std::vector<residual_element>;

private:
    auto descend(const record_type& type,
                 const void* record,
                 const void* columns = nullptr) const -> record_reader;

    const record_type* type_;
    const void* record_;
    const void* columns_;
    const domain::calendar_names* calendars_ = nullptr;
};

/**
 * @brief One record written through its table, by the names the document writes.
 *
 * The writer states the rows it fills, because the emitter writes only the rows
 * whose presence bit is set: a value set without its bit is written nowhere.
 * Every accessor refuses a name its table does not have, so a schema rename
 * stops the export instead of dropping a field from it.
 *
 * An enumerated value is written from the spelling the projection holds, and a
 * spelling the schema does not allow stops with the name of the field. A
 * boolean is written as Y or N, which every ORE schema allows and which reads
 * back as the same flag.
 */
class ORES_ORE_CORE_EXPORT record_writer {
public:
    /**
     * @param columns The columns struct of the holder of this record, for a
     * record whose type keeps its alternatives there. Null for any other.
     */
    record_writer(const record_type& type, void* record, void* columns = nullptr);

    /**
     * @brief This writer, carrying the calendar names its document is written with.
     *
     * Every child writer inherits them. The writer holds a pointer, so the names
     * outlive it.
     */
    auto with_calendars(const domain::calendar_names& names) const -> record_writer;

    /**
     * @brief The calendar names the document is written with.
     *
     * @throws std::runtime_error when the document is written with none, naming
     * the element, so an export that loaded no names refuses rather than writing
     * a platform code ORE cannot read.
     */
    auto calendars() const -> const domain::calendar_names&;

    auto type() const -> const record_type&;

    /// Whether the table declares this element or attribute.
    auto declares(std::string_view name) const -> bool;

    /// States that this row holds a value. Needed before a nested row is filled.
    void state(std::string_view name);

    void set_text(std::string_view name, std::string_view value);
    void set_integer(std::string_view name, std::int64_t value);
    void set_real(std::string_view name, double value);
    void set_decimal(std::string_view name, const ores::utility::decimal::decimal& value);

    /// States the row only when the caller holds a value.
    void set_optional_text(std::string_view name, const std::optional<std::string>& value);

    /// States the row only when the caller holds a value.
    void set_optional_integer(std::string_view name, const std::optional<std::int64_t>& value);

    /// States the row only when the caller holds a value.
    void set_optional_real(std::string_view name, const std::optional<double>& value);

    /// States the row only when the caller holds a value.
    void set_optional_decimal(std::string_view name,
                              const std::optional<ores::utility::decimal::decimal>& value);

    /**
     * @brief States an enumerated element from the spelling the caller holds.
     *
     * @param what Names the enumeration in the refusal, because the field alone
     * says where the value goes and not what it means.
     */
    void set_spelling(std::string_view name, std::string_view value, std::string_view what);

    /// States an enumerated element only when the caller holds a spelling.
    void set_optional_spelling(std::string_view name,
                               const std::optional<std::string>& value,
                               std::string_view what);

    void set_flag(std::string_view name, bool value);

    /// States a flag only when the caller holds one.
    void set_optional_flag(std::string_view name, const std::optional<bool>& value);

    /**
     * @brief States the text an element of a xs:simpleContent type carries
     * itself.
     *
     * A numeric text is parsed as the field's kind, and a text the kind cannot
     * hold stops with the table's name rather than storing a wrong value.
     */
    void set_own_text(std::string_view value);

    /// States a child element and returns the writer over it.
    auto child(std::string_view name) -> record_writer;

    /**
     * @brief The writer over a child element already stated, or nothing when
     * none is.
     *
     * child() states an alternative afresh and refuses a second one, so a
     * writer that adds to a product another writer stated reaches it here.
     */
    auto chosen_child(std::string_view name) -> std::optional<record_writer>;

    /// States a repeated child, appends one iteration and returns its writer.
    auto append(std::string_view name) -> record_writer;

    /// States a repeated leaf and appends one value to it.
    void append_value(std::string_view name, std::string_view value);

    /// States a repeated enumerated leaf and appends one value to it.
    void append_spelling(std::string_view name, std::string_view value, std::string_view what);

    /// States a repeated exact-decimal leaf and appends one value to it.
    void append_decimal(std::string_view name, const ores::utility::decimal::decimal& value);

    /// States an indexed member, appends a row to its arena and returns it.
    auto append_indexed(std::string_view name) -> record_writer;

    /**
     * @brief States content the schema does not name.
     *
     * @throws std::runtime_error when the table has no element that keeps it.
     */
    void append_residual(std::string_view name, std::string_view value);

private:
    const field& field_of(std::string_view name) const;
    void* slot_of(const field& f) const;
    auto
    descend(const record_type& type, void* record, void* columns = nullptr) const -> record_writer;

    const record_type* type_;
    void* record_;
    void* columns_;
    const domain::calendar_names* calendars_ = nullptr;
};

}

#endif
