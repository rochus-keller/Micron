#ifndef MILLINKLAYOUT_H
#define MILLINKLAYOUT_H

/*
* Copyright 2026 Rochus Keller <mailto:me@rochus-keller.ch>
*
* This file is part of the Micron language project.
*
* The following is the license that applies to this copy of the
* file. For a license to use the file under conditions
* other than those described here, please email to me@rochus-keller.ch.
*
* GNU General Public License Usage
* This file may be used under the terms of the GNU General Public
* License (GPL) versions 2.0 or 3.0 as published by the Free Software
* Foundation and appearing in the file LICENSE.GPL included in
* the packaging of this file. Please review the following information
* to ensure GNU General Public Licensing requirements will be met:
* http://www.fsf.org/licensing/licenses/info/GPLv2.html and
* http://www.gnu.org/copyleft/gpl.html.
*/

#include <QByteArray>
#include <QList>
#include <QString>
#include <QVector>
#include <QtGlobal>

namespace Mil
{
    class LayoutParser;

    class LinkLayout
    {
    public:
        enum SectionClass {
            NoClass,
            Text,
            Rodata,
            Init,
            Unwind,
            Data,
            Bss
        };

        enum Position {
            NoPosition,
            Start,
            End,
            Load
        };

        struct What
        {
            What();
            int classId;
            QList<QByteArray> patterns;
        };

        struct Region
        {
            Region();
            QByteArray name;
            QByteArray follows;
            quint64 origin;
            quint64 size;
            quint64 align;
            quint32 rights;
            bool hasOrigin;
            int line;
        };

        struct Place
        {
            Place();
            What what;
            QByteArray region;
            QByteArray loadRegion;
            quint64 align;
            quint64 address;
            bool hasAddress;
            int line;
        };

        struct Vectors
        {
            enum ValueKind {
                Word,
                Entry,
                Symbol,
                Position,
                String,
                Bytes,
                Zero
            };

            struct Value
            {
                Value();
                ValueKind kind;
                quint64 number;
                int position;
                QByteArray name;
                QByteArray text;
                QByteArray bytes;
                quint32 offset;
            };

            Vectors();
            QByteArray name;
            QByteArray region;
            QList<Value> values;
            quint64 size;
            int line;
        };

        struct Placement
        {
            enum Kind {
                PlaceStatement,
                VectorsStatement
            };

            Placement();
            Kind kind;
            int index;
        };

        struct Stack
        {
            Stack();
            QByteArray name;
            QByteArray region;
            quint64 size;
            int line;
        };

        struct Symbol
        {
            Symbol();
            QByteArray name;
            QByteArray reference;
            quint64 value;
            int position;
            int line;
        };

        LinkLayout();

        bool parse(const QByteArray& source, QString* error);

        QByteArray entry() const { return d_entry; }
        const QList<Region>& regions() const { return d_regions; }
        const QList<Place>& places() const { return d_places; }
        const QList<Vectors>& vectors() const { return d_vectors; }
        const QList<Placement>& placementOrder() const { return d_placementOrder; }
        const QList<What>& discards() const { return d_discards; }
        const QList<Stack>& stacks() const { return d_stacks; }
        const QList<QByteArray>& heaps() const { return d_heaps; }
        const QList<Symbol>& symbols() const { return d_symbols; }

        static int classId(const QByteArray& name);
        static bool whatMatches(const What& what, const QByteArray& section);
        static bool wildcardMatch(const QByteArray& pattern, const QByteArray& text);
        static bool isPowerOfTwo(quint64 value);

    private:
        friend class LayoutParser;

        bool validate(QString* error) const;
        int regionIndex(const QByteArray& name) const;
        bool followsCycle(int index, QVector<int>& state, QString* error) const;

        QByteArray d_entry;
        QList<Region> d_regions;
        QList<Place> d_places;
        QList<Vectors> d_vectors;
        QList<Placement> d_placementOrder;
        QList<What> d_discards;
        QList<Stack> d_stacks;
        QList<QByteArray> d_heaps;
        QList<Symbol> d_symbols;
    };
}

#endif
