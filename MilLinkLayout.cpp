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

#include "MilLinkLayout.h"
#include <QHash>
#include <QSet>
#include <QVector>

using namespace Mil;

namespace Mil
{
    enum TokenKind
    {
        EndToken,
        WordToken,
        StringToken,
        NumberToken,
        EqualToken,
        CommaToken
    };

    class LayoutParser
    {
    public:
        LayoutParser(LinkLayout* layout, const QByteArray& source, QString* error);
        bool parse();

    private:
        bool next();
        bool fail(const QString& message, int line = -1);
        bool word(const char* text) const;
        bool takeWord(const char* text);
        bool takeName(QByteArray* name);
        bool takeNumber(quint64* value);
        bool parseWhat(LinkLayout::What* what);
        bool parseMemory();
        bool parsePlace();
        bool parseVectors(int line);
        bool appendVectorValue(LinkLayout::Vectors* vectors,
                               LinkLayout::Vectors::Value* value,
                               quint64 size, int line);
        bool parseDiscard();
        bool parseStack();
        bool parseHeap();
        bool parseSymbol();

        LinkLayout* d_layout;
        QByteArray d_source;
        QString* d_error;
        int d_offset;
        int d_line;
        int d_tokenLine;
        int d_token;
        QByteArray d_text;
    };

    LayoutParser::LayoutParser(LinkLayout* layout, const QByteArray& source, QString* error) :
        d_layout(layout), d_source(source), d_error(error), d_offset(0), d_line(1),
        d_tokenLine(1), d_token(EndToken)
    {
    }

    bool LayoutParser::fail(const QString& message, int line)
    {
        if( d_error )
            *d_error = QString::fromLatin1("layout line %1: %2").arg(line < 0 ? d_tokenLine : line).arg(message);
        return false;
    }

    bool LayoutParser::next()
    {
        d_text.clear();
        while( d_offset < d_source.size() )
        {
            const unsigned char c = (unsigned char)d_source.at(d_offset);
            if( c == '\n' )
            {
                d_line++;
                d_offset++;
            }else if( c == '/' && d_offset + 1 < d_source.size() && d_source.at(d_offset + 1) == '/' )
            {
                d_offset += 2;
                while( d_offset < d_source.size() && d_source.at(d_offset) != '\n' )
                    d_offset++;
            }else if( c >= 0x80 )
                return fail("non-ASCII byte outside comment", d_line);
            else if( c == ' ' || c == '\t' || c == '\r' || c == '\f' || c == '\v' )
                d_offset++;
            else
                break;
        }

        d_tokenLine = d_line;
        if( d_offset >= d_source.size() )
        {
            d_token = EndToken;
            return true;
        }

        const unsigned char c = (unsigned char)d_source.at(d_offset++);
        if( c == '=' )
        {
            d_token = EqualToken;
            return true;
        }
        if( c == ',' )
        {
            d_token = CommaToken;
            return true;
        }
        if( c == '"' )
        {
            while( d_offset < d_source.size() )
            {
                unsigned char ch = (unsigned char)d_source.at(d_offset++);
                if( ch == '"' )
                {
                    d_token = StringToken;
                    return true;
                }
                if( ch >= 0x80 )
                    return fail("non-ASCII byte in string", d_line);
                if( ch == '\\' && d_offset < d_source.size() )
                {
                    ch = (unsigned char)d_source.at(d_offset++);
                    if( ch >= 0x80 )
                        return fail("non-ASCII byte in string", d_line);
                }
                if( ch == '\n' )
                    d_line++;
                d_text += (char)ch;
            }
            return fail("unterminated string");
        }
        if( c >= '0' && c <= '9' )
        {
            d_text += (char)c;
            while( d_offset < d_source.size() )
            {
                const unsigned char ch = (unsigned char)d_source.at(d_offset);
                if( !((ch >= '0' && ch <= '9') || (ch >= 'a' && ch <= 'z') ||
                      (ch >= 'A' && ch <= 'Z')) )
                    break;
                d_text += (char)ch;
                d_offset++;
            }
            d_token = NumberToken;
            return true;
        }
        if( (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
            c == '_' || c == '$' || c == '.' )
        {
            d_text += (char)c;
            while( d_offset < d_source.size() )
            {
                const unsigned char ch = (unsigned char)d_source.at(d_offset);
                if( !((ch >= '0' && ch <= '9') || (ch >= 'a' && ch <= 'z') ||
                      (ch >= 'A' && ch <= 'Z') || ch == '_' || ch == '$' ||
                      ch == '.' || ch == '-') )
                    break;
                d_text += (char)ch;
                d_offset++;
            }
            d_token = WordToken;
            return true;
        }
        return fail("unexpected character");
    }

    bool LayoutParser::word(const char* text) const
    {
        return d_token == WordToken && d_text == text;
    }

    bool LayoutParser::takeWord(const char* text)
    {
        if( !word(text) )
            return fail(QString::fromLatin1("expected %1").arg(text));
        return next();
    }

    bool LayoutParser::takeName(QByteArray* name)
    {
        if( d_token != WordToken && d_token != StringToken )
            return fail("expected a name");
        *name = d_text;
        return next();
    }

    bool LayoutParser::takeNumber(quint64* value)
    {
        if( d_token != NumberToken )
            return fail("expected a number");

        QByteArray text = d_text;
        quint64 multiplier = 1;
        if( !text.isEmpty() )
        {
            const char suffix = text.at(text.size() - 1);
            if( suffix == 'K' || suffix == 'k' )
            {
                multiplier = 1024;
                text.chop(1);
            }else if( suffix == 'M' || suffix == 'm' )
            {
                multiplier = 1024 * 1024;
                text.chop(1);
            }else if( suffix == 'G' || suffix == 'g' )
            {
                multiplier = (quint64)1024 * 1024 * 1024;
                text.chop(1);
            }
        }

        bool ok = false;
        const bool hexadecimal = text.size() >= 2 && text.at(0) == '0' &&
            (text.at(1) == 'x' || text.at(1) == 'X');
        const quint64 number = text.mid(hexadecimal ? 2 : 0)
                .toULongLong(&ok, hexadecimal ? 16 : 10);
        if( !ok || number > ((quint64)-1) / multiplier )
            return fail("invalid number");
        *value = number * multiplier;
        return next();
    }

    bool LayoutParser::parseWhat(LinkLayout::What* what)
    {
        if( d_token != WordToken )
            return fail("expected a section class");
        what->classId = LinkLayout::classId(d_text);
        if( what->classId != LinkLayout::NoClass )
            return next();
        if( !word("section") )
            return fail("unknown section class");
        if( !next() || d_token != StringToken )
            return fail("expected a quoted section pattern");
        do
        {
            what->patterns.append(d_text);
            if( !next() )
                return false;
        }while( d_token == StringToken );
        return true;
    }

    bool LayoutParser::parseMemory()
    {
        LinkLayout::Region region;
        QByteArray originKind;
        QByteArray rights;
        region.line = d_tokenLine;
        if( !takeName(&region.name) || !takeName(&originKind) )
            return false;
        if( originKind == "at" )
        {
            region.hasOrigin = true;
            if( !takeNumber(&region.origin) )
                return false;
        }else if( originKind == "follows" )
        {
            if( !takeName(&region.follows) )
                return false;
            if( word("align") && (!next() || !takeNumber(&region.align)) )
                return false;
        }else
            return fail("expected at or follows");

        if( !takeWord("size") || !takeNumber(&region.size) || !takeName(&rights) )
            return false;
        if( rights == "r" )
            region.rights = 4;
        else if( rights == "rx" )
            region.rights = 5;
        else if( rights == "rw" )
            region.rights = 6;
        else if( rights == "rwx" )
            region.rights = 7;
        else
            return fail("invalid memory rights");
        d_layout->d_regions.append(region);
        return true;
    }

    bool LayoutParser::parsePlace()
    {
        LinkLayout::Place place;
        place.line = d_tokenLine;
        if( !parseWhat(&place.what) || !takeWord("in") || !takeName(&place.region) )
            return false;
        while( word("load") || word("align") || word("at") )
        {
            if( word("load") )
            {
                if( !next() || !takeName(&place.loadRegion) )
                    return false;
            }else if( word("align") )
            {
                if( !next() || !takeNumber(&place.align) )
                    return false;
            }else
            {
                place.hasAddress = true;
                if( !next() || !takeNumber(&place.address) )
                    return false;
            }
        }
        LinkLayout::Placement order;
        order.kind = LinkLayout::Placement::PlaceStatement;
        order.index = d_layout->d_places.size();
        d_layout->d_places.append(place);
        d_layout->d_placementOrder.append(order);
        return true;
    }

    bool LayoutParser::appendVectorValue(LinkLayout::Vectors* vectors,
                                         LinkLayout::Vectors::Value* value,
                                         quint64 size, int line)
    {
        if( (value->kind == LinkLayout::Vectors::Word ||
             value->kind == LinkLayout::Vectors::Entry ||
             value->kind == LinkLayout::Vectors::Symbol ||
             value->kind == LinkLayout::Vectors::Position) &&
            vectors->size % 4 )
            return fail("word value is not aligned to four bytes", line);
        if( vectors->size > 0xffffffffULL ||
            size > 0xffffffffULL - vectors->size )
            return fail("vectors section exceeds ELF32 range", line);
        value->offset = (quint32)vectors->size;
        vectors->values.append(*value);
        vectors->size += size;
        return true;
    }

    bool LayoutParser::parseVectors(int line)
    {
        LinkLayout::Vectors vectors;
        vectors.name = ".vectors";
        vectors.line = line;
        if( d_token == StringToken )
        {
            vectors.name = d_text;
            if( !next() )
                return false;
        }
        if( !takeWord("in") || !takeName(&vectors.region) )
            return false;

        while( true )
        {
            const int valueLine = d_tokenLine;
            LinkLayout::Vectors::Value value;
            quint64 size = 4;
            if( d_token == NumberToken )
            {
                value.kind = LinkLayout::Vectors::Word;
                if( !takeNumber(&value.number) )
                    return false;
                if( value.number > 0xffffffffULL )
                    return fail("word value exceeds 32 bits", valueLine);
            }else if( word("entry") )
            {
                value.kind = LinkLayout::Vectors::Entry;
                if( !next() )
                    return false;
            }else if( word("start") || word("end") || word("load") )
            {
                value.kind = LinkLayout::Vectors::Position;
                value.position = word("start") ? LinkLayout::Start :
                    word("end") ? LinkLayout::End : LinkLayout::Load;
                if( !next() )
                    return false;
                if( word("entry") || word("start") || word("end") ||
                    word("load") || word("bytes") || word("zero") ||
                    word("size") )
                    return fail("expected a non-keyword position name");
                if( !takeName(&value.name) )
                    return false;
            }else if( word("bytes") )
            {
                value.kind = LinkLayout::Vectors::Bytes;
                if( !next() )
                    return false;
                if( d_token != NumberToken )
                    return fail("expected a byte value");
                do
                {
                    const int byteLine = d_tokenLine;
                    quint64 byte = 0;
                    if( !takeNumber(&byte) )
                        return false;
                    if( byte > 255 )
                        return fail("byte value exceeds 255", byteLine);
                    value.bytes.append((char)byte);
                }while( d_token == NumberToken );
                size = value.bytes.size();
            }else if( word("zero") )
            {
                value.kind = LinkLayout::Vectors::Zero;
                if( !next() || !takeNumber(&value.number) )
                    return false;
                size = value.number;
            }else if( d_token == StringToken )
            {
                value.kind = LinkLayout::Vectors::String;
                value.text = d_text;
                if( !next() || !takeWord("size") ||
                    !takeNumber(&value.number) )
                    return false;
                if( (quint64)value.text.size() > value.number )
                    return fail("string exceeds its declared size", valueLine);
                size = value.number;
            }else if( d_token == WordToken && !word("size") )
            {
                value.kind = LinkLayout::Vectors::Symbol;
                value.name = d_text;
                if( !next() )
                    return false;
            }else
                return fail("expected a vectors value");

            if( !appendVectorValue(&vectors, &value, size, valueLine) )
                return false;
            if( d_token != CommaToken )
                break;
            if( !next() )
                return false;
            if( d_token == EndToken )
                return fail("expected a vectors value");
        }

        LinkLayout::Placement order;
        order.kind = LinkLayout::Placement::VectorsStatement;
        order.index = d_layout->d_vectors.size();
        d_layout->d_vectors.append(vectors);
        d_layout->d_placementOrder.append(order);
        return true;
    }

    bool LayoutParser::parseDiscard()
    {
        LinkLayout::What what;
        if( !parseWhat(&what) )
            return false;
        d_layout->d_discards.append(what);
        return true;
    }

    bool LayoutParser::parseStack()
    {
        LinkLayout::Stack stack;
        stack.line = d_tokenLine;
        if( d_token == NumberToken )
        {
            if( !takeNumber(&stack.size) )
                return false;
        }else if( !takeName(&stack.name) || !takeNumber(&stack.size) )
            return false;
        if( !takeWord("in") || !takeName(&stack.region) )
            return false;
        d_layout->d_stacks.append(stack);
        return true;
    }

    bool LayoutParser::parseHeap()
    {
        QByteArray region;
        if( !takeWord("in") || !takeName(&region) )
            return false;
        d_layout->d_heaps.append(region);
        return true;
    }

    bool LayoutParser::parseSymbol()
    {
        LinkLayout::Symbol symbol;
        symbol.line = d_tokenLine;
        if( !takeName(&symbol.name) || d_token != EqualToken )
            return fail("expected =");
        if( !next() )
            return false;
        if( d_token == NumberToken )
        {
            if( !takeNumber(&symbol.value) )
                return false;
        }else
        {
            if( word("start") )
                symbol.position = LinkLayout::Start;
            else if( word("end") )
                symbol.position = LinkLayout::End;
            else if( word("load") )
                symbol.position = LinkLayout::Load;
            else
                return fail("expected a number or section position");
            if( !next() || !takeName(&symbol.reference) )
                return false;
        }
        d_layout->d_symbols.append(symbol);
        return true;
    }

    bool LayoutParser::parse()
    {
        if( !next() )
            return false;
        while( d_token != EndToken )
        {
            if( word("entry") )
            {
                if( !next() || !takeName(&d_layout->d_entry) )
                    return false;
            }else if( word("memory") )
            {
                if( !next() || !parseMemory() )
                    return false;
            }else if( word("place") )
            {
                if( !next() || !parsePlace() )
                    return false;
            }else if( word("vectors") )
            {
                const int line = d_tokenLine;
                if( !next() || !parseVectors(line) )
                    return false;
            }else if( word("discard") )
            {
                if( !next() || !parseDiscard() )
                    return false;
            }else if( word("stack") )
            {
                if( !next() || !parseStack() )
                    return false;
            }else if( word("heap") )
            {
                if( !next() || !parseHeap() )
                    return false;
            }else if( word("symbol") )
            {
                if( !next() || !parseSymbol() )
                    return false;
            }else
                return fail("unknown statement");
        }
        return true;
    }
LinkLayout::What::What() : classId(NoClass)
{
}

LinkLayout::Region::Region() : origin(0), size(0), align(1), rights(0),
    hasOrigin(false), line(1)
{
}

LinkLayout::Place::Place() : align(0), address(0), hasAddress(false), line(1)
{
}

LinkLayout::Vectors::Value::Value() :
    kind(LinkLayout::Vectors::Word), number(0),
    position(LinkLayout::NoPosition), offset(0)
{
}

LinkLayout::Vectors::Vectors() : name(".vectors"), size(0), line(1)
{
}

LinkLayout::Placement::Placement() :
    kind(PlaceStatement), index(-1)
{
}

LinkLayout::Stack::Stack() : size(0), line(1)
{
}

LinkLayout::Symbol::Symbol() : value(0), position(NoPosition), line(1)
{
}

LinkLayout::LinkLayout()
{
}

int LinkLayout::classId(const QByteArray& name)
{
    if( name == "text" ) return Text;
    if( name == "rodata" ) return Rodata;
    if( name == "init" ) return Init;
    if( name == "unwind" ) return Unwind;
    if( name == "data" ) return Data;
    if( name == "bss" ) return Bss;
    return NoClass;
}

bool LinkLayout::wildcardMatch(const QByteArray& pattern, const QByteArray& text)
{
    int p = 0;
    int t = 0;
    int star = -1;
    int match = 0;
    while( t < text.size() )
    {
        if( p < pattern.size() && pattern.at(p) == text.at(t) )
        {
            p++;
            t++;
        }else if( p < pattern.size() && pattern.at(p) == '*' )
        {
            star = p++;
            match = t;
        }else if( star >= 0 )
        {
            p = star + 1;
            t = ++match;
        }else
            return false;
    }
    while( p < pattern.size() && pattern.at(p) == '*' )
        p++;
    return p == pattern.size();
}

bool LinkLayout::whatMatches(const What& what, const QByteArray& section)
{
    if( what.classId != NoClass )
        return false;
    for( int i = 0; i < what.patterns.size(); i++ )
        if( wildcardMatch(what.patterns[i], section) )
            return true;
    return false;
}

bool LinkLayout::isPowerOfTwo(quint64 value)
{
    return value && !(value & (value - 1));
}

int LinkLayout::regionIndex(const QByteArray& name) const
{
    for( int i = 0; i < d_regions.size(); i++ )
        if( d_regions[i].name == name )
            return i;
    return -1;
}

bool LinkLayout::followsCycle(int index, QVector<int>& state, QString* error) const
{
    if( state[index] == 1 )
    {
        if( error )
            *error = QString::fromLatin1("layout line %1: region %2 has a follows cycle")
                    .arg(d_regions[index].line).arg(QString::fromLatin1(d_regions[index].name));
        return true;
    }
    if( state[index] == 2 )
        return false;
    state[index] = 1;
    if( !d_regions[index].follows.isEmpty() )
    {
        const int parent = regionIndex(d_regions[index].follows);
        if( parent >= 0 && followsCycle(parent, state, error) )
            return true;
    }
    state[index] = 2;
    return false;
}

bool LinkLayout::validate(QString* error) const
{
    QSet<QByteArray> names;
    QHash<QByteArray, int> heapsPerRegion;
    QVector<int> state(d_regions.size(), 0);

    if( d_regions.isEmpty() )
    {
        if( error )
            *error = "layout line 1: layout has no memory regions";
        return false;
    }
    for( int i = 0; i < d_regions.size(); i++ )
    {
        const Region& region = d_regions[i];
        if( names.contains(region.name) )
        {
            if( error )
                *error = QString::fromLatin1("layout line %1: duplicate region %2")
                        .arg(region.line).arg(QString::fromLatin1(region.name));
            return false;
        }
        names.insert(region.name);
        if( !region.follows.isEmpty() && !isPowerOfTwo(region.align) )
        {
            if( error )
                *error = QString::fromLatin1("layout line %1: region %2 has invalid alignment")
                        .arg(region.line).arg(QString::fromLatin1(region.name));
            return false;
        }
        if( region.hasOrigin && (region.origin > 0x100000000ULL ||
            region.size > 0x100000000ULL - region.origin) )
        {
            if( error )
                *error = QString::fromLatin1("layout line %1: region %2 ends above 4G")
                        .arg(region.line).arg(QString::fromLatin1(region.name));
            return false;
        }
    }
    for( int i = 0; i < d_regions.size(); i++ )
    {
        if( !d_regions[i].follows.isEmpty() &&
            regionIndex(d_regions[i].follows) < 0 )
        {
            if( error )
                *error = QString::fromLatin1("layout line %1: follows unknown region %2")
                        .arg(d_regions[i].line).arg(QString::fromLatin1(d_regions[i].follows));
            return false;
        }
        if( followsCycle(i, state, error) )
            return false;
    }
    for( int i = 0; i < d_places.size(); i++ )
    {
        const Place& place = d_places[i];
        if( regionIndex(place.region) < 0 )
        {
            if( error )
                *error = QString::fromLatin1("layout line %1: placement refers to unknown region %2")
                        .arg(place.line).arg(QString::fromLatin1(place.region));
            return false;
        }
        if( !place.loadRegion.isEmpty() && regionIndex(place.loadRegion) < 0 )
        {
            if( error )
                *error = QString::fromLatin1("layout line %1: placement refers to unknown load region %2")
                        .arg(place.line).arg(QString::fromLatin1(place.loadRegion));
            return false;
        }
        if( place.what.classId == Bss && !place.loadRegion.isEmpty() )
        {
            if( error )
                *error = QString::fromLatin1("layout line %1: bss cannot have a load region")
                        .arg(place.line);
            return false;
        }
        if( place.align && !isPowerOfTwo(place.align) )
        {
            if( error )
                *error = QString::fromLatin1("layout line %1: placement has invalid alignment")
                        .arg(place.line);
            return false;
        }
    }
    QSet<QByteArray> vectorNames;
    for( int i = 0; i < d_vectors.size(); i++ )
    {
        const Vectors& vectors = d_vectors[i];
        if( regionIndex(vectors.region) < 0 )
        {
            if( error )
                *error = QString::fromLatin1("layout line %1: vectors refer to unknown region %2")
                        .arg(vectors.line).arg(QString::fromLatin1(vectors.region));
            return false;
        }
        if( vectors.name.isEmpty() )
        {
            if( error )
                *error = QString::fromLatin1("layout line %1: vectors section name is empty")
                        .arg(vectors.line);
            return false;
        }
        if( vectorNames.contains(vectors.name) )
        {
            if( error )
                *error = QString::fromLatin1("layout line %1: duplicate vectors section %2")
                        .arg(vectors.line).arg(QString::fromLatin1(vectors.name));
            return false;
        }
        vectorNames.insert(vectors.name);
        for( int p = 0; p < d_places.size(); p++ )
        {
            if( d_places[p].what.classId != NoClass )
                continue;
            for( int n = 0; n < d_places[p].what.patterns.size(); n++ )
            {
                const QByteArray& pattern = d_places[p].what.patterns[n];
                const int star = pattern.indexOf('*');
                const QByteArray outputName = star < 0 ? pattern : pattern.left(star);
                if( outputName == vectors.name )
                {
                    if( error )
                        *error = QString::fromLatin1("layout line %1: vectors section %2 duplicates a placed output name")
                                .arg(vectors.line).arg(QString::fromLatin1(vectors.name));
                    return false;
                }
            }
        }
    }
    for( int i = 0; i < d_stacks.size(); i++ )
    {
        if( regionIndex(d_stacks[i].region) < 0 )
        {
            if( error )
                *error = QString::fromLatin1("layout line %1: stack refers to unknown region %2")
                        .arg(d_stacks[i].line).arg(QString::fromLatin1(d_stacks[i].region));
            return false;
        }
    }
    for( int i = 0; i < d_heaps.size(); i++ )
    {
        const QByteArray& region = d_heaps[i];
        if( regionIndex(region) < 0 )
        {
            if( error )
                *error = QString::fromLatin1("layout line 1: heap refers to unknown region %1")
                        .arg(QString::fromLatin1(region));
            return false;
        }
        heapsPerRegion[region] = heapsPerRegion.value(region) + 1;
        if( heapsPerRegion.value(region) > 1 )
        {
            if( error )
                *error = QString::fromLatin1("layout line 1: more than one heap in region %1")
                        .arg(QString::fromLatin1(region));
            return false;
        }
    }
    return true;
}

bool LinkLayout::parse(const QByteArray& source, QString* error)
{
    d_entry.clear();
    d_regions.clear();
    d_places.clear();
    d_vectors.clear();
    d_placementOrder.clear();
    d_discards.clear();
    d_stacks.clear();
    d_heaps.clear();
    d_symbols.clear();
    if( error )
        error->clear();

    LayoutParser parser(this, source, error);
    if( !parser.parse() )
        return false;
    return validate(error);
}
}

