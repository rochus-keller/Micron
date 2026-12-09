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

#include "MilElfLinker.h"
#include <QFile>
#include <QSet>
#include <QStringList>
#include <QDateTime>
#include <QFileInfo>
#include <QCryptographicHash>
#include <QtDebug>
using namespace Mil;

// ELF Section flags 
#define SHF_WRITE 0x1
#define SHF_ALLOC 0x2
#define SHF_EXECINSTR 0x4
#define SHF_LINK_ORDER 0x80
#define SHF_GROUP 0x200
#define SHT_PROGBITS 1
#define SHT_RELA 4
#define SHT_NOBITS 8
#define SHT_ARM_EXIDX 0x70000001
#define SHT_STRTAB 3
#define STB_GLOBAL 1
#define STB_WEAK 2
#define SHN_ABS 0xFFF1
#define SHN_COMMON 0xFFF2

static quint32 addString(QByteArray& table, const QByteArray& str)
{
    const quint32 index = table.size();
    table.append(str).append('\0');
    return index;
}

static int layoutInputRank(int classId, const QByteArray& name)
{
    if( classId == LinkLayout::Text && name.startsWith(".text.startup") )
        return 0;
    if( classId == LinkLayout::Data && name.startsWith(".sdata") )
        return 0;
    if( classId != LinkLayout::Init )
        return 1;
    if( name.startsWith(".preinit_array") )
        return -2;
    if( name.startsWith(".init_array") )
    {
        const int dot = name.lastIndexOf('.');
        bool ok = false;
        const quint64 priority = dot >= 0 ?
            name.mid(dot + 1).toULongLong(&ok, 10) : 0;
        return ok && priority <= 0x7ffffffdULL ?
            (int)priority : 0x7ffffffe;
    }
    return 0x7ffffffe;
}

static int armTextRank(const QByteArray& name)
{
    const int unlikely = name.indexOf("_unlikely", 6);
    if( name == ".text.unlikely" || name.startsWith(".text.unlikely.") ||
        (name.startsWith(".text.") && unlikely >= 0 &&
         unlikely + 9 == name.size()) )
        return 0;
    if( name == ".text.exit" || name.startsWith(".text.exit.") )
        return 1;
    if( name == ".text.startup" || name.startsWith(".text.startup.") )
        return 2;
    if( name == ".text.hot" || name.startsWith(".text.hot.") )
        return 3;
    if( name.startsWith(".text.sorted.") )
        return 4;
    return 5;
}


ElfLinker::ElfLinker() : d_arch(ElfReader::ArchUnknown), d_baseAddress(0x08048000),
    d_layoutSet(false), d_gotAddr(0), d_gotOffset(0), d_gotSection(-1),
    d_bssSection(-1), d_descriptorSection(-1)
{
}

ElfLinker::~ElfLinker() {
    for (int i = 0; i < d_files.size(); ++i) {
        delete d_files[i]->reader;
        delete d_files[i];
    }
    for (int i = 0; i < d_archives.size(); ++i) {
        delete d_archives[i];
    }
    for( int i = 0; i < d_sections.size(); i++ )
        delete d_sections[i];
}

bool ElfLinker::setLayoutSpec(const QByteArray& spec)
{
    LinkLayout layout;
    QString error;
    d_layoutSet = false;
    if( !layout.parse(spec, &error) )
    {
        d_error = error;
        return false;
    }
    d_layout = layout;
    d_layoutSet = true;
    d_error.clear();
    return true;
}

bool ElfLinker::addFile(const QString& filename) {
    QFile f(filename);
    if (!f.open(QIODevice::ReadOnly)) {
        d_error = "Cannot open file: " + filename;
        return false;
    }
    return addFileFromData(f.readAll(), filename);
}

bool ElfLinker::addFileFromData(const QByteArray& data, const QString& identifier) {
    ElfReader* reader = new ElfReader();
    if (!reader->loadFromData(data)) {
        d_error = "Invalid ELF object: " + identifier + " (" + reader->errorMessage() + ")";
        delete reader;
        return false;
    }

    if (d_arch == ElfReader::ArchUnknown) {
        d_arch = reader->machine();
    } else if (d_arch != reader->machine()) {
        d_error = "Architecture mismatch in " + identifier;
        delete reader;
        return false;
    }

    InputFile* file = new InputFile();
    file->reader = reader;
    file->filename = identifier;
    d_files.append(file);
    return true;
}

bool ElfLinker::addArchive(const QString& filename) {
    QFile f(filename);
    if (!f.open(QIODevice::ReadOnly)) {
        d_error = "Cannot open archive: " + filename;
        return false;
    }
    QByteArray data = f.readAll();
    if (!data.startsWith("!<arch>\n")) {
        d_error = "Not a valid static archive: " + filename;
        return false;
    }

    Archive* arc = new Archive();
    arc->filename = filename;
    arc->data = data;

    // First file in GNU/SysV archives is usually the symbol index '/'
    const char* ptr = data.constData() + 8;
    if (qstrncmp(ptr, "/", 1) == 0 || qstrncmp(ptr, "//", 2) == 0) {
        int size = QByteArray(ptr + 48, 10).trimmed().toInt();
        const char* symData = ptr + 60; // Skip 60-byte header
        
        quint32 numSyms = readBE32(symData);
        const char* offsets = symData + 4;
        const char* strings = symData + 4 + (numSyms * 4);

        for (quint32 i = 0; i < numSyms; ++i) {
            quint32 offset = readBE32(offsets + (i * 4));
            arc->symbolOffsets[QByteArray(strings)].append(offset);
            strings += qstrlen(strings) + 1; // Advance past null terminator
        }
    }
    d_archives.append(arc);
    return true;
}

bool ElfLinker::extractFromArchives() {
    bool extractedNew = false;
    do {
        extractedNew = false;
        // Gather undefined and weak-only symbols
        QHash<QByteArray, bool> undefined;   // truly undefined (shndx==0)
        QHash<QByteArray, bool> weakOnly;    // defined only as weak, no strong def yet
        QSet<QByteArray> strongDefined;      // has a strong (global) definition

        for (int i = 0; i < d_files.size(); ++i) {
            QList<ElfReader::Symbol> syms = d_files[i]->reader->symbols();
            for (int s = 0; s < syms.size(); ++s) {
                const ElfReader::Symbol& sym = syms[s];
                if (sym.name.isEmpty())
                    continue;
                if (sym.shndx == 0) {
                    if (!strongDefined.contains(sym.name))
                        undefined[sym.name] = true;
                } else if (sym.binding == STB_GLOBAL) {
                    strongDefined.insert(sym.name);
                    undefined.remove(sym.name);
                    weakOnly.remove(sym.name);
                } else if (sym.binding == STB_WEAK && sym.shndx != 0) {
                    if (!strongDefined.contains(sym.name)) {
                        weakOnly[sym.name] = true;
                        undefined.remove(sym.name);
                    }
                }
            }
        }

        // Search archives for undefined symbols
        QHashIterator<QByteArray, bool> it(undefined);
        while (it.hasNext()) {
            it.next();
            if (!extractArchiveSymbol(it.key(), &extractedNew))
                return false;
        }

        // Search archives for strong overrides of weak-only symbols
        QHashIterator<QByteArray, bool> wit(weakOnly);
        while (wit.hasNext()) {
            wit.next();
            if (!extractArchiveSymbol(wit.key(), &extractedNew))
                return false;
        }
    } while (extractedNew);

    return true;
}

bool ElfLinker::extractArchiveSymbol(const QByteArray& symName, bool* extractedNew)
{
    for( int a = 0; a < d_archives.size(); ++a )
    {
        Archive* arc = d_archives[a];
        if( !arc->symbolOffsets.contains(symName) )
            continue;
        const QList<quint32>& offsets = arc->symbolOffsets[symName];
        for( int j = 0; j < offsets.size(); ++j )
        {
            const quint32 offset = offsets[j];
            if( arc->extractedMembers.contains(offset) )
                continue;
            arc->extractedMembers.insert(offset);
            const char* header = arc->data.constData() + offset;
            const int size = QByteArray(header + 48, 10).trimmed().toInt();
            const QByteArray objData(header + 60, size);
            if( !addFileFromData(objData, arc->filename + "(" + symName + ")") )
                return false;
            *extractedNew = true;
            return true;
        }
    }
    return true;
}

QList<QByteArray> ElfLinker::referencingFunctions(InputFile* file, const QByteArray& name)
{
    // the relocations which use the symbol point into a section, whose function symbol
    // whose range covers the relocation is the referencing procedure
    const QList<ElfReader::Symbol> syms = file->reader->symbols();
    int idx = -1;
    for (int s = 0; s < syms.size(); ++s) {
        if (syms[s].name == name && syms[s].shndx == 0) {
            idx = s;
            break;
        }
    }
    QList<QByteArray> res;
    if (idx < 0)
        return res;
    QSet<QByteArray> found;
    foreach (const ElfReader::Relocation& r, file->reader->relocations()) {
        if ((int)r.symbolIdx != idx)
            continue;
        QByteArray fn;
        quint32 best = 0;
        foreach (const ElfReader::Symbol& s, syms) {
            if (s.type != 2 /*STT_FUNC*/ || s.shndx != r.targetSection || s.name.isEmpty())
                continue;
            if (r.offset < s.value || (s.size && r.offset >= s.value + s.size))
                continue;
            if (fn.isEmpty() || s.value >= best) {
                fn = s.name; // the innermost function which starts before the relocation
                best = s.value;
            }
        }
        if (!fn.isEmpty() && !found.contains(fn)) {
            found.insert(fn);
            res << fn;
        }
    }
    return res;
}

quint64 ElfLinker::alignTo(quint64 val, quint64 align)
{
    if( align <= 1 )
        return val;
    return (val + align - 1) & ~(align - 1);
}

void ElfLinker::clearLinkState()
{
    for( int i = 0; i < d_sections.size(); i++ )
        delete d_sections[i];
    d_sections.clear();
    d_regions.clear();
    d_globalSymbols.clear();
    d_layoutSymbols.clear();
    d_debugSecs.clear();
    d_debugMap.clear();
    d_got.clear();
    d_gotEntries.clear();
    d_gotAddr = 0;
    d_gotOffset = 0;
    d_gotSection = -1;
    d_bssSection = -1;
    d_descriptorSection = -1;
    d_movtPatched.clear();
    for( int i = 0; i < d_files.size(); i++ )
    {
        d_files[i]->secBucket.clear();
        d_files[i]->secDebug.clear();
        d_files[i]->secDiscarded.clear();
        d_files[i]->secOffset.clear();
        d_files[i]->symAddr.clear();
        d_files[i]->commonBssOffset.clear();
    }
}

int ElfLinker::addOutputSection(const QByteArray& name, quint32 type, quint32 flags)
{
    OutputSection* section = new OutputSection();
    section->name = name;
    section->type = type;
    section->flags = flags;
    section->align = 1;
    section->size = 0;
    section->address = 0;
    section->loadAddress = 0;
    section->fileOffset = 0;
    section->memorySize = 0;
    section->region = -1;
    section->loadRegion = -1;
    section->classId = LinkLayout::NoClass;
    section->hasLoad = false;
    section->hasAddress = false;
    section->layoutStack = false;
    section->layoutHeap = false;
    section->synthetic = false;
    section->vectorsIndex = -1;
    d_sections.append(section);
    return d_sections.size() - 1;
}

int ElfLinker::findOutputSection(const QByteArray& name, int region) const
{
    for( int i = 0; i < d_sections.size(); i++ )
        if( d_sections[i]->name == name &&
            (region == -2 || d_sections[i]->region == region) )
            return i;
    return -1;
}

QByteArray* ElfLinker::sectionData(int section)
{
    if( section < 0 || section >= d_sections.size() )
        return 0;
    return &d_sections[section]->data;
}

quint64 ElfLinker::sectionAddress(int section) const
{
    if( section < 0 || section >= d_sections.size() )
        return 0;
    return d_sections[section]->address;
}

bool ElfLinker::appendInputSection(InputFile* file, int sec, int output, quint64 align)
{
    if( output < 0 || output >= d_sections.size() )
        return false;
    OutputSection* section = d_sections[output];
    const quint64 off = alignTo(section->size, align);
    file->secBucket[sec] = output;
    file->secOffset[sec] = off;
    if( section->type == SHT_NOBITS )
    {
        section->size = off + file->reader->sectionSize(sec);
        section->memorySize = section->size;
    }else
    {
        if( off > 0x7fffffff || off + file->reader->sectionSize(sec) > 0x7fffffff )
        {
            d_error = "output section is too large";
            return false;
        }
        section->data.append(QByteArray((int)(off - section->data.size()), '\0'));
        section->data.append(file->reader->sectionData(sec));
        section->size = section->data.size();
        section->memorySize = section->size;
    }
    if( section->align < align )
        section->align = align;
    return true;
}

quint64 ElfLinker::armExidxKey(const InputRef& ref) const
{
    const InputFile* file = d_files[ref.file];
    const QList<ElfReader::Relocation> rels = file->reader->relocations();
    const QList<ElfReader::Symbol> syms = file->reader->symbols();
    for( int r = 0; r < rels.size(); r++ )
    {
        const ElfReader::Relocation& rel = rels[r];
        if( rel.targetSection != (quint32)ref.section || rel.type != 42 ||
            rel.offset != 0 || rel.symbolIdx >= (quint32)syms.size() )
            continue;
        qint32 addend = rel.addend;
        if( file->reader->sectionType(rel.section) != SHT_RELA )
        {
            const QByteArray data = file->reader->sectionData(ref.section);
            if( rel.offset + 4 <= (quint32)data.size() )
            {
                const quint32 encoded = readLE32(
                    (const quint8*)data.constData() + rel.offset) & 0x7fffffff;
                addend = (encoded & 0x40000000) ?
                    (qint32)(encoded | 0x80000000) : (qint32)encoded;
            }
        }
        ElfReader::Symbol symbol = syms[rel.symbolIdx];
        const InputFile* symbolFile = file;
        if( symbol.binding != 0 && !symbol.name.isEmpty() )
        {
            bool found = false;
            for( int f = 0; f < d_files.size(); f++ )
            {
                const QList<ElfReader::Symbol> globals = d_files[f]->reader->symbols();
                for( int s = 0; s < globals.size(); s++ )
                {
                    if( globals[s].name != symbol.name ||
                        globals[s].shndx == 0 || globals[s].binding == 0 )
                        continue;
                    if( !found || globals[s].binding == STB_GLOBAL )
                    {
                        symbol = globals[s];
                        symbolFile = d_files[f];
                        found = true;
                    }
                    if( globals[s].binding == STB_GLOBAL )
                        break;
                }
            }
        }
        if( symbol.shndx > 0 && symbol.shndx < (quint32)symbolFile->secBucket.size() )
        {
            const int output = symbolFile->secBucket[symbol.shndx];
            if( output >= 0 )
                return (symbolFile->secOffset[symbol.shndx] + symbol.value +
                        addend) & ~1ULL;
        }else if( symbol.shndx == SHN_ABS )
            return (symbol.value + addend) & ~1ULL;
        return (quint64)-1;
    }
    return (quint64)-1;
}

void ElfLinker::sortArmExidx()
{
    if( d_arch != ElfReader::ArchARM )
        return;
    for( int i = 0; i < d_sections.size(); i++ )
    {
        OutputSection* out = d_sections[i];
        if( out->name != ".ARM.exidx" )
            continue;
        for( int x = 1; x < out->inputs.size(); x++ )
        {
            const InputRef ref = out->inputs[x];
            const quint64 key = armExidxKey(ref);
            int j = x;
            while( j > 0 && armExidxKey(out->inputs[j - 1]) > key )
            {
                out->inputs[j] = out->inputs[j - 1];
                j--;
            }
            out->inputs[j] = ref;
        }
        QByteArray data;
        quint64 size = 0;
        for( int x = 0; x < out->inputs.size(); x++ )
        {
            const InputRef ref = out->inputs[x];
            InputFile* file = d_files[ref.file];
            const quint64 align = qMax((quint64)1,
                (quint64)file->reader->sectionAlignment(ref.section));
            size = alignTo(size, align);
            file->secOffset[ref.section] = size;
            data.append(QByteArray((int)(size - data.size()), '\0'));
            data.append(file->reader->sectionData(ref.section));
            size += file->reader->sectionSize(ref.section);
        }
        out->data = data;
        out->size = size;
        out->memorySize = size;
    }
}

int ElfLinker::classForSection(const QByteArray& name, quint32 flags, quint32 type,
                               ElfReader::Architecture arch)
{
    const bool write = (flags & SHF_WRITE) != 0;
    const bool alloc = (flags & SHF_ALLOC) != 0;
    if( arch == ElfReader::ArchARM &&
        (name.startsWith(".ARM.extab") || name.startsWith(".ARM.exidx")) )
        return LinkLayout::Unwind;
    if( name == ".eh_frame" || name == ".eh_frame_hdr" ||
        name.startsWith(".gcc_except_table") )
        return LinkLayout::Unwind;
    if( name.startsWith(".preinit_array") || name.startsWith(".init_array") ||
        name.startsWith(".fini_array") || name.startsWith(".ctors") ||
        name.startsWith(".dtors") )
        return LinkLayout::Init;
    if( name.startsWith(".text") || name.startsWith(".gnu.linkonce.t.") ||
        name == ".init" || name == ".fini" || (flags & SHF_EXECINSTR) )
        return LinkLayout::Text;
    if( name.startsWith(".rodata") || name.startsWith(".srodata") ||
        name.startsWith(".gnu.linkonce.r.") )
        return LinkLayout::Rodata;
    if( name.startsWith(".sbss") || name.startsWith(".bss") ||
        (type == SHT_NOBITS && write) )
        return LinkLayout::Bss;
    if( name.startsWith(".sdata") || name.startsWith(".data") ||
        name.startsWith(".gnu.linkonce.d.") || name.startsWith(".got") ||
        name.startsWith(".data.rel.ro") || write )
        return LinkLayout::Data;
    return alloc ? LinkLayout::Rodata : LinkLayout::NoClass;
}

QByteArray ElfLinker::outputNameForClass(int classId, const QByteArray& name,
                                         ElfReader::Architecture arch)
{
    switch( classId )
    {
    case LinkLayout::Text: return ".text";
    case LinkLayout::Rodata: return ".rodata";
    case LinkLayout::Init:
        return name.startsWith(".preinit_array") ? ".preinit_array" :
            (name.startsWith(".fini_array") || name.startsWith(".dtors"))
            ? ".fini_array" : ".init_array";
    case LinkLayout::Unwind:
        if( arch == ElfReader::ArchARM && name.startsWith(".ARM.extab") )
            return ".ARM.extab";
        if( arch == ElfReader::ArchARM && name.startsWith(".ARM.exidx") )
            return ".ARM.exidx";
        if( name == ".eh_frame_hdr" )
            return ".eh_frame_hdr";
        if( name.startsWith(".gcc_except_table") )
            return ".gcc_except_table";
        return ".eh_frame";
    case LinkLayout::Data:
        return name.startsWith(".got") ? ".got" : ".data";
    case LinkLayout::Bss: return ".bss";
    default: return name;
    }
}

bool ElfLinker::prepareLayoutSections(const QString& outPath)
{
    const QList<LinkLayout::Region>& layouts = d_layout.regions();
    const QList<LinkLayout::Place>& places = d_layout.places();
    const QList<LinkLayout::Vectors>& vectors = d_layout.vectors();
    const QList<LinkLayout::Placement>& placementOrder = d_layout.placementOrder();
    const QList<LinkLayout::What>& discards = d_layout.discards();
    bool hasDescriptor = false;
    bool wantsDescriptor = false;
    bool hasCommon = false;

    if( !vectors.isEmpty() && d_arch != ElfReader::ArchX86 &&
        d_arch != ElfReader::ArchARM && d_arch != ElfReader::ArchRISCV )
    {
        d_error = "vectors require a 32-bit target";
        return false;
    }
    for( int i = 0; i < vectors.size(); i++ )
        if( vectors[i].name == ".rodata_desc" )
            hasDescriptor = true;

    for( int i = 0; i < layouts.size(); i++ )
    {
        RegionState region;
        region.name = layouts[i].name;
        region.base = layouts[i].hasOrigin ? layouts[i].origin : 0;
        region.size = layouts[i].size;
        region.align = layouts[i].align;
        region.cursor = 0;
        region.loadCursor = 0;
        region.rights = layouts[i].rights;
        region.follows = -1;
        region.resolving = false;
        region.resolved = false;
        d_regions.append(region);
    }
    for( int i = 0; i < layouts.size(); i++ )
    {
        if( !layouts[i].follows.isEmpty() )
            for( int j = 0; j < d_regions.size(); j++ )
                if( d_regions[j].name == layouts[i].follows )
                    d_regions[i].follows = j;
    }

    for( int i = 0; i < d_files.size(); i++ )
    {
        InputFile* file = d_files[i];
        const QList<ElfReader::Symbol> symbols = file->reader->symbols();
        for( int s = 0; s < symbols.size(); s++ )
            if( symbols[s].shndx == SHN_COMMON )
                hasCommon = true;
        const int secCount = file->reader->sectionCount();
        file->secBucket.fill(-1, secCount);
        file->secDebug.fill(-1, secCount);
        file->secDiscarded.fill(0, secCount);
        file->secOffset.fill(0, secCount);
        for( int sec = 1; sec < secCount; sec++ )
        {
            const quint32 type = file->reader->sectionType(sec);
            const quint32 flags = file->reader->sectionFlags(sec);
            const QByteArray name = file->reader->sectionName(sec);
            for( int d = 0; d < discards.size(); d++ )
            {
                if( (discards[d].classId != LinkLayout::NoClass &&
                     classForSection(name, flags, type, d_arch) == discards[d].classId) ||
                    LinkLayout::whatMatches(discards[d], name) )
                {
                    file->secDiscarded[sec] = 1;
                    break;
                }
            }
            if( name == ".rodata_desc" && !file->secDiscarded[sec] )
                hasDescriptor = true;
        }
    }

    for( int item = 0; item < placementOrder.size(); item++ )
    {
        const LinkLayout::Placement& ordered = placementOrder[item];
        if( ordered.kind == LinkLayout::Placement::VectorsStatement )
        {
            const LinkLayout::Vectors& vector = vectors[ordered.index];
            int region = -1;
            for( int i = 0; i < d_regions.size(); i++ )
                if( d_regions[i].name == vector.region )
                    region = i;
            const int output = addOutputSection(vector.name, SHT_PROGBITS, SHF_ALLOC);
            OutputSection* out = d_sections[output];
            out->region = region;
            out->align = 4;
            out->size = vector.size;
            out->memorySize = vector.size;
            out->synthetic = true;
            out->vectorsIndex = ordered.index;
            continue;
        }
        const int p = ordered.index;
        const LinkLayout::Place& place = places[p];
        int region = -1;
        int loadRegion = -1;
        for( int i = 0; i < d_regions.size(); i++ )
        {
            if( d_regions[i].name == place.region )
                region = i;
            if( d_regions[i].name == place.loadRegion )
                loadRegion = i;
        }
        for( int i = 0; i < d_files.size(); i++ )
        {
            InputFile* file = d_files[i];
            for( int sec = 1; sec < file->reader->sectionCount(); sec++ )
            {
                if( file->secDiscarded[sec] || file->secBucket[sec] >= 0 )
                    continue;
                const QByteArray name = file->reader->sectionName(sec);
                const quint32 flags = file->reader->sectionFlags(sec);
                const quint32 type = file->reader->sectionType(sec);
                if( type == 17 || !(flags & SHF_ALLOC) )
                    continue;
                const int classId = classForSection(name, flags, type, d_arch);
                int customOwner = -1;
                for( int n = 0; n < places.size(); n++ )
                    if( places[n].what.classId == LinkLayout::NoClass &&
                        LinkLayout::whatMatches(places[n].what, name) )
                    {
                        customOwner = n;
                        break;
                    }
                QByteArray outputName;
                if( place.what.classId != LinkLayout::NoClass )
                {
                    if( !(flags & SHF_ALLOC) || customOwner >= 0 ||
                        classId != place.what.classId )
                        continue;
                    outputName = outputNameForClass(classId, name, d_arch);
                }else
                {
                    if( customOwner != p )
                        continue;
                    for( int n = 0; n < place.what.patterns.size(); n++ )
                    {
                        const QByteArray& pattern = place.what.patterns[n];
                        if( !LinkLayout::wildcardMatch(pattern, name) )
                            continue;
                        const int star = pattern.indexOf('*');
                        outputName = star < 0 ? pattern : pattern.left(star);
                        break;
                    }
                    if( outputName.isEmpty() )
                        continue;
                }

                int output = -1;
                for( int n = 0; n < d_sections.size(); n++ )
                    if( d_sections[n]->name == outputName &&
                        d_sections[n]->region == region &&
                        d_sections[n]->classId == place.what.classId )
                    {
                        output = n;
                        break;
                    }
                if( output < 0 )
                {
                    quint32 outFlags = place.what.classId == LinkLayout::NoClass ?
                        0 : SHF_ALLOC;
                    quint32 outType = type == SHT_NOBITS ||
                        type == SHT_ARM_EXIDX ? type : SHT_PROGBITS;
                    if( place.what.classId == LinkLayout::Text )
                        outFlags |= SHF_EXECINSTR;
                    if( place.what.classId == LinkLayout::Data ||
                        place.what.classId == LinkLayout::Bss ||
                        place.what.classId == LinkLayout::Init )
                        outFlags |= SHF_WRITE;
                    output = addOutputSection(outputName, outType, outFlags);
                    OutputSection* out = d_sections[output];
                    out->region = region;
                    out->loadRegion = loadRegion;
                    out->hasLoad = !place.loadRegion.isEmpty();
                    out->classId = place.what.classId;
                    if( place.hasAddress )
                    {
                        out->address = place.address;
                        out->hasAddress = true;
                    }
                }

                OutputSection* out = d_sections[output];
                if( type == SHT_NOBITS )
                    out->type = SHT_NOBITS;
                else if( type == SHT_ARM_EXIDX )
                {
                    out->type = type;
                    out->flags |= SHF_LINK_ORDER;
                }
                out->flags |= file->reader->sectionFlags(sec) & ~SHF_GROUP;
                const quint64 align = file->reader->sectionAlignment(sec);
                if( out->align < align )
                    out->align = align;
                if( out->align < place.align )
                    out->align = place.align;
                InputRef ref;
                ref.file = i;
                ref.section = sec;
                out->inputs.append(ref);
                file->secBucket[sec] = output;
                if( place.what.classId == LinkLayout::Bss )
                    d_bssSection = output;
                if( name == ".rodata_desc" )
                    d_descriptorSection = output;
            }
        }
        if( hasCommon && place.what.classId == LinkLayout::Bss && d_bssSection < 0 )
        {
            d_bssSection = addOutputSection(".bss", SHT_NOBITS, SHF_ALLOC | SHF_WRITE);
            OutputSection* out = d_sections[d_bssSection];
            out->region = region;
            out->classId = LinkLayout::Bss;
            out->hasAddress = place.hasAddress;
            out->address = place.address;
            out->align = qMax((quint64)4, place.align);
        }
        if( !hasDescriptor && place.what.classId == LinkLayout::NoClass )
        {
            for( int n = 0; n < place.what.patterns.size(); n++ )
                if( LinkLayout::wildcardMatch(place.what.patterns[n], ".rodata_desc") )
                    wantsDescriptor = true;
            if( wantsDescriptor && d_descriptorSection < 0 )
            {
                OutputSection* out = 0;
                int output = findOutputSection(".rodata_desc", region);
                if( output < 0 )
                {
                    output = addOutputSection(".rodata_desc", SHT_PROGBITS, SHF_ALLOC);
                    out = d_sections[output];
                    out->region = region;
                    out->loadRegion = loadRegion;
                    out->hasLoad = !place.loadRegion.isEmpty();
                    out->classId = LinkLayout::NoClass;
                    out->align = 4;
                    out->data = generateEspAppDescriptor(outPath);
                    out->size = out->data.size();
                    out->memorySize = out->size;
                    out->synthetic = true;
                }
                d_descriptorSection = output;
            }
        }
    }

    if( d_arch == ElfReader::ArchARM )
        for( int i = 0; i < d_files.size(); i++ )
        {
            InputFile* file = d_files[i];
            for( int sec = 1; sec < file->reader->sectionCount(); sec++ )
            {
                if( file->reader->sectionType(sec) != SHT_ARM_EXIDX ||
                    !(file->reader->sectionFlags(sec) & SHF_LINK_ORDER) )
                    continue;
                const quint32 link = file->reader->sectionLink(sec);
                if( link == 0 || link >= (quint32)file->secBucket.size() ||
                    (!file->secDiscarded[link] &&
                     file->reader->sectionSize(link) != 0 &&
                     file->secBucket[link] >= 0) )
                    continue;
                file->secDiscarded[sec] = 1;
                const int output = file->secBucket[sec];
                if( output >= 0 )
                    for( int x = d_sections[output]->inputs.size() - 1;
                         x >= 0; x-- )
                        if( d_sections[output]->inputs[x].file == i &&
                            d_sections[output]->inputs[x].section == sec )
                            d_sections[output]->inputs.removeAt(x);
                file->secBucket[sec] = -1;
            }
        }

    for( int i = 0; i < d_files.size(); i++ )
    {
        InputFile* file = d_files[i];
        for( int sec = 1; sec < file->reader->sectionCount(); sec++ )
        {
            if( file->secDiscarded[sec] || file->secBucket[sec] >= 0 )
                continue;
            const quint32 flags = file->reader->sectionFlags(sec);
            const quint32 type = file->reader->sectionType(sec);
            const QByteArray name = file->reader->sectionName(sec);
            if( !(flags & SHF_ALLOC) )
            {
                if( name != ".note.GNU-stack" && type != 2 && type != 3 &&
                    type != 4 && type != 9 && type != 17 )
                {
                    int dbg = d_debugMap.value(name, -1);
                    if( dbg < 0 )
                    {
                        DebugSection section;
                        section.name = name;
                        section.type = type;
                        section.align = 1;
                        d_debugMap.insert(name, d_debugSecs.size());
                        d_debugSecs.append(section);
                        dbg = d_debugSecs.size() - 1;
                    }
                    const quint64 align = qMax((quint64)1,
                        (quint64)file->reader->sectionAlignment(sec));
                    const quint64 offset = alignTo(d_debugSecs[dbg].data.size(), align);
                    d_debugSecs[dbg].data.append(QByteArray((int)(offset -
                        d_debugSecs[dbg].data.size()), '\0'));
                    file->secDebug[sec] = dbg;
                    file->secOffset[sec] = offset;
                    d_debugSecs[dbg].data.append(file->reader->sectionData(sec));
                    if( d_debugSecs[dbg].align < align )
                        d_debugSecs[dbg].align = align;
                }
                continue;
            }
            int owner = -1;
            for( int p = 0; p < places.size(); p++ )
                if( places[p].what.classId == LinkLayout::NoClass &&
                    LinkLayout::whatMatches(places[p].what, name) )
                {
                    owner = p;
                    break;
                }
            const int classId = classForSection(name, flags, file->reader->sectionType(sec), d_arch);
            if( owner >= 0 )
                d_error = QString::fromLatin1("unplaced alloc input section %1(%2)")
                        .arg(file->filename).arg(QString::fromLatin1(name));
            else
            {
                const char* className = classId == LinkLayout::Text ? "text" :
                    classId == LinkLayout::Rodata ? "rodata" :
                    classId == LinkLayout::Init ? "init" :
                    classId == LinkLayout::Unwind ? "unwind" :
                    classId == LinkLayout::Data ? "data" : "bss";
                d_error = QString::fromLatin1("no placement for class %1: %2(%3)")
                        .arg(className).arg(file->filename).arg(QString::fromLatin1(name));
            }
            return false;
        }
    }

    for( int i = 0; i < d_layout.stacks().size(); i++ )
    {
        const LinkLayout::Stack& stack = d_layout.stacks()[i];
        int region = -1;
        for( int n = 0; n < d_regions.size(); n++ )
            if( d_regions[n].name == stack.region )
                region = n;
        const QByteArray name = stack.name.isEmpty() ? ".stack" :
            QByteArray(".stack.") + stack.name;
        const int output = addOutputSection(name, SHT_NOBITS, SHF_ALLOC | SHF_WRITE);
        OutputSection* out = d_sections[output];
        out->region = region;
        out->align = 16;
        out->size = alignTo(stack.size, 16);
        out->memorySize = out->size;
        out->layoutStack = true;
    }
    for( int i = 0; i < d_layout.heaps().size(); i++ )
    {
        int region = -1;
        for( int n = 0; n < d_regions.size(); n++ )
            if( d_regions[n].name == d_layout.heaps()[i] )
                region = n;
        const int output = addOutputSection(".heap", SHT_NOBITS, SHF_ALLOC | SHF_WRITE);
        OutputSection* out = d_sections[output];
        out->region = region;
        out->align = 16;
        out->layoutHeap = true;
    }

    if( hasCommon && d_bssSection < 0 )
    {
        d_error = "no placement for class bss: COMMON";
        return false;
    }

    for( int i = 0; i < d_sections.size(); i++ )
        if( d_sections[i]->name == ".got" )
        {
            d_gotSection = i;
            break;
        }
    if( !d_got.isEmpty() )
    {
        int dataPlace = -1;
        int region = -1;
        for( int i = 0; i < places.size(); i++ )
            if( places[i].what.classId == LinkLayout::Data )
            {
                dataPlace = i;
                for( int r = 0; r < d_regions.size(); r++ )
                    if( d_regions[r].name == places[i].region )
                        region = r;
                break;
            }
        if( dataPlace < 0 )
        {
            d_error = "no placement for class data: GOT";
            return false;
        }
        int got = -1;
        for( int i = 0; i < d_sections.size(); i++ )
            if( d_sections[i]->name == ".got" )
            {
                got = i;
                break;
            }
        if( got < 0 )
        {
            OutputSection* section = new OutputSection();
            section->name = ".got";
            section->data = d_got;
            section->type = SHT_PROGBITS;
            section->flags = SHF_ALLOC | SHF_WRITE;
            section->align = 4;
            section->size = d_got.size();
            section->address = 0;
            section->loadAddress = 0;
            section->fileOffset = 0;
            section->memorySize = section->size;
            section->region = region;
            section->loadRegion = -1;
            section->classId = LinkLayout::Data;
            section->hasLoad = !places[dataPlace].loadRegion.isEmpty();
            section->hasAddress = places[dataPlace].hasAddress;
            section->address = places[dataPlace].address;
            section->align = qMax(section->align, places[dataPlace].align);
            section->loadRegion = -1;
            for( int r = 0; r < d_regions.size(); r++ )
                if( d_regions[r].name == places[dataPlace].loadRegion )
                    section->loadRegion = r;
            section->layoutStack = false;
            section->layoutHeap = false;
            section->synthetic = true;
            section->vectorsIndex = -1;
            int insertAt = d_sections.size();
            for( int i = 0; i < d_sections.size(); i++ )
                if( d_sections[i]->classId == LinkLayout::Bss )
                {
                    insertAt = i;
                    break;
                }
            d_sections.insert(insertAt, section);
            if( d_bssSection >= insertAt )
                d_bssSection++;
            if( d_descriptorSection >= insertAt )
                d_descriptorSection++;
            for( int i = 0; i < d_files.size(); i++ )
                for( int s = 0; s < d_files[i]->secBucket.size(); s++ )
                    if( d_files[i]->secBucket[s] >= insertAt )
                        d_files[i]->secBucket[s]++;
            got = insertAt;
            d_gotOffset = 0;
        }
        d_gotSection = got;
    }

    for( int i = 0; i < d_sections.size(); i++ )
    {
        const OutputSection* vectorsSection = d_sections[i];
        if( vectorsSection->vectorsIndex < 0 )
            continue;
        for( int n = 0; n < d_sections.size(); n++ )
            if( n != i && d_sections[n]->name == vectorsSection->name )
            {
                d_error = QString::fromLatin1(
                    "vectors section %1 duplicates output section %1")
                        .arg(QString::fromLatin1(vectorsSection->name));
                return false;
            }
    }

    if( d_arch == ElfReader::ArchARM )
    {
        for( int i = 0; i < d_sections.size(); i++ )
        {
            OutputSection* out = d_sections[i];
            if( out->name != ".text" )
                continue;
            for( int x = 1; x < out->inputs.size(); x++ )
            {
                const InputRef ref = out->inputs[x];
                const QByteArray name =
                    d_files[ref.file]->reader->sectionName(ref.section);
                const int rank = armTextRank(name);
                int j = x;
                while( j > 0 )
                {
                    const InputRef prev = out->inputs[j - 1];
                    const QByteArray prevName =
                        d_files[prev.file]->reader->sectionName(prev.section);
                    const int prevRank = armTextRank(prevName);
                    if( prevRank < rank ||
                        (prevRank == rank &&
                         (rank != 4 || prevName < name)) )
                        break;
                    out->inputs[j] = prev;
                    j--;
                }
                out->inputs[j] = ref;
            }
        }
    }

    for( int i = 0; i < d_sections.size(); i++ )
    {
        OutputSection* out = d_sections[i];
        for( int x = 1; x < out->inputs.size(); x++ )
        {
            const InputRef ref = out->inputs[x];
            const QByteArray name = d_files[ref.file]->reader->sectionName(ref.section);
            const int rank = layoutInputRank(out->classId, name);
            int j = x;
            while( j > 0 )
            {
                const InputRef prev = out->inputs[j - 1];
                const QByteArray prevName = d_files[prev.file]->reader->sectionName(prev.section);
                const int prevRank = layoutInputRank(out->classId, prevName);
                if( prevRank <= rank )
                    break;
                out->inputs[j] = prev;
                j--;
            }
            out->inputs[j] = ref;
        }

        quint64 size = out->size;
        for( int x = 0; x < out->inputs.size(); x++ )
        {
            const InputRef ref = out->inputs[x];
            InputFile* file = d_files[ref.file];
            const quint64 align = qMax((quint64)1,
                (quint64)file->reader->sectionAlignment(ref.section));
            size = alignTo(size, align);
            file->secOffset[ref.section] = size;
            const quint64 secSize = file->reader->sectionSize(ref.section);
            if( file->reader->sectionType(ref.section) != SHT_NOBITS )
            {
                if( size + secSize > 0x7fffffff )
                {
                    d_error = "output section is too large";
                    return false;
                }
                out->data.append(QByteArray((int)(size - out->data.size()), '\0'));
                out->data.append(file->reader->sectionData(ref.section));
            }
            size += secSize;
        }
        if( out->inputs.isEmpty() && out->synthetic &&
            out->vectorsIndex < 0 )
            size = out->data.size();
        out->size = size;
        out->memorySize = size;
    }
    sortArmExidx();
    if( d_gotSection >= 0 && d_sections[d_gotSection]->inputs.size() )
    {
        OutputSection* got = d_sections[d_gotSection];
        d_gotOffset = alignTo(got->size, 4);
        got->data.append(QByteArray((int)(d_gotOffset - got->data.size()), '\0'));
        got->data.append(d_got);
        got->size = got->data.size();
        got->memorySize = got->size;
    }
    const int ehFrame = findOutputSection(".eh_frame");
    if( ehFrame >= 0 && !d_sections[ehFrame]->inputs.isEmpty() )
    {
        d_sections[ehFrame]->data.append(QByteArray(4, '\0'));
        d_sections[ehFrame]->size += 4;
        d_sections[ehFrame]->memorySize += 4;
    }
    return true;
}

bool ElfLinker::allocateCommonSymbols()
{
    if( d_bssSection < 0 )
        return true;
    QHash<QByteArray, quint64> offsets;
    OutputSection* bss = d_sections[d_bssSection];
    quint64 size = bss->size;
    for( int i = 0; i < d_files.size(); i++ )
    {
        InputFile* file = d_files[i];
        const QList<ElfReader::Symbol> syms = file->reader->symbols();
        for( int s = 0; s < syms.size(); s++ )
        {
            const ElfReader::Symbol& sym = syms[s];
            if( sym.shndx != SHN_COMMON )
                continue;
            if( !offsets.contains(sym.name) )
            {
                const quint64 align = sym.value ? sym.value : 4;
                size = alignTo(size, align);
                offsets.insert(sym.name, size);
                size += sym.size;
            }
            file->commonBssOffset.insert(s, offsets.value(sym.name));
        }
    }
    bss->size = size;
    bss->memorySize = size;
    return true;
}

bool ElfLinker::resolveRegion(int index)
{
    return placeRegion(index);
}

bool ElfLinker::placeLayoutSections()
{
    for( int i = 0; i < d_regions.size(); i++ )
        if( !resolveRegion(i) )
            return false;
    return checkLayoutOverlaps();
}

bool ElfLinker::placeRegion(int index)
{
    if( index < 0 || index >= d_regions.size() )
        return false;
    RegionState& region = d_regions[index];
    if( region.resolved )
        return true;
    if( region.resolving )
    {
        d_error = QString::fromLatin1("region %1 has a follows cycle")
                .arg(QString::fromLatin1(region.name));
        return false;
    }
    region.resolving = true;
    if( region.follows >= 0 )
    {
        if( !placeRegion(region.follows) )
            return false;
        RegionState& follows = d_regions[region.follows];
        region.base = alignTo(follows.base + follows.cursor, region.align);
    }
    if( region.base > 0x100000000ULL ||
        region.size > 0x100000000ULL - region.base )
    {
        d_error = QString::fromLatin1("region %1 ends above 4G")
                .arg(QString::fromLatin1(region.name));
        return false;
    }
    region.cursor = 0;
    region.loadCursor = 0;

    for( int i = 0; i < d_sections.size(); i++ )
    {
        OutputSection* section = d_sections[i];
        if( section->region != index || section->layoutStack || section->layoutHeap )
            continue;
        const quint64 align = section->align ? section->align : 1;
        const quint64 expected = alignTo(region.base + region.cursor, align);
        quint64 address = section->hasAddress ? section->address : expected;
        if( section->hasAddress && address < expected )
        {
            d_error = QString::fromLatin1("region %1 section %2 overflows by 0x%3")
                    .arg(QString::fromLatin1(region.name))
                    .arg(QString::fromLatin1(section->name))
                    .arg(QString::number(expected - address, 16));
            return false;
        }
        if( address & (align - 1) )
        {
            d_error = QString::fromLatin1("region %1 section %2 fixed address is not aligned")
                    .arg(QString::fromLatin1(region.name))
                    .arg(QString::fromLatin1(section->name));
            return false;
        }
        const quint64 end = address + section->size;
        if( end < address || address < region.base ||
            end - region.base > region.size ||
            end > 0x100000000ULL )
        {
            quint64 amount = end < address ? (quint64)-1 :
                end - (region.base + region.size);
            d_error = QString::fromLatin1("region %1 section %2 overflows by 0x%3")
                    .arg(QString::fromLatin1(region.name))
                    .arg(QString::fromLatin1(section->name))
                    .arg(QString::number(amount, 16));
            return false;
        }
        section->address = address;
        section->memorySize = section->size;
        if( section->hasLoad )
        {
            const int loadIdx = section->loadRegion < 0 ? index : section->loadRegion;
            if( loadIdx != index && !placeRegion(loadIdx) )
                return false;
            RegionState& load = d_regions[loadIdx];
            const quint64 loadAddress = alignTo(load.base + load.loadCursor, align);
            if( section->size > load.size ||
                loadAddress < load.base ||
                loadAddress - load.base > load.size - section->size )
            {
                const quint64 amount = section->size > load.size ?
                    section->size - load.size :
                    loadAddress + section->size - (load.base + load.size);
                d_error = QString::fromLatin1("region %1 section %2 overflows by 0x%3")
                        .arg(QString::fromLatin1(load.name))
                        .arg(QString::fromLatin1(section->name))
                        .arg(QString::number(amount, 16));
                return false;
            }
            section->loadAddress = loadAddress;
            load.loadCursor = loadAddress - load.base + section->size;
        }else
        {
            section->loadAddress = address;
            const quint64 loadEnd = address - region.base + section->size;
            if( region.loadCursor < loadEnd )
                region.loadCursor = loadEnd;
        }
        region.cursor = end - region.base;
    }
    if( region.loadCursor < region.cursor )
        region.loadCursor = region.cursor;

    quint64 stackBytes = 0;
    for( int i = 0; i < d_sections.size(); i++ )
    {
        OutputSection* stack = d_sections[i];
        if( stack->region != index || !stack->layoutStack )
            continue;
        if( stack->size > region.size - stackBytes )
        {
            const quint64 amount = stack->size - (region.size - stackBytes);
            d_error = QString::fromLatin1("region %1 section %2 overflows by 0x%3")
                    .arg(QString::fromLatin1(region.name))
                    .arg(QString::fromLatin1(stack->name))
                    .arg(QString::number(amount, 16));
            return false;
        }
        stackBytes += stack->size;
        stack->address = region.base + region.size - stackBytes;
        stack->loadAddress = stack->address;
        if( stack->address < region.base + region.cursor )
        {
            const quint64 amount = region.base + region.cursor - stack->address;
            d_error = QString::fromLatin1("region %1 section %2 overflows by 0x%3")
                    .arg(QString::fromLatin1(region.name))
                    .arg(QString::fromLatin1(stack->name))
                    .arg(QString::number(amount, 16));
            return false;
        }
    }
    for( int i = 0; i < d_sections.size(); i++ )
    {
        OutputSection* heap = d_sections[i];
        if( heap->region != index || !heap->layoutHeap )
            continue;
        const quint64 start = region.base + region.cursor;
        const quint64 end = region.base + region.size - stackBytes;
        if( end < start )
        {
            const quint64 amount = start - end;
            d_error = QString::fromLatin1("region %1 section .heap overflows by 0x%2")
                    .arg(QString::fromLatin1(region.name))
                    .arg(QString::number(amount, 16));
            return false;
        }
        heap->address = start;
        heap->loadAddress = start;
        heap->size = end - start;
        heap->memorySize = heap->size;
        region.cursor = end - region.base;
    }
    if( stackBytes )
        region.cursor = region.size;
    region.resolving = false;
    region.resolved = true;
    return true;
}

bool ElfLinker::checkLayoutOverlaps()
{
    for( int i = 0; i < d_regions.size(); i++ )
    {
        const RegionState& a = d_regions[i];
        const quint64 aSize = a.cursor;
        if( !aSize )
            continue;
        for( int j = i + 1; j < d_regions.size(); j++ )
        {
            const RegionState& b = d_regions[j];
            const quint64 bSize = b.cursor;
            if( !bSize )
                continue;
            if( a.base < b.base + bSize && b.base < a.base + aSize )
            {
                d_error = QString::fromLatin1("regions %1 and %2 overlap")
                        .arg(QString::fromLatin1(a.name))
                        .arg(QString::fromLatin1(b.name));
                return false;
            }
        }
    }
    for( int i = 0; i < d_sections.size(); i++ )
    {
        const OutputSection* a = d_sections[i];
        if( !(a->flags & SHF_ALLOC) || a->type == SHT_NOBITS || !a->size )
            continue;
        for( int j = i + 1; j < d_sections.size(); j++ )
        {
            const OutputSection* b = d_sections[j];
            if( !(b->flags & SHF_ALLOC) || b->type == SHT_NOBITS || !b->size )
                continue;
            if( a->loadAddress < b->loadAddress + b->size &&
                b->loadAddress < a->loadAddress + a->size )
            {
                d_error = QString::fromLatin1("region %1 section %2 overlaps section %3")
                        .arg(a->region >= 0 ? QString::fromLatin1(d_regions[a->region].name) : QString())
                        .arg(QString::fromLatin1(a->name))
                        .arg(QString::fromLatin1(b->name));
                return false;
            }
        }
    }
    return true;
}

bool ElfLinker::defineSymbol(const QByteArray& name, quint64 value, bool layoutSymbol)
{
    if( layoutSymbol )
    {
        if( d_layoutSymbols.contains(name) )
        {
            if( d_layoutSymbols.value(name) == value )
                return true;
            d_error = QString::fromLatin1("layout symbol %1 conflicts with another layout symbol")
                    .arg(QString::fromLatin1(name));
            return false;
        }
        for( int i = 0; i < d_files.size(); i++ )
        {
            const QList<ElfReader::Symbol> syms = d_files[i]->reader->symbols();
            for( int s = 0; s < syms.size(); s++ )
                if( syms[s].name == name && syms[s].shndx != 0 )
                {
                    d_error = QString::fromLatin1("layout symbol %1 conflicts with an input symbol")
                            .arg(QString::fromLatin1(name));
                    return false;
                }
        }
        d_layoutSymbols.insert(name, value);
        d_globalSymbols.insert(name, value);
        return true;
    }
    if( !d_globalSymbols.contains(name) )
        d_globalSymbols.insert(name, value);
    return true;
}

bool ElfLinker::resolveLayoutPosition(const QByteArray& reference, int position, quint64* value) const
{
    int region = -1;
    for( int i = 0; i < d_regions.size(); i++ )
        if( d_regions[i].name == reference )
            region = i;
    if( region >= 0 )
    {
        *value = position == LinkLayout::Start ? d_regions[region].base :
            position == LinkLayout::End ?
                d_regions[region].base + d_regions[region].cursor :
                d_regions[region].base;
        return true;
    }

    const int classId = LinkLayout::classId(reference);
    int output = -1;
    if( classId != LinkLayout::NoClass )
    {
        for( int n = 0; n < d_sections.size(); n++ )
            if( d_sections[n]->classId == classId )
            {
                output = n;
                break;
            }
        if( output < 0 )
            return false;
        quint64 start = d_sections[output]->address;
        quint64 end = start + d_sections[output]->size;
        for( int n = output + 1; n < d_sections.size(); n++ )
            if( d_sections[n]->classId == classId )
            {
                if( d_sections[n]->address < start )
                    start = d_sections[n]->address;
                if( d_sections[n]->address + d_sections[n]->size > end )
                    end = d_sections[n]->address + d_sections[n]->size;
            }
        *value = position == LinkLayout::Start ? start :
            position == LinkLayout::End ? end : d_sections[output]->loadAddress;
        return true;
    }

    output = findOutputSection(reference);
    if( output < 0 )
        for( int n = 0; n < d_sections.size(); n++ )
            if( d_sections[n]->layoutStack &&
                (reference == d_sections[n]->name ||
                 (reference == "stack" && d_sections[n]->name == ".stack") ||
                 reference == d_sections[n]->name.mid(7)) )
            {
                output = n;
                break;
            }
    if( output < 0 && (reference == "heap" || reference == ".heap") )
        for( int n = 0; n < d_sections.size(); n++ )
            if( d_sections[n]->layoutHeap )
            {
                output = n;
                break;
            }
    if( output < 0 )
        return false;

    const OutputSection* section = d_sections[output];
    *value = position == LinkLayout::Start ? section->address :
        position == LinkLayout::End ?
            section->address + section->size : section->loadAddress;
    return true;
}

bool ElfLinker::defineLayoutSymbols()
{
    for( int i = 0; i < d_regions.size(); i++ )
    {
        const RegionState& region = d_regions[i];
        const QByteArray prefix = "__" + region.name;
        if( !defineSymbol(prefix + "_start", region.base, true) ||
            !defineSymbol(prefix + "_end", region.base + region.cursor, true) ||
            !defineSymbol(prefix + "_load", region.base, true) ||
            !defineSymbol(prefix + "_size", region.cursor, true) )
            return false;
    }
    for( int c = LinkLayout::Text; c <= LinkLayout::Bss; c++ )
    {
        bool found = false;
        quint64 start = 0;
        quint64 end = 0;
        quint64 load = 0;
        for( int i = 0; i < d_sections.size(); i++ )
        {
            const OutputSection* section = d_sections[i];
            if( section->classId != c || section->region < 0 )
                continue;
            if( !found || section->address < start )
                start = section->address;
            if( !found || section->address + section->size > end )
                end = section->address + section->size;
            if( !found )
                load = section->loadAddress;
            found = true;
        }
        if( found )
        {
            const char* name = c == LinkLayout::Text ? "text" :
                c == LinkLayout::Rodata ? "rodata" :
                c == LinkLayout::Init ? "init" :
                c == LinkLayout::Unwind ? "unwind" :
                c == LinkLayout::Data ? "data" : "bss";
            const QByteArray prefix = "__" + QByteArray(name);
            if( !defineSymbol(prefix + "_start", start, true) ||
                !defineSymbol(prefix + "_end", end, true) ||
                !defineSymbol(prefix + "_load", load, true) ||
                !defineSymbol(prefix + "_size", end - start, true) )
                return false;
        }
    }
    for( int i = 0; i < d_sections.size(); i++ )
    {
        const OutputSection* section = d_sections[i];
        if( !(section->flags & SHF_ALLOC) || section->region < 0 ||
            section->classId || section->layoutStack || section->layoutHeap )
            continue;
        QByteArray name = section->name;
        if( name.startsWith(".") )
            name.remove(0, 1);
        name.replace('.', '_');
        if( name.contains('*') )
            name = name.left(name.indexOf('*'));
        const QByteArray prefix = "__" + name;
        if( !defineSymbol(prefix + "_start", section->address, true) ||
            !defineSymbol(prefix + "_end", section->address + section->size, true) ||
            !defineSymbol(prefix + "_load", section->loadAddress, true) ||
            !defineSymbol(prefix + "_size", section->size, true) )
            return false;
    }
    for( int i = 0; i < d_sections.size(); i++ )
    {
        const OutputSection* section = d_sections[i];
        if( !section->layoutStack || section->region < 0 )
            continue;
        QByteArray root = section->name == ".stack" ? QByteArray() :
            section->name.mid(QByteArray(".stack.").size());
        const QByteArray prefix = root.isEmpty() ? "__stack" :
            QByteArray("__") + root + "_stack";
        if( !defineSymbol(prefix + "_bottom", section->address, true) ||
            !defineSymbol(prefix + "_top", section->address + section->size, true) )
            return false;
    }
    for( int i = 0; i < d_sections.size(); i++ )
    {
        const OutputSection* section = d_sections[i];
        if( !section->layoutHeap )
            continue;
        if( !defineSymbol("__heap_start", section->address, true) ||
            !defineSymbol("__heap_end", section->address + section->size, true) ||
            !defineSymbol("__heap_load", section->loadAddress, true) ||
            !defineSymbol("__heap_size", section->size, true) )
            return false;
    }

    const char* aliases[][3] = {
        { ".preinit_array", "__preinit_array_start", "__preinit_array_end" },
        { ".init_array", "__init_array_start", "__init_array_end" },
        { ".fini_array", "__fini_array_start", "__fini_array_end" },
        { ".ARM.exidx", "__exidx_start", "__exidx_end" }
    };
    for( int a = 0; a < 4; a++ )
    {
        const int sectionIndex = findOutputSection(aliases[a][0]);
        if( sectionIndex >= 0 )
        {
            const OutputSection* section = d_sections[sectionIndex];
            if( !defineSymbol(aliases[a][1], section->address, true) ||
                !defineSymbol(aliases[a][2], section->address + section->size, true) )
                return false;
        }
    }
    int section = findOutputSection(".eh_frame");
    if( section >= 0 &&
        !defineSymbol("__EH_FRAME_BEGIN__", d_sections[section]->address, true) )
        return false;
    section = findOutputSection(".data");
    if( section >= 0 )
    {
        if( !defineSymbol("__sdata_start", d_sections[section]->address, true) )
            return false;
        if( d_arch == ElfReader::ArchRISCV &&
            !defineSymbol("__global_pointer$", d_sections[section]->address + 0x800, true) )
            return false;
    }

    const QList<LinkLayout::Symbol>& symbols = d_layout.symbols();
    for( int i = 0; i < symbols.size(); i++ )
    {
        const LinkLayout::Symbol& symbol = symbols[i];
        quint64 value = symbol.value;
        const QByteArray& ref = symbol.reference;
        const bool found = symbol.position == LinkLayout::NoPosition ||
            resolveLayoutPosition(ref, symbol.position, &value);
        if( !found )
        {
            d_error = QString::fromLatin1("layout symbol %1 refers to unknown %2")
                    .arg(QString::fromLatin1(symbol.name))
                    .arg(QString::fromLatin1(ref));
            return false;
        }
        if( !defineSymbol(symbol.name, value, true) )
            return false;
    }
    return true;
}

bool ElfLinker::resolveSymbols()
{
    for( int i = 0; i < d_files.size(); i++ )
    {
        InputFile* file = d_files[i];
        const QList<ElfReader::Symbol> syms = file->reader->symbols();
        file->symAddr.fill(0, syms.size());
        for( int s = 0; s < syms.size(); s++ )
        {
            const ElfReader::Symbol& sym = syms[s];
            if( sym.shndx == SHN_ABS )
            {
                file->symAddr[s] = sym.value;
                if( (sym.binding == STB_GLOBAL || sym.binding == STB_WEAK) &&
                    !sym.name.isEmpty() &&
                    (!d_globalSymbols.contains(sym.name) || sym.binding == STB_GLOBAL) )
                    d_globalSymbols[sym.name] = sym.value;
            }else if( sym.shndx == SHN_COMMON )
            {
                const quint64 address = sectionAddress(d_bssSection) +
                    file->commonBssOffset.value(s);
                file->symAddr[s] = address;
                if( (sym.binding == STB_GLOBAL || sym.binding == STB_WEAK) &&
                    !sym.name.isEmpty() &&
                    (!d_globalSymbols.contains(sym.name) || sym.binding == STB_GLOBAL) )
                    d_globalSymbols[sym.name] = address;
            }else if( sym.shndx != 0 && sym.shndx < file->secBucket.size() )
            {
                if( file->secDiscarded[sym.shndx] )
                    continue;
                const int output = file->secBucket[sym.shndx];
                if( output >= 0 )
                    file->symAddr[s] = sectionAddress(output) +
                        file->secOffset[sym.shndx] + sym.value;
                else if( file->secDebug[sym.shndx] >= 0 )
                    file->symAddr[s] = file->secOffset[sym.shndx] + sym.value;
                if( (sym.binding == STB_GLOBAL || sym.binding == STB_WEAK) &&
                    !sym.name.isEmpty() &&
                    (!d_globalSymbols.contains(sym.name) || sym.binding == STB_GLOBAL) )
                    d_globalSymbols[sym.name] = file->symAddr[s];
            }
        }
    }

    if( d_layoutSet && !defineLayoutSymbols() )
        return false;

    const quint64 dataAddr = d_layoutSet ?
        sectionAddress(findOutputSection(".data")) :
        sectionAddress(d_sections.size() > 2 ? 2 : -1);
    if( !defineSymbol("_GLOBAL_OFFSET_TABLE_", d_gotAddr ? d_gotAddr : dataAddr) )
        return false;
    if( !d_layoutSet && !defineSymbol("__ehdr_start", d_baseAddress) )
        return false;
    if( !defineSymbol("_DYNAMIC", 0) ||
        !defineSymbol("__init_array_start", 0) ||
        !defineSymbol("__init_array_end", 0) ||
        !defineSymbol("__fini_array_start", 0) ||
        !defineSymbol("__fini_array_end", 0) ||
        !defineSymbol("__preinit_array_start", 0) ||
        !defineSymbol("__preinit_array_end", 0) ||
        !defineSymbol("_init", 0) || !defineSymbol("_fini", 0) )
        return false;
    if( !d_layoutSet )
        defineSymbol("__heap_end", sectionAddress(d_bssSection) +
                     d_sections[d_bssSection]->size);
    else if( d_layout.heaps().isEmpty() )
    {
        quint64 bssEnd = 0;
        bool foundBss = false;
        for( int i = 0; i < d_sections.size(); i++ )
            if( d_sections[i]->classId == LinkLayout::Bss )
            {
                bssEnd = d_sections[i]->address + d_sections[i]->size;
                foundBss = true;
            }
        if( foundBss )
            defineSymbol("__heap_end", bssEnd);
    }

    QMap<QByteArray, QSet<int> > missing;
    for( int i = 0; i < d_files.size(); i++ )
    {
        InputFile* file = d_files[i];
        const QList<ElfReader::Symbol> syms = file->reader->symbols();
        for( int s = 0; s < syms.size(); s++ )
        {
            const ElfReader::Symbol& sym = syms[s];
            if( sym.name.isEmpty() )
                continue;
            if( sym.shndx == 0 )
            {
                if( d_globalSymbols.contains(sym.name) )
                    file->symAddr[s] = d_globalSymbols.value(sym.name);
                else
                {
                    if( d_layoutSet )
                    {
                        const QList<ElfReader::Relocation> rels =
                            file->reader->relocations();
                        bool keptReference = false;
                        for( int r = 0; r < rels.size(); r++ )
                            if( rels[r].symbolIdx == (quint32)s &&
                                rels[r].targetSection <
                                    (quint32)file->secBucket.size() &&
                                !file->secDiscarded[rels[r].targetSection] &&
                                (file->secBucket[rels[r].targetSection] >= 0 ||
                                 file->secDebug[rels[r].targetSection] >= 0) )
                                keptReference = true;
                        if( keptReference )
                            for( int f = 0; f < d_files.size(); f++ )
                            {
                                const QList<ElfReader::Symbol> definitions =
                                    d_files[f]->reader->symbols();
                                for( int n = 0; n < definitions.size(); n++ )
                                    if( definitions[n].name == sym.name &&
                                        definitions[n].shndx > 0 &&
                                        definitions[n].shndx <
                                            (quint16)d_files[f]->secDiscarded.size() &&
                                        d_files[f]->secDiscarded[
                                            definitions[n].shndx] )
                                    {
                                        d_error = QString::fromLatin1(
                                            "relocation in %1 references symbol %2 in discarded section")
                                            .arg(file->filename)
                                            .arg(QString::fromLatin1(sym.name));
                                        return false;
                                    }
                            }
                    }
                    missing[sym.name].insert(i);
                }
            }else if( sym.binding == STB_WEAK && d_globalSymbols.contains(sym.name) )
                file->symAddr[s] = d_globalSymbols.value(sym.name);
        }
    }
    if( !missing.isEmpty() )
    {
        QStringList names;
        QMap<QByteArray, QSet<int> >::const_iterator m;
        for( m = missing.begin(); m != missing.end(); ++m )
        {
            QStringList where;
            foreach( int i, m.value() )
                foreach( const QByteArray& f, referencingFunctions(d_files[i], m.key()) )
                    where << QFileInfo(d_files[i]->filename).fileName() +
                        "!" + QString::fromUtf8(f);
            where.sort();
            if( where.isEmpty() )
                names << QString::fromUtf8(m.key());
            else
                names << QString::fromUtf8(m.key()) + ", referenced by " + where.join(", ");
        }
        d_error = "Undefined references:\n  " + names.join("\n  ");
        return false;
    }
    return true;
}

bool ElfLinker::link(const QString& outPath) {
    if( d_layoutSet )
        return linkLayout(outPath);
    if (!extractFromArchives())
        return false;

    clearLinkState();
    addOutputSection(".text", SHT_PROGBITS, SHF_ALLOC | SHF_EXECINSTR);
    addOutputSection(".rodata", SHT_PROGBITS, SHF_ALLOC);
    addOutputSection(".data", SHT_PROGBITS, SHF_ALLOC | SHF_WRITE);
    d_bssSection = addOutputSection(".bss", SHT_NOBITS, SHF_ALLOC | SHF_WRITE);
    for( int i = 0; i < d_sections.size(); i++ )
        d_sections[i]->align = 4;
    d_sections[0]->data.clear();
    d_sections[1]->data.clear();
    d_sections[2]->data.clear();
    d_sections[3]->size = 0;
    d_globalSymbols.clear();
    d_debugSecs.clear(); d_debugMap.clear();

    // Merge sections & compute sizes
    for (int i = 0; i < d_files.size(); ++i) {
        InputFile* file = d_files[i];
        const int secCount = file->reader->sectionCount();
        file->secBucket.fill(-1, secCount);
        file->secDebug.fill(-1, secCount);
        file->secDiscarded.fill(0, secCount);
        file->secOffset.fill(0, secCount);

        for (int sec = 1; sec < secCount; ++sec) {
            const quint32 flags = file->reader->sectionFlags(sec);
            const quint32 type = file->reader->sectionType(sec);
            const QByteArray name = file->reader->sectionName(sec);

            if (!(flags & SHF_ALLOC)) {
                // Collect DWARF debug sections (e.g., .debug_info, .debug_line)
                if (name.startsWith(".debug_") || name.startsWith(".zdebug_") || name.startsWith(".line")) {
                    int dbgIdx = d_debugMap.value(name, d_debugSecs.size());
                    if (dbgIdx == d_debugSecs.size()) {
                        d_debugMap[name] = dbgIdx;
                        DebugSection section;
                        section.name = name;
                        section.type = SHT_PROGBITS;
                        section.align = 1;
                        d_debugSecs.append(section);
                    }
                    file->secOffset[sec] = d_debugSecs[dbgIdx].data.size();
                    d_debugSecs[dbgIdx].data.append(file->reader->sectionData(sec));
                    file->secDebug[sec] = dbgIdx;
                }
                continue;
            }

            if (name == ".text" || (flags & SHF_EXECINSTR)) {
                file->secOffset[sec] = alignTo(d_sections[0]->data.size(), 4);
                d_sections[0]->data.append(QByteArray(file->secOffset[sec] - d_sections[0]->data.size(), '\0'));
                d_sections[0]->data.append(file->reader->sectionData(sec));
                file->secBucket[sec] = 0;
            } else if (type == SHT_PROGBITS && !(flags & SHF_WRITE)) {
                file->secOffset[sec] = alignTo(d_sections[1]->data.size(), 4);
                d_sections[1]->data.append(QByteArray(file->secOffset[sec] - d_sections[1]->data.size(), '\0'));
                d_sections[1]->data.append(file->reader->sectionData(sec));
                file->secBucket[sec] = 1;
            } else if (type == SHT_PROGBITS && (flags & SHF_WRITE)) {
                file->secOffset[sec] = alignTo(d_sections[2]->data.size(), 4);
                d_sections[2]->data.append(QByteArray(file->secOffset[sec] - d_sections[2]->data.size(), '\0'));
                d_sections[2]->data.append(file->reader->sectionData(sec));
                file->secBucket[sec] = 2;
            } else if (type == SHT_NOBITS) {
                quint32 secSize = 0;
                QList<ElfReader::Symbol> syms = file->reader->symbols();
                for (int s = 0; s < syms.size(); ++s) {
                    if (syms[s].shndx == sec && (syms[s].value + syms[s].size > secSize))
                        secSize = syms[s].value + syms[s].size;
                }
                d_sections[3]->size = alignTo(d_sections[3]->size, 4);
                file->secBucket[sec] = 3;
                file->secOffset[sec] = d_sections[3]->size;
                d_sections[3]->size += secSize;
            } else if (name == ".multiboot") {
                // Ensure Multiboot header is the absolute first thing in the executable
                QByteArray temp = file->reader->sectionData(sec);
                temp.append(d_sections[0]->data); // Prepend it to the existing text
                d_sections[0]->data = temp;

                file->secOffset[sec] = 0; // It sits at offset 0
                file->secBucket[sec] = 0; // It belongs in the RX text segment
            }
        }
    }

    // Reserve GOT space, scan relocations for GOT-referencing types
    d_got.clear();
    d_gotEntries.clear();
    d_gotAddr = 0;
    if (d_arch == ElfReader::ArchX86) {
        for (int i = 0; i < d_files.size(); ++i) {
            InputFile* file = d_files[i];
            QList<ElfReader::Relocation> rels = file->reader->relocations();
            QList<ElfReader::Symbol> syms = file->reader->symbols();
            for (int r = 0; r < rels.size(); ++r) {
                const ElfReader::Relocation& rel = rels[r];
                if (rel.type == 43) { // R_386_GOT32X
                    QByteArray symName = syms[rel.symbolIdx].name;
                    if (!d_gotEntries.contains(symName)) {
                        const quint32 off = d_got.size();
                        d_gotEntries[symName] = off;
                        emit32(d_got, 0); // placeholder, filled after symbol resolution
                    }
                }
            }
        }
        if (!d_got.isEmpty()) {
            const quint32 gotDataOffset = alignTo(d_sections[2]->data.size(), 4);
            d_sections[2]->data.append(QByteArray(gotDataOffset - d_sections[2]->data.size(), '\0'));
            d_gotAddr = gotDataOffset; // store data-relative offset; convert to vaddr after memory map
            d_gotOffset = gotDataOffset;
            d_gotSection = 2;
            d_sections[2]->data.append(d_got);
        }
    }

    for( int i = 0; i < 3; i++ )
    {
        d_sections[i]->size = d_sections[i]->data.size();
        d_sections[i]->memorySize = d_sections[i]->size;
    }
    d_sections[3]->memorySize = d_sections[3]->size;

    // Compute Memory Map
    const quint16 phnum = 2;
    const quint32 headerSize = 52 + phnum * 32; // Ehdr + N * Phdr

    quint32 textFileOffset, rodataFileOffset, dataFileOffset;
    quint32 rxFileSize;
    // Standard x86/ARM/RV32-Linux layout: Headers -> .text -> .rodata -> .data -> .bss
    textFileOffset = headerSize;
    d_sections[0]->address = d_baseAddress + headerSize;
    d_sections[0]->loadAddress = d_sections[0]->address;
    rodataFileOffset = headerSize + d_sections[0]->data.size();
    d_sections[1]->address = d_sections[0]->address + d_sections[0]->data.size();
    d_sections[1]->loadAddress = d_sections[1]->address;
    rxFileSize = headerSize + d_sections[0]->data.size() + d_sections[1]->data.size();

    dataFileOffset = alignTo(rxFileSize, 0x1000);
    d_sections[2]->address = d_baseAddress + dataFileOffset;
    d_sections[2]->loadAddress = d_sections[2]->address;
    d_sections[3]->address = d_sections[2]->address + d_sections[2]->data.size();
    d_sections[3]->loadAddress = d_sections[3]->address;

    // Convert GOT data-relative offset to virtual address
    if (d_gotAddr != 0)
        d_gotAddr = d_sections[2]->address + d_gotAddr;

    // Allocate SHN_COMMON symbols in BSS (deduplicate by name)
    QHash<QByteArray, quint32> commonBssMap; // name -> BSS offset
    for (int i = 0; i < d_files.size(); ++i) {
        InputFile* file = d_files[i];
        QList<ElfReader::Symbol> syms = file->reader->symbols();
        for (int s = 0; s < syms.size(); ++s) {
            const ElfReader::Symbol& sym = syms[s];
            if (sym.shndx == SHN_COMMON) {
                if (!commonBssMap.contains(sym.name)) {
                    quint32 align = sym.value > 0 ? sym.value : 4;
                    d_sections[3]->size = alignTo(d_sections[3]->size, align);
                    commonBssMap[sym.name] = d_sections[3]->size;
                    d_sections[3]->size += sym.size;
                }
                file->commonBssOffset[s] = commonBssMap[sym.name];
            }
        }
    }
    d_sections[3]->memorySize = d_sections[3]->size;

    // Symbol Resolution
    for (int i = 0; i < d_files.size(); ++i) {
        InputFile* file = d_files[i];
        QList<ElfReader::Symbol> syms = file->reader->symbols();
        file->symAddr.fill(0, syms.size());

        // Export defined globals
        for (int s = 0; s < syms.size(); ++s) {
            const ElfReader::Symbol& sym = syms[s];

            if (sym.shndx == SHN_ABS) {
                file->symAddr[s] = sym.value;
                 if ((sym.binding == STB_GLOBAL || sym.binding == STB_WEAK) && !sym.name.isEmpty()) {
                    if (!d_globalSymbols.contains(sym.name) || sym.binding == STB_GLOBAL)
                        d_globalSymbols[sym.name] = sym.value;
                }
            } else if (sym.shndx == SHN_COMMON) {
                file->symAddr[s] = sectionAddress(d_bssSection) + file->commonBssOffset[s];
                if ((sym.binding == STB_GLOBAL || sym.binding == STB_WEAK) && !sym.name.isEmpty()) {
                    if (!d_globalSymbols.contains(sym.name) || sym.binding == STB_GLOBAL)
                        d_globalSymbols[sym.name] = file->symAddr[s];
                }
            } else if (sym.shndx != 0 && sym.shndx < file->secBucket.size() && file->secBucket[sym.shndx] != -1) {
                const int b = file->secBucket[sym.shndx];

                const quint32 base = b < 4 ? (quint32)sectionAddress(b) : 0;
                file->symAddr[s] = base + file->secOffset[sym.shndx] + sym.value;
                if ((sym.binding == STB_GLOBAL || sym.binding == STB_WEAK) && !sym.name.isEmpty()) {
                    if (!d_globalSymbols.contains(sym.name) || sym.binding == STB_GLOBAL)
                        d_globalSymbols[sym.name] = file->symAddr[s];
                }
            }
        }
    }

    // Provide standard linker-defined symbols if not already defined
    const quint32 gotSymAddr = d_gotAddr ? d_gotAddr : sectionAddress(2);
    defineSymbol("_GLOBAL_OFFSET_TABLE_", gotSymAddr);
    defineSymbol("__ehdr_start", d_baseAddress);
    defineSymbol("_DYNAMIC", 0);
    defineSymbol("__init_array_start", 0);
    defineSymbol("__init_array_end", 0);
    defineSymbol("__fini_array_start", 0);
    defineSymbol("__fini_array_end", 0);
    defineSymbol("__preinit_array_start", 0);
    defineSymbol("__preinit_array_end", 0);
    defineSymbol("_init", 0);
    defineSymbol("_fini", 0);
    defineSymbol("__heap_end", sectionAddress(d_bssSection) + d_sections[d_bssSection]->size);

    // Bind undefined symbols and override weak definitions with strong ones
    QMap<QByteArray, QSet<int> > missing; // symbol -> the files which reference it
    for (int i = 0; i < d_files.size(); ++i) {
        InputFile* file = d_files[i];
        QList<ElfReader::Symbol> syms = file->reader->symbols();

        for (int s = 0; s < syms.size(); ++s) {
            const ElfReader::Symbol& sym = syms[s];
            if (sym.name.isEmpty())
                continue;
            if (sym.shndx == 0) {
                if (d_globalSymbols.contains(sym.name)) {
                    file->symAddr[s] = d_globalSymbols[sym.name];
                } else {
                    missing[sym.name].insert(i);
                }
            } else if (sym.binding == STB_WEAK && d_globalSymbols.contains(sym.name)) {
                // Override local weak address with the global (possibly strong) address
                file->symAddr[s] = d_globalSymbols[sym.name];
            }
        }
    }
    if (!missing.isEmpty()) {
        QStringList names;
        QMap<QByteArray, QSet<int> >::const_iterator m;
        for (m = missing.begin(); m != missing.end(); ++m) {
            QStringList where;
            foreach (int i, m.value()) {
                foreach (const QByteArray& f, referencingFunctions(d_files[i], m.key()))
                    where << QFileInfo(d_files[i]->filename).fileName() + "!" + QString::fromUtf8(f);
            }
            where.sort();
            if (where.isEmpty())
                names << QString::fromUtf8(m.key());
            else
                names << QString::fromUtf8(m.key()) + ", referenced by " + where.join(", ");
        }
        d_error = "Undefined references:\n  " + names.join("\n  ");
        return false;
    }

    if (!buildGot())
        return false;

    if (!applyRelocations())
        return false;

    // Build Executable Image with Debug Info
    QByteArray elf;
    elf.append("\x7f""ELF\1\1\1\0\0\0\0\0\0\0\0\0", 16);

    const quint16 e_machine = (d_arch == ElfReader::ArchARM) ? 40 : (d_arch == ElfReader::ArchRISCV) ? 243 : 3;
    const quint32 entryAddr = d_globalSymbols.value("_start", sectionAddress(0));

    // Build the String Table for Section Headers (.shstrtab)
    QByteArray shstrtab;
    shstrtab.append('\0'); // string index 0 is empty
    const quint32 n_text = addString(shstrtab, ".text"), n_rodata = addString(shstrtab, ".rodata");
    const quint32 n_data = addString(shstrtab, ".data"), n_bss = addString(shstrtab, ".bss");
    QVector<quint32> debugNames;
    for (int i=0; i < d_debugSecs.size(); ++i) debugNames.append(addString(shstrtab, d_debugSecs[i].name));
    quint32 n_shstrtab = addString(shstrtab, ".shstrtab");

    // Calculate Final File Offsets
    quint32 currentFileOff = dataFileOffset + d_sections[2]->data.size();
    QVector<quint32> debugOffsets;
    for (int i = 0; i < d_debugSecs.size(); ++i) {
        debugOffsets.append(currentFileOff);
        currentFileOff += d_debugSecs[i].data.size();
    }
    quint32 shstrtabOff = currentFileOff;
    currentFileOff += shstrtab.size();
    quint32 shtOff = alignTo(currentFileOff, 4);

    const quint16 shnum = 6 + d_debugSecs.size();
    const quint16 shstrndx = shnum - 1; // shstrtab is the last section

    // Write ELF Header
    emit16(elf, 2);           // e_type = ET_EXEC
    emit16(elf, e_machine);
    emit32(elf, 1);
    emit32(elf, entryAddr);
    emit32(elf, 52);          // e_phoff
    emit32(elf, shtOff);      // e_shoff (Points to the end of the file where SHT lives)
    quint32 e_flags = 0;

    if (d_arch == ElfReader::ArchARM)
        e_flags = 0x05000000;
    else if (d_arch == ElfReader::ArchRISCV && !d_files.isEmpty())
        e_flags = d_files[0]->reader->elfFlags();

    emit32(elf, e_flags);
    emit16(elf, 52); emit16(elf, 32); emit16(elf, phnum);
    emit16(elf, 40); emit16(elf, shnum); emit16(elf, shstrndx);

    // PT_LOAD RX Segment (.text + .rodata)
    emit32(elf, 1); emit32(elf, 0); emit32(elf, d_baseAddress); emit32(elf, d_baseAddress);
    emit32(elf, rxFileSize); emit32(elf, rxFileSize); emit32(elf, 5); emit32(elf, 0x1000);

    // PT_LOAD RW Segment (.data + .bss)
    emit32(elf, 1); emit32(elf, dataFileOffset);
    emit32(elf, sectionAddress(2)); emit32(elf, sectionAddress(2));
    emit32(elf, d_sections[2]->data.size());
    emit32(elf, d_sections[2]->data.size() + d_sections[3]->size);
    emit32(elf, 6); emit32(elf, 0x1000);

    // Write Segments to file buffer in physical order
    elf.append(d_sections[0]->data);
    elf.append(d_sections[1]->data);
    elf.append(QByteArray(dataFileOffset - elf.size(), '\0')); // align
    elf.append(d_sections[2]->data);

    // Write Debug Sections to file buffer (Not loaded into memory)
    for (int i = 0; i < d_debugSecs.size(); ++i) {
        elf.append(d_debugSecs[i].data);
    }

    // Write Section String Table
    elf.append(shstrtab);
    elf.append(QByteArray(shtOff - elf.size(), '\0')); // align SHT

    // Build Section Header Table (SHT) for debuggers
    emitShdr(elf, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0); // Null section
    emitShdr(elf, n_text, SHT_PROGBITS, SHF_ALLOC | SHF_EXECINSTR, sectionAddress(0), textFileOffset,
        d_sections[0]->data.size(), 0, 0, 4, 0);
    emitShdr(elf, n_rodata, SHT_PROGBITS, SHF_ALLOC, sectionAddress(1), rodataFileOffset,
        d_sections[1]->data.size(), 0, 0, 4, 0);
    emitShdr(elf, n_data, SHT_PROGBITS, SHF_ALLOC | SHF_WRITE, sectionAddress(2), dataFileOffset,
        d_sections[2]->data.size(), 0, 0, 4, 0);
    emitShdr(elf, n_bss, SHT_NOBITS, SHF_ALLOC | SHF_WRITE, sectionAddress(3),
        dataFileOffset + d_sections[2]->data.size(), d_sections[3]->size, 0, 0, 4, 0);

    for (int i = 0; i < d_debugSecs.size(); ++i) {
        // Debug sections have Virtual Address = 0, because they aren't loaded to RAM.
        emitShdr(elf, debugNames[i], SHT_PROGBITS, 0, 0, debugOffsets[i], d_debugSecs[i].data.size(), 0, 0, 1, 0);
    }

    emitShdr(elf, n_shstrtab, SHT_STRTAB, 0, 0, shstrtabOff, shstrtab.size(), 0, 0, 1, 0);

    QFile outFile(outPath);
    if (!outFile.open(QIODevice::WriteOnly))
        return false;
    outFile.write(elf);
    outFile.close();
    outFile.setPermissions(outFile.permissions() | QFile::ExeUser);

    return true;
}

bool ElfLinker::scanGot()
{
    d_got.clear();
    d_gotEntries.clear();
    d_gotAddr = 0;
    d_gotOffset = 0;
    d_gotSection = -1;
    if( d_arch != ElfReader::ArchX86 )
        return true;
    for( int i = 0; i < d_files.size(); i++ )
    {
        InputFile* file = d_files[i];
        const QList<ElfReader::Relocation> rels = file->reader->relocations();
        const QList<ElfReader::Symbol> syms = file->reader->symbols();
        for( int r = 0; r < rels.size(); r++ )
        {
            const ElfReader::Relocation& rel = rels[r];
            if( rel.type != 43 || rel.symbolIdx >= (quint32)syms.size() )
                continue;
            const QByteArray name = syms[rel.symbolIdx].name;
            if( !d_gotEntries.contains(name) )
            {
                d_gotEntries.insert(name, d_got.size());
                emit32(d_got, 0);
            }
        }
    }
    return true;
}

bool ElfLinker::linkLayout(const QString& outPath)
{
    clearLinkState();
    d_error.clear();
    if( !extractFromArchives() || !scanGot() ||
        !prepareLayoutSections(outPath) || !allocateCommonSymbols() )
        return false;
    if( !placeLayoutSections() )
        return false;
    if( d_gotSection >= 0 )
        d_gotAddr = sectionAddress(d_gotSection) + d_gotOffset;
    if( !resolveSymbols() || !fillVectors() || !buildGot() ||
        !applyRelocations() )
        return false;
    return writeExecutable(outPath);
}

bool ElfLinker::fillVectors()
{
    const QList<LinkLayout::Vectors>& vectors = d_layout.vectors();
    for( int i = 0; i < d_sections.size(); i++ )
    {
        OutputSection* section = d_sections[i];
        if( section->vectorsIndex < 0 )
            continue;
        if( section->vectorsIndex >= vectors.size() )
        {
            d_error = "invalid vectors section index";
            return false;
        }
        const LinkLayout::Vectors& vector = vectors[section->vectorsIndex];
        if( vector.size > 0x7fffffffULL )
        {
            d_error = QString::fromLatin1("vectors section %1 is too large")
                    .arg(QString::fromLatin1(vector.name));
            return false;
        }
        section->data = QByteArray((int)vector.size, '\0');
        for( int v = 0; v < vector.values.size(); v++ )
        {
            const LinkLayout::Vectors::Value& item = vector.values[v];
            if( item.kind == LinkLayout::Vectors::String )
            {
                for( int b = 0; b < item.text.size(); b++ )
                    section->data[(int)item.offset + b] = item.text.at(b);
                continue;
            }else if( item.kind == LinkLayout::Vectors::Bytes )
            {
                for( int b = 0; b < item.bytes.size(); b++ )
                    section->data[(int)item.offset + b] = item.bytes.at(b);
                continue;
            }else if( item.kind == LinkLayout::Vectors::Zero )
                continue;

            quint64 value = 0;
            if( item.kind == LinkLayout::Vectors::Word )
                value = item.number;
            else if( item.kind == LinkLayout::Vectors::Entry )
            {
                QByteArray entryName = d_layout.entry();
                if( entryName.isEmpty() )
                    entryName = "_start";
                if( !d_globalSymbols.contains(entryName) )
                {
                    d_error = QString::fromLatin1(
                        "entry symbol %1 is undefined in vectors section %2")
                            .arg(QString::fromLatin1(entryName))
                            .arg(QString::fromLatin1(vector.name));
                    return false;
                }
                value = d_globalSymbols.value(entryName);
            }else if( item.kind == LinkLayout::Vectors::Symbol )
            {
                if( !d_globalSymbols.contains(item.name) )
                {
                    d_error = QString::fromLatin1(
                        "undefined symbol %1 in vectors section %2")
                            .arg(QString::fromLatin1(item.name))
                            .arg(QString::fromLatin1(vector.name));
                    return false;
                }
                value = d_globalSymbols.value(item.name);
            }else if( item.kind == LinkLayout::Vectors::Position )
            {
                if( !resolveLayoutPosition(item.name, item.position, &value) )
                {
                    d_error = QString::fromLatin1(
                        "vectors section %1 refers to unknown position %2")
                            .arg(QString::fromLatin1(vector.name))
                            .arg(QString::fromLatin1(item.name));
                    return false;
                }
            }
            if( value > 0xffffffffULL )
            {
                d_error = QString::fromLatin1(
                    "value in vectors section %1 exceeds 32 bits")
                        .arg(QString::fromLatin1(vector.name));
                return false;
            }
            writeLE32(reinterpret_cast<quint8*>(
                          section->data.data() + item.offset),
                      (quint32)value);
        }
    }
    return true;
}

bool ElfLinker::writeExecutable(const QString& outPath)
{
    struct Segment {
        quint64 address;
        quint64 loadAddress;
        quint64 fileOffset;
        quint64 fileSize;
        quint64 memorySize;
        quint32 flags;
        quint32 align;
        int region;
        qint64 delta;
    };
    QVector<Segment> segments;
    bool haveSegment = false;
    int segmentRegion = -1;
    quint64 segmentAddress = 0;
    quint64 segmentOffset = 0;
    qint64 segmentDelta = 0;
    quint32 segmentFlags = 0;
    quint64 fileEnd;
    QVector<quint32> sectionNames;
    QVector<quint32> debugNames;
    QVector<quint32> debugOffsets;
    QByteArray shstrtab;

    for( int i = 0; i < d_sections.size(); i++ )
    {
        const OutputSection* section = d_sections[i];
        if( !(section->flags & SHF_ALLOC) || !section->size || section->region < 0 )
            continue;
        const qint64 delta = (qint64)section->loadAddress - (qint64)section->address;
        if( segments.isEmpty() || section->region != segmentRegion ||
            d_regions[section->region].rights != segmentFlags || delta != segmentDelta )
        {
            Segment segment;
            segment.address = section->address;
            segment.loadAddress = section->loadAddress;
            segment.fileOffset = 0;
            segment.fileSize = 0;
            segment.memorySize = 0;
            segment.flags = d_regions[section->region].rights;
            segment.align = section->align ? section->align : 1;
            segment.region = section->region;
            segment.delta = delta;
            segments.append(segment);
            segmentRegion = section->region;
            segmentFlags = d_regions[section->region].rights;
            segmentDelta = delta;
        }
    }
    if( segments.size() > 0xffff )
    {
        d_error = "too many program headers";
        return false;
    }

    const quint32 headerSize = 52 + 32 * segments.size();
    fileEnd = alignTo(headerSize, 16);
    haveSegment = false;
    segmentRegion = -1;
    for( int pass = 0; pass < 2; pass++ )
    {
        for( int i = 0; i < d_sections.size(); i++ )
        {
            OutputSection* section = d_sections[i];
            const bool alloc = (section->flags & SHF_ALLOC) != 0;
            if( alloc != (pass == 0) )
                continue;
            if( !alloc )
            {
                fileEnd = alignTo(fileEnd, section->align);
                section->fileOffset = fileEnd;
                fileEnd += section->size;
                continue;
            }
            if( section->region < 0 )
                continue;
            if( !section->size )
            {
                section->fileOffset = fileEnd;
                continue;
            }
            const qint64 delta = (qint64)section->loadAddress - (qint64)section->address;
            if( !haveSegment || section->region != segmentRegion ||
                d_regions[section->region].rights != segmentFlags || delta != segmentDelta )
            {
                const quint64 align = section->align ? section->align : 1;
                fileEnd = alignTo(fileEnd, align);
                fileEnd += (section->address - fileEnd) & (align - 1);
                segmentAddress = section->address;
                segmentOffset = fileEnd;
                segmentRegion = section->region;
                segmentFlags = d_regions[section->region].rights;
                segmentDelta = delta;
                haveSegment = true;
            }
            if( section->type == SHT_NOBITS )
                section->fileOffset = fileEnd;
            else
            {
                section->fileOffset = segmentOffset + section->address - segmentAddress;
                if( section->fileOffset + section->size > fileEnd )
                    fileEnd = section->fileOffset + section->size;
            }
        }
    }

    int segIndex = -1;
    haveSegment = false;
    segmentRegion = -1;
    for( int i = 0; i < d_sections.size(); i++ )
    {
        const OutputSection* section = d_sections[i];
        if( !(section->flags & SHF_ALLOC) || !section->size || section->region < 0 )
            continue;
        const qint64 delta = (qint64)section->loadAddress - (qint64)section->address;
        if( !haveSegment || section->region != segmentRegion ||
            d_regions[section->region].rights != segmentFlags || delta != segmentDelta )
        {
            segIndex++;
            Segment& segment = segments[segIndex];
            segment.address = section->address;
            segment.loadAddress = section->loadAddress;
            segment.fileOffset = section->fileOffset;
            segment.fileSize = 0;
            segment.memorySize = 0;
            segment.region = section->region;
            segment.flags = d_regions[section->region].rights;
            segment.align = section->align ? section->align : 1;
            segmentDelta = delta;
            segmentFlags = d_regions[section->region].rights;
            segmentRegion = section->region;
            haveSegment = true;
        }
        Segment& segment = segments[segIndex];
        const quint64 end = section->address + section->size;
        if( end - segment.address > segment.memorySize )
            segment.memorySize = end - segment.address;
        if( section->type != SHT_NOBITS &&
            section->fileOffset + section->size > segment.fileOffset + segment.fileSize )
            segment.fileSize = section->fileOffset + section->size - segment.fileOffset;
    }

    shstrtab.append('\0');
    for( int i = 0; i < d_sections.size(); i++ )
        sectionNames.append(addString(shstrtab, d_sections[i]->name));
    for( int i = 0; i < d_debugSecs.size(); i++ )
        debugNames.append(addString(shstrtab, d_debugSecs[i].name));
    const quint32 shstrtabName = addString(shstrtab, ".shstrtab");
    const quint16 shnum = 1 + d_sections.size() + d_debugSecs.size() + 1;
    if( shnum > 0xffff )
    {
        d_error = "too many output sections";
        return false;
    }
    const quint16 shstrndx = shnum - 1;

    for( int i = 0; i < d_debugSecs.size(); i++ )
    {
        fileEnd = alignTo(fileEnd, d_debugSecs[i].align);
        debugOffsets.append((quint32)fileEnd);
        fileEnd += d_debugSecs[i].data.size();
    }
    const quint32 shstrtabOffset = (quint32)fileEnd;
    fileEnd += shstrtab.size();
    const quint32 shoff = (quint32)alignTo(fileEnd, 4);

    quint64 entry = 0;
    const QByteArray entryName = d_layout.entry();
    if( !entryName.isEmpty() )
    {
        if( !d_globalSymbols.contains(entryName) )
        {
            d_error = QString::fromLatin1("entry symbol %1 is undefined")
                    .arg(QString::fromLatin1(entryName));
            return false;
        }
        entry = d_globalSymbols.value(entryName);
    }else if( d_globalSymbols.contains("_start") )
        entry = d_globalSymbols.value("_start");
    else
        for( int i = 0; i < d_sections.size(); i++ )
            if( d_sections[i]->flags & SHF_EXECINSTR )
            {
                entry = d_sections[i]->address;
                break;
            }
    if( entry > 0xffffffffULL )
    {
        d_error = "entry address exceeds ELF32 range";
        return false;
    }

    for( int i = 0; i < d_sections.size(); i++ )
    {
        if( d_sections[i]->size > 0xffffffffULL ||
            d_sections[i]->address > 0xffffffffULL ||
            d_sections[i]->fileOffset > 0xffffffffULL ||
            d_sections[i]->align > 0xffffffffULL )
        {
            d_error = QString::fromLatin1("output section %1 exceeds ELF32 range")
                    .arg(QString::fromLatin1(d_sections[i]->name));
            return false;
        }
    }

    QByteArray elf;
    elf.append("\x7f""ELF\1\1\1\0\0\0\0\0\0\0\0\0", 16);
    const quint16 machine = d_arch == ElfReader::ArchARM ? 40 :
        d_arch == ElfReader::ArchRISCV ? 243 : 3;
    emit16(elf, 2);
    emit16(elf, machine);
    emit32(elf, 1);
    emit32(elf, (quint32)entry);
    emit32(elf, 52);
    emit32(elf, shoff);
    quint32 flags = 0;
    if( d_arch == ElfReader::ArchARM )
        flags = 0x05000000;
    else if( d_arch == ElfReader::ArchRISCV && !d_files.isEmpty() )
        flags = d_files[0]->reader->elfFlags();
    emit32(elf, flags);
    emit16(elf, 52);
    emit16(elf, 32);
    emit16(elf, segments.size());
    emit16(elf, 40);
    emit16(elf, shnum);
    emit16(elf, shstrndx);

    for( int i = 0; i < segments.size(); i++ )
    {
        const Segment& segment = segments[i];
        if( segment.address > 0xffffffffULL || segment.loadAddress > 0xffffffffULL ||
            segment.fileOffset > 0xffffffffULL || segment.fileSize > 0xffffffffULL ||
            segment.memorySize > 0xffffffffULL )
        {
            d_error = "program segment exceeds ELF32 range";
            return false;
        }
        emit32(elf, 1);
        emit32(elf, (quint32)segment.fileOffset);
        emit32(elf, (quint32)segment.address);
        emit32(elf, (quint32)segment.loadAddress);
        emit32(elf, (quint32)segment.fileSize);
        emit32(elf, (quint32)segment.memorySize);
        emit32(elf, segment.flags);
        emit32(elf, segment.align);
    }
    for( int i = 0; i < d_sections.size(); i++ )
    {
        const OutputSection* section = d_sections[i];
        if( section->type == SHT_NOBITS || section->data.isEmpty() )
            continue;
        if( (quint64)elf.size() < section->fileOffset )
            elf.append(QByteArray((int)(section->fileOffset - elf.size()), '\0'));
        if( (quint64)elf.size() == section->fileOffset )
            elf.append(section->data);
    }
    for( int i = 0; i < d_debugSecs.size(); i++ )
    {
        if( (quint64)elf.size() < debugOffsets[i] )
            elf.append(QByteArray(debugOffsets[i] - elf.size(), '\0'));
        elf.append(d_debugSecs[i].data);
    }
    if( (quint64)elf.size() < shstrtabOffset )
        elf.append(QByteArray(shstrtabOffset - elf.size(), '\0'));
    elf.append(shstrtab);
    if( (quint64)elf.size() < shoff )
        elf.append(QByteArray(shoff - elf.size(), '\0'));

    emitShdr(elf, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
    for( int i = 0; i < d_sections.size(); i++ )
    {
        const OutputSection* section = d_sections[i];
        quint32 link = 0;
        if( d_arch == ElfReader::ArchARM && section->name == ".ARM.exidx" )
        {
            const int text = findOutputSection(".text");
            if( text >= 0 )
                link = text + 1;
        }
        emitShdr(elf, sectionNames[i], section->type, section->flags,
            (quint32)section->address, (quint32)section->fileOffset,
            (quint32)section->size, link, 0, (quint32)section->align, 0);
    }
    for( int i = 0; i < d_debugSecs.size(); i++ )
        emitShdr(elf, debugNames[i], d_debugSecs[i].type, 0, 0, debugOffsets[i],
            d_debugSecs[i].data.size(), 0, 0, (quint32)d_debugSecs[i].align, 0);
    emitShdr(elf, shstrtabName, SHT_STRTAB, 0, 0, shstrtabOffset,
        shstrtab.size(), 0, 0, 1, 0);

    if( d_descriptorSection >= 0 )
    {
#ifndef QT_CRYPTOGRAPHICHASH_ONLY_SHA1
        const QByteArray hash = QCryptographicHash::hash(elf, QCryptographicHash::Sha256);
        const quint64 offset = d_sections[d_descriptorSection]->fileOffset + 144;
        if( offset + 32 <= (quint64)elf.size() )
            memcpy(elf.data() + offset, hash.constData(), 32);
#else
        qWarning() << "ESP app descriptor requires QCryptographicHash::Sha256";
#endif
    }
    QFile file(outPath);
    if( !file.open(QIODevice::WriteOnly) )
    {
        d_error = "Cannot write executable: " + outPath;
        return false;
    }
    file.write(elf);
    file.close();
    file.setPermissions(file.permissions() | QFile::ExeUser);
    return true;
}

bool ElfLinker::buildGot() {
    if (d_gotEntries.isEmpty())
        return true;

    if( d_layoutSet )
    {
        if( d_gotSection < 0 )
            return false;
        OutputSection* got = d_sections[d_gotSection];
        QHashIterator<QByteArray, quint64> it(d_gotEntries);
        while( it.hasNext() )
        {
            it.next();
            const quint32 addr = d_globalSymbols.value(it.key(), 0);
            quint8* p = reinterpret_cast<quint8*>(got->data.data() +
                d_gotOffset + it.value());
            writeLE32(p, addr);
        }
        return true;
    }

    // Fill GOT entries with resolved symbol addresses
    QHashIterator<QByteArray, quint64> it(d_gotEntries);
    while (it.hasNext()) {
        it.next();
        const quint32 addr = d_globalSymbols.value(it.key(), 0);
        const quint32 entryDataOff = d_gotOffset + it.value();
        quint8* p = reinterpret_cast<quint8*>(d_sections[2]->data.data() + entryDataOff);
        writeLE32(p, addr);
    }

    return true;
}

bool ElfLinker::applyRelocations() {
    for (int i = 0; i < d_files.size(); ++i) {
        InputFile* file = d_files[i];
        QList<ElfReader::Relocation> rels = file->reader->relocations();

        for (int r = 0; r < rels.size(); ++r) {
            const ElfReader::Relocation& rel = rels[r];
            if( rel.targetSection >= (quint32)file->secBucket.size() )
                continue;
            if( d_layoutSet && file->secDiscarded[rel.targetSection] )
                continue;
            const QList<ElfReader::Symbol> syms = file->reader->symbols();
            if( d_layoutSet && rel.symbolIdx < (quint32)syms.size() &&
                syms[rel.symbolIdx].shndx > 0 &&
                syms[rel.symbolIdx].shndx < (quint32)file->secDiscarded.size() &&
                file->secDiscarded[syms[rel.symbolIdx].shndx] )
            {
                d_error = QString::fromLatin1("relocation in %1 references symbol %2 in discarded section")
                        .arg(file->filename)
                        .arg(QString::fromLatin1(syms[rel.symbolIdx].name));
                return false;
            }
            const int b = file->secBucket[rel.targetSection];
            if (b < 0 && file->secDebug[rel.targetSection] < 0 ||
                (!d_layoutSet && b == 3))
                continue; // Ignore unmapped or BSS patches

            QByteArray* targetData;
            quint32 targetBaseAddr = 0;

            if( b < 0 )
            {
                targetData = &d_debugSecs[file->secDebug[rel.targetSection]].data;
            }else if( d_layoutSet )
            {
                OutputSection* section = d_sections[b];
                if( section->type == SHT_NOBITS )
                    continue;
                targetData = &section->data;
                targetBaseAddr = (quint32)section->address;
            }else if (b == 0) {
                targetData = &d_sections[0]->data; targetBaseAddr = sectionAddress(0);
            } else if (b == 1) {
                targetData = &d_sections[1]->data; targetBaseAddr = sectionAddress(1);
            } else if (b == 2) {
                targetData = &d_sections[2]->data; targetBaseAddr = sectionAddress(2);
            } else if( !d_layoutSet ) {
                targetData = &d_debugSecs[b - 4].data;
                targetBaseAddr = 0; // Debug sections are not loaded (vaddr=0)
            }else
            {
                continue;
            }

            const quint32 patchOffset = file->secOffset[rel.targetSection] + rel.offset;
            const quint32 patchVAddr = targetBaseAddr + patchOffset;
            const quint32 symAddr = file->symAddr[rel.symbolIdx];

            quint8* p = reinterpret_cast<quint8*>(targetData->data() + patchOffset);
            quint32 insn = readLE32(p);
            const qint32 addend = rel.addend ? rel.addend : (qint32)insn;

            if (d_arch == ElfReader::ArchX86) {
                const quint32 gotAddr = d_globalSymbols.value("_GLOBAL_OFFSET_TABLE_");
                if (rel.type == 1) { // R_386_32
                    writeLE32(p, symAddr + addend);
                } else if (rel.type == 2 || rel.type == 4) { // R_386_PC32, R_386_PLT32
                    writeLE32(p, symAddr + addend - patchVAddr);
                } else if (rel.type == 9) { // R_386_GOTOFF
                    writeLE32(p, symAddr + addend - gotAddr);
                } else if (rel.type == 10) { // R_386_GOTPC
                    writeLE32(p, gotAddr + addend - patchVAddr);
                } else if (rel.type == 43) { // R_386_GOT32X
                    // Patch with offset from GOT base to the symbol's GOT entry
                    QList<ElfReader::Symbol> syms = file->reader->symbols();
                    const QByteArray symName = syms[rel.symbolIdx].name;
                    const quint32 gotEntryOff = d_gotEntries.value(symName, 0);
                    writeLE32(p, gotEntryOff + addend);
                } else {
                    d_error = QString("Unsupported x86 relocation type %1 in %2").arg(rel.type).arg(file->filename);
                    return false;
                }
            }
            else if (d_arch == ElfReader::ArchARM) {
                if (rel.type == 0) { // R_ARM_NONE — ignore
                } else if (rel.type == 2 || rel.type == 38) { // R_ARM_ABS32 / R_ARM_TARGET1
                    writeLE32(p, symAddr + addend);
                } else if (rel.type == 28 || rel.type == 29) {
                    // R_ARM_CALL / R_ARM_JUMP24
                    qint32 implicitAddend = insn & 0x00FFFFFF;
                    if (implicitAddend & 0x00800000)
                        implicitAddend |= 0xFF000000;
                    const qint32 offset = symAddr + (implicitAddend << 2) - patchVAddr;
                    insn = (insn & 0xFF000000) | ((offset >> 2) & 0x00FFFFFF);
                    writeLE32(p, insn);
                } else if (rel.type == 43 || rel.type == 44) {
                    // R_ARM_MOVW_ABS_NC / R_ARM_MOVT_ABS; the implicit 16-bit addend sits in
                    // the imm4=[19:16] and imm12=[11:0] fields of the instruction
                    const quint32 movAddend = ((insn >> 4) & 0xF000) | (insn & 0x0FFF);
                    // the MOVW of a pair is patched together with its MOVT, see FixupTracker::recordExternalAddr
                    quint8* movt = 0;
                    if (rel.type == 43 && r + 1 < rels.size() && rels[r+1].type == 44 &&
                            rels[r+1].targetSection == rel.targetSection &&
                            rels[r+1].symbolIdx == rel.symbolIdx &&
                            rels[r+1].offset == rel.offset + 4)
                        movt = reinterpret_cast<quint8*>(targetData->data() + patchOffset + 4);
                    if (d_movtPatched.remove(patchVAddr))
                        ; // this MOVT was already patched with the MOVW of its pair
                    else {
                        quint32 val = symAddr + movAddend;
                        if (movt) {
                            const quint32 hiAddend = ((readLE32(movt) >> 4) & 0xF000) | (readLE32(movt) & 0x0FFF);
                            val = symAddr + ((hiAddend << 16) | movAddend);
                        }
                        const quint16 imm16 = (rel.type == 44) ? ((val >> 16) & 0xFFFF) : (val & 0xFFFF);
                        insn = (insn & 0xFFF0F000) | ((imm16 >> 12) << 16) | (imm16 & 0x0FFF);
                        writeLE32(p, insn);
                        if (movt) {
                            const quint16 hi = (val >> 16) & 0xFFFF;
                            quint32 mi = readLE32(movt);
                            mi = (mi & 0xFFF0F000) | ((hi >> 12) << 16) | (hi & 0x0FFF);
                            writeLE32(movt, mi);
                            d_movtPatched.insert(patchVAddr + 4);
                        }
                    }
                } else if (rel.type == 42) {
                    // R_ARM_PREL31
                    const qint32 offset = symAddr + addend - patchVAddr;
                    writeLE32(p, (insn & 0x80000000) | (offset & 0x7FFFFFFF));
                } else if (rel.type == 3) {
                    // R_ARM_REL32
                    writeLE32(p, symAddr + addend - patchVAddr);
                } else if (rel.type == 40) {
                    // R_ARM_V4BX — ARMv4 BX compatibility, treat as no-op
                } else if (rel.type == 104 || rel.type == 105 || rel.type == 106 ||
                           rel.type == 107 || rel.type == 108) {
                    // R_ARM_TLS_DTPMOD32(104), TLS_DTPOFF32(105), TLS_GD32(106),
                    // TLS_LE32(107), TLS_IE32(108)
                    // Bare-metal single-threaded: treat all TLS as absolute offsets
                    writeLE32(p, symAddr + addend);
                } else if (rel.type == 10) {
                    // R_ARM_THM_CALL (Thumb BL)
                    qint32 S  = (readLE16(p) >> 10) & 1;
                    const qint32 hi = readLE16(p) & 0x3FF;
                    qint32 J1 = (readLE16(p+2) >> 13) & 1;
                    qint32 J2 = (readLE16(p+2) >> 11) & 1;
                    const qint32 lo = readLE16(p+2) & 0x7FF;
                    qint32 I1 = !(J1 ^ S);
                    qint32 I2 = !(J2 ^ S);
                    const qint32 existOff = (S ? 0xFF000000 : 0) | (I1 << 23) | (I2 << 22) | (hi << 12) | (lo << 1);
                    const qint32 offset = symAddr + existOff - patchVAddr;
                    S  = (offset >> 24) & 1;
                    I1 = (offset >> 23) & 1;
                    I2 = (offset >> 22) & 1;
                    J1 = !(I1 ^ S);
                    J2 = !(I2 ^ S);
                    const quint16 hw0 = 0xF000 | (S << 10) | ((offset >> 12) & 0x3FF);
                    const quint16 hw1 = 0xD000 | (J1 << 13) | (J2 << 11) | ((offset >> 1) & 0x7FF);
                    writeLE16(p, hw0);
                    writeLE16(p+2, hw1);
                } else if (rel.type == 30) {
                    // R_ARM_THM_JUMP24 (Thumb B.W)
                    qint32 S  = (readLE16(p) >> 10) & 1;
                    const qint32 hi = readLE16(p) & 0x3FF;
                    qint32 J1 = (readLE16(p+2) >> 13) & 1;
                    qint32 J2 = (readLE16(p+2) >> 11) & 1;
                    const qint32 lo = readLE16(p+2) & 0x7FF;
                    qint32 I1 = !(J1 ^ S);
                    qint32 I2 = !(J2 ^ S);
                    const qint32 existOff = (S ? 0xFF000000 : 0) | (I1 << 23) | (I2 << 22) | (hi << 12) | (lo << 1);
                    const qint32 offset = symAddr + existOff - patchVAddr;
                    S  = (offset >> 24) & 1;
                    I1 = (offset >> 23) & 1;
                    I2 = (offset >> 22) & 1;
                    J1 = !(I1 ^ S);
                    J2 = !(I2 ^ S);
                    const quint16 hw0 = 0xF000 | (S << 10) | ((offset >> 12) & 0x3FF);
                    const quint16 hw1 = 0x9000 | (J1 << 13) | (J2 << 11) | ((offset >> 1) & 0x7FF);
                    writeLE16(p, hw0);
                    writeLE16(p+2, hw1);
                } else {
                    d_error = QString("Unsupported ARM relocation type %1 in %2").arg(rel.type).arg(file->filename);
                    return false;
                }
            }
            else if (d_arch == ElfReader::ArchRISCV) {
                if (rel.type == 1) {
                    // R_RISCV_32
                    writeLE32(p, symAddr + rel.addend);
                } else if (rel.type == 18 || rel.type == 19) {
                    // R_RISCV_CALL / R_RISCV_CALL_PLT (auipc + jalr)
                    const qint32 offset = symAddr - patchVAddr;
                    const qint32 hi20 = (offset + 0x800) & 0xFFFFF000;
                    const qint32 lo12 = offset - hi20;

                    quint32 auipc = readLE32(p);
                    quint32 jalr = readLE32(p + 4);
                    auipc = (auipc & 0x00000FFF) | hi20;
                    jalr  = (jalr & 0x000FFFFF) | ((lo12 & 0xFFF) << 20);

                    writeLE32(p, auipc);
                    writeLE32(p + 4, jalr);
                } else if (rel.type == 23) {
                    // R_RISCV_PCREL_HI20 (AUIPC)
                    const qint32 offset = (symAddr + rel.addend) - patchVAddr;
                    const quint32 hi = (offset + 0x800) & 0xFFFFF000;
                    insn = (insn & 0x00000FFF) | hi;
                    writeLE32(p, insn);
                } else if (rel.type == 24 || rel.type == 25) { // R_RISCV_PCREL_LO12_I / _S
                    // The symbol+addend of a PCREL_LO12 points to the AUIPC instruction
                    // (a local label). We find the PCREL_HI20 reloc at that offset to
                    // compute the actual low 12 bits of the PC-relative address.
                    const quint32 hiVAddr = symAddr + rel.addend; // VMA of the AUIPC
                    qint32 lo12 = 0;
                    bool found = false;
                    for (int rr2 = 0; rr2 < rels.size(); ++rr2) {
                        const ElfReader::Relocation& r2 = rels[rr2];
                        if (r2.type != 23)
                            continue; // only PCREL_HI20
                        if (r2.targetSection != rel.targetSection)
                            continue;
                        const quint32 r2VAddr = targetBaseAddr + file->secOffset[r2.targetSection] + r2.offset;
                        if (r2VAddr != hiVAddr)
                            continue;
                        quint32 hiSym = 0;
                        if (r2.symbolIdx < file->symAddr.size())
                            hiSym = file->symAddr[r2.symbolIdx];
                        const qint32 fullOffset = (hiSym + r2.addend) - r2VAddr;
                        lo12 = fullOffset - ((fullOffset + 0x800) & 0xFFFFF000);
                        found = true;
                        break;
                    }
                    if (!found) {
                        d_error = QString("Cannot find paired PCREL_HI20 for PCREL_LO12 at offset 0x%1 in %2")
                                    .arg(rel.offset, 0, 16).arg(file->filename);
                        return false;
                    }
                    if (rel.type == 24) {
                        // I-type
                        insn = (insn & 0x000FFFFF) | ((lo12 & 0xFFF) << 20);
                    } else {
                        // S-type
                        insn = (insn & 0x01FFF07F) | ((lo12 & 0x1F) << 7) | (((lo12 >> 5) & 0x7F) << 25);
                    }
                    writeLE32(p, insn);
                } else if (rel.type == 26) {
                    // R_RISCV_HI20 (LUI)
                    const quint32 val = symAddr + rel.addend;
                    const quint32 hi = (val + 0x800) & 0xFFFFF000;
                    insn = (insn & 0x00000FFF) | hi;
                    writeLE32(p, insn);
                } else if (rel.type == 27) {
                    // R_RISCV_LO12_I (ADDI, LW, etc.)
                    const quint32 val = symAddr + rel.addend;
                    const quint32 lo = val & 0xFFF;
                    insn = (insn & 0x000FFFFF) | (lo << 20);
                    writeLE32(p, insn);
                } else if (rel.type == 28) {
                    // R_RISCV_LO12_S (SW, SB, etc.)
                    const quint32 val = symAddr + rel.addend;
                    const quint32 lo = val & 0xFFF;
                    insn = (insn & 0x01FFF07F) | ((lo & 0x1F) << 7) | ((lo >> 5) << 25);
                    writeLE32(p, insn);
                } else if (rel.type == 16) {
                    // R_RISCV_BRANCH
                    qint32 offset = symAddr - patchVAddr;
                    quint32 b_imm = ((offset >> 12) & 1) << 31 | ((offset >> 5) & 0x3f) << 25 |
                                    ((offset >> 1) & 0xf) << 8 | ((offset >> 11) & 1) << 7;
                    writeLE32(p, (insn & 0x1FFF07F) | b_imm);
                } else if (rel.type == 17) {
                    // R_RISCV_JAL
                    const qint32 offset = symAddr - patchVAddr;
                    const quint32 j_imm = ((offset >> 20) & 1) << 31 | ((offset >> 1) & 0x3ff) << 21 |
                                    ((offset >> 11) & 1) << 20 | ((offset >> 12) & 0xff) << 12;
                    writeLE32(p, (insn & 0xFFF) | j_imm);
                } else if (rel.type == 29) {
                    // R_RISCV_TPREL_HI20 (LUI for TLS)
                    const quint32 val = symAddr + rel.addend;
                    const quint32 hi = (val + 0x800) & 0xFFFFF000;
                    insn = (insn & 0x00000FFF) | hi;
                    writeLE32(p, insn);
                } else if (rel.type == 30) {
                    // R_RISCV_TPREL_LO12_I (TLS I-type)
                    const quint32 val = symAddr + rel.addend;
                    const quint32 lo = val & 0xFFF;
                    insn = (insn & 0x000FFFFF) | (lo << 20);
                    writeLE32(p, insn);
                } else if (rel.type == 31) {
                    // R_RISCV_TPREL_LO12_S (TLS S-type)
                    const quint32 val = symAddr + rel.addend;
                    const quint32 lo = val & 0xFFF;
                    insn = (insn & 0x01FFF07F) | ((lo & 0x1F) << 7) | ((lo >> 5) << 25);
                    writeLE32(p, insn);
                } else if (rel.type == 32) {
                    // R_RISCV_TPREL_ADD — hint, ignore
                } else if (rel.type == 51) {
                    // R_RISCV_RELAX — linker relaxation hint, ignore
                } else if (rel.type == 35 || rel.type == 39) {
                    // R_RISCV_ADD32 / R_RISCV_SUB32
                    quint32 cur = readLE32(p);
                    if (rel.type == 35)
                        cur += symAddr + rel.addend;
                    else
                        cur -= symAddr + rel.addend;
                    writeLE32(p, cur);
                } else if (rel.type == 34 || rel.type == 38) {
                    // R_RISCV_ADD16 / R_RISCV_SUB16
                    quint16 cur = readLE16(p);
                    if (rel.type == 34)
                        cur += (quint16)(symAddr + rel.addend);
                    else
                        cur -= (quint16)(symAddr + rel.addend);
                    writeLE16(p, cur);
                } else if (rel.type == 33 || rel.type == 37) {
                    // R_RISCV_ADD8 / R_RISCV_SUB8
                    quint8 cur = (quint8)(*p);
                    if (rel.type == 33)
                        cur += (quint8)(symAddr + rel.addend);
                    else
                        cur -= (quint8)(symAddr + rel.addend);
                    *p = (char)cur;
                } else if (rel.type == 53 || rel.type == 52) {
                    // R_RISCV_SET6 (53) / R_RISCV_SUB6 (52)
                    quint8 cur = (quint8)(*p);
                    if (rel.type == 53)
                        cur = (cur & 0xC0) | ((symAddr + rel.addend) & 0x3F);
                    else
                        cur = (cur & 0xC0) | (((cur & 0x3F) - (symAddr + rel.addend)) & 0x3F);
                    *p = (char)cur;
                } else if (rel.type == 54) {
                    // R_RISCV_SET8
                    *p = (char)(quint8)(symAddr + rel.addend);
                } else if (rel.type == 55) {
                    // R_RISCV_SET16
                    writeLE16(p, (quint16)(symAddr + rel.addend));
                } else if (rel.type == 56) {
                    // R_RISCV_SET32
                    writeLE32(p, symAddr + rel.addend);
                } else {
                    d_error = QString("Unsupported RISC-V relocation type %1 in %2").arg(rel.type).arg(file->filename);
                    return false;
                }
            }
        }
    }
    return true;
}

void ElfLinker::emit32(QByteArray& out, quint32 val) {
    out.append(char(val & 0xFF)).append(char((val >> 8) & 0xFF));
    out.append(char((val >> 16) & 0xFF)).append(char((val >> 24) & 0xFF));
}

void ElfLinker::emit16(QByteArray& out, quint16 val) {
    out.append(char(val & 0xFF)).append(char((val >> 8) & 0xFF));
}

void ElfLinker::emitShdr(QByteArray& out, quint32 name, quint32 type, quint32 flags, quint32 addr, quint32 off, quint32 size,
                         quint32 link, quint32 info, quint32 align, quint32 entsize) {
    emit32(out, name); emit32(out, type); emit32(out, flags); emit32(out, addr);
    emit32(out, off);  emit32(out, size); emit32(out, link);  emit32(out, info);
    emit32(out, align); emit32(out, entsize);
}

QByteArray ElfLinker::generateEspAppDescriptor(const QString& outPath) {
    // ESP-IDF esp_app_desc_t: 256-byte structure expected by espflash/bootloader
    // See https://docs.espressif.com/projects/esp-idf/en/stable/esp32/api-reference/system/app_image_format.html
    QByteArray desc(256, '\0');
    quint8* p = reinterpret_cast<quint8*>(desc.data());

    // magic_word (offset 0, 4 bytes)
    writeLE32(p + 0, 0xABCD5432);

    // secure_version (offset 4, 4 bytes) — 0 for bare-metal
    writeLE32(p + 4, 0);

    // reserv1[2] (offset 8, 8 bytes) — zeroed

    // version[32] (offset 16, 32 bytes)
    QByteArray version = "1.0.0";
    memcpy(p + 16, version.constData(), qMin(version.size(), 31));

    // project_name[32] (offset 48, 32 bytes) — derived from output filename
    QByteArray projName = QFileInfo(outPath).baseName().toUtf8();
    memcpy(p + 48, projName.constData(), qMin(projName.size(), 31));

    // time[16] (offset 80, 16 bytes) — current compile time
    QByteArray timeStr = QDateTime::currentDateTime().toString("hh:mm:ss").toUtf8();
    memcpy(p + 80, timeStr.constData(), qMin(timeStr.size(), 15));

    // date[16] (offset 96, 16 bytes) — current compile date
    QByteArray dateStr = QDateTime::currentDateTime().toString("MMM dd yyyy").toUtf8();
    memcpy(p + 96, dateStr.constData(), qMin(dateStr.size(), 15));

    // idf_ver[32] (offset 112, 32 bytes)
    QByteArray idfVer = "standalone";
    memcpy(p + 112, idfVer.constData(), qMin(idfVer.size(), 31));

    // app_elf_sha256[32] (offset 144, 32 bytes) — zeroed now, patched after ELF assembly

    // Remaining fields (offset 176..255) — zeroed (min/max efuse, mmu_page_size, reserv2/3)

    return desc;
}
