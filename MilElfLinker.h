#ifndef MILELFLINKER_H
#define MILELFLINKER_H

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
#include <QHash>
#include <QList>
#include <QSet>
#include <QString>
#include <QVector>
#include "MilElfReader.h"
#include "MilLinkLayout.h"

namespace Mil
{
    class ElfLinker
    {
    public:
        ElfLinker();
        ~ElfLinker();

        bool setLayoutSpec(const QByteArray& spec);

        bool addFile(const QString& filename);
        bool addArchive(const QString& filename);
        bool link(const QString& outPath);

        QString errorMessage() const { return d_error; }

    private:
        struct InputFile {
            ElfReader* reader;
            QString filename;
            QVector<int> secBucket;
            QVector<int> secDebug;
            QVector<int> secDiscarded;
            QVector<quint64> secOffset;
            QVector<quint64> symAddr;
            QHash<int, quint64> commonBssOffset;
        };

        struct Archive {
            QString filename;
            QByteArray data;
            QHash<QByteArray, QList<quint32> > symbolOffsets; // symbol -> list of member offsets
            QSet<quint32> extractedMembers; // already-extracted member offsets
        };

        struct DebugSection {
            QByteArray name;
            QByteArray data;
            quint32 type;
            quint64 align;
        };

        struct InputRef {
            int file;
            int section;
        };

        struct OutputSection {
            QByteArray name;
            QByteArray data;
            QList<InputRef> inputs;
            quint32 type;
            quint32 flags;
            quint64 align;
            quint64 size;
            quint64 address;
            quint64 loadAddress;
            quint64 fileOffset;
            quint64 memorySize;
            int region;
            int loadRegion;
            int classId;
            bool hasLoad;
            bool hasAddress;
            bool layoutStack;
            bool layoutHeap;
            bool synthetic;
            int vectorsIndex;
        };

        struct RegionState {
            QByteArray name;
            quint64 base;
            quint64 size;
            quint64 align;
            quint64 cursor;
            quint64 loadCursor;
            quint32 rights;
            int follows;
            bool resolving;
            bool resolved;
        };

        QList<InputFile*> d_files;
        QList<Archive*> d_archives;
        QList<OutputSection*> d_sections;
        QList<RegionState> d_regions;
        QHash<QByteArray, quint64> d_globalSymbols;
        QHash<QByteArray, quint64> d_layoutSymbols;
        QString d_error;
        ElfReader::Architecture d_arch;
        quint32 d_baseAddress;
        bool d_layoutSet;
        LinkLayout d_layout;
        QByteArray d_got;
        QHash<QByteArray, quint64> d_gotEntries;
        quint64 d_gotAddr;
        quint64 d_gotOffset;
        int d_gotSection;
        int d_bssSection;
        int d_descriptorSection;
        QSet<quint32> d_movtPatched;

        QVector<DebugSection> d_debugSecs;
        QHash<QByteArray, int> d_debugMap;

        void clearLinkState();
        int addOutputSection(const QByteArray& name, quint32 type, quint32 flags);
        int findOutputSection(const QByteArray& name, int region = -2) const;
        bool appendInputSection(InputFile* file, int sec, int output, quint64 align);
        bool prepareLayoutSections(const QString& outPath);
        bool linkLayout(const QString& outPath);
        bool scanGot();
        bool placeLayoutSections();
        bool resolveSymbols();
        bool defineLayoutSymbols();
        bool fillVectors();
        bool resolveLayoutPosition(const QByteArray& reference, int position, quint64* value) const;
        bool allocateCommonSymbols();
        bool defineSymbol(const QByteArray& name, quint64 value, bool layoutSymbol = false);
        bool applyRelocations();
        quint64 sectionAddress(int section) const;
        QByteArray* sectionData(int section);
        bool resolveRegion(int index);
        bool placeRegion(int index);
        bool checkLayoutOverlaps();
        bool writeExecutable(const QString& outPath);
        bool extractArchiveSymbol(const QByteArray& name, bool* extractedNew);
        static int classForSection(const QByteArray& name, quint32 flags, quint32 type,
                                   ElfReader::Architecture arch);
        static QByteArray outputNameForClass(int classId, const QByteArray& section,
                                             ElfReader::Architecture arch);
        bool addFileFromData(const QByteArray& data, const QString& identifier);
        bool extractFromArchives();
        bool buildGot();
        quint64 armExidxKey(const InputRef& ref) const;
        void sortArmExidx();
        static QList<QByteArray> referencingFunctions(InputFile* file, const QByteArray& name);
        QByteArray generateEspAppDescriptor(const QString& outPath);

        static quint64 alignTo(quint64 val, quint64 align);
        static inline quint32 readBE32(const char* p) {
            return ((quint8)p[0] << 24) | ((quint8)p[1] << 16) | ((quint8)p[2] << 8) | (quint8)p[3];
        }
        static inline quint32 readLE32(const quint8* p) {
            return (p[3] << 24) | (p[2] << 16) | (p[1] << 8) | p[0];
        }
        static inline void writeLE32(quint8* p, quint32 val) {
            p[0] = val & 0xFF; p[1] = (val >> 8) & 0xFF; p[2] = (val >> 16) & 0xFF; p[3] = (val >> 24) & 0xFF;
        }
        static inline quint16 readLE16(const quint8* p) {
            return (p[1] << 8) | p[0];
        }
        static inline void writeLE16(quint8* p, quint16 val) {
            p[0] = val & 0xFF; p[1] = (val >> 8) & 0xFF;
        }

        void emit32(QByteArray& out, quint32 val);
        void emit16(QByteArray& out, quint16 val);
        void emitShdr(QByteArray& out, quint32 name, quint32 type, quint32 flags, quint32 addr,
                      quint32 off, quint32 size, quint32 link, quint32 info, quint32 align,
                      quint32 entsize);
    };

} // namespace Mil

#endif // MILELFLINKER_H
