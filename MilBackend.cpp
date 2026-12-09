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

#include "MilBackend.h"
#include "MicAst.h"
#include "MilArmv7Renderer.h"
#include "MilRv32Renderer.h"
#include "MilX86Renderer.h"
#include "MilElfLinker.h"
#include "MilCeeGen.h"
#include <QtDebug>
#include <QDir>

using namespace Mil;

static bool isInterfaceOnly(Mil::Declaration* module)
{
    // TODO: this needs a proper solution; the goal is to keep custom MIC$ impls
    for( Mil::Declaration* sub = module->subs; sub; sub = sub->next )
        if( sub->kind == Mil::Declaration::Procedure && !sub->extern_ )
            return false;
    return true;
}

static bool skipModule(Mil::Declaration* module)
{
    return module->generic || module->extern_ ||
            ( module->name == "MIC$" && isInterfaceOnly(module) );
}


QStringList Backend::compileX86(Mil::AstModel& mdl, const QString& outPath, bool dbg, bool indirectMain, bool cdeclRet)
{
    // x86 backend: generate ELF32 relocatable objects for each module
    mdl.calcMemoryLayouts(4 /*pointerWidth*/, 4 /*stackAlignment*/);

    QStringList objFiles;
    bool hasErrors = false;

    foreach( Mil::Declaration* module, mdl.getModulesInDependencyOrder() )
    {
        if( skipModule(module) )
            continue;

        // Reset all flags for this module's compile pass
        foreach( Mil::Declaration* m, mdl.getModules() )
        {
            m->translated = false;
            for (Mil::Declaration* sub = m->subs; sub; sub = sub->next) {
                if (sub->kind == Mil::Declaration::Procedure)
                    sub->validated = false;
                if (sub->kind == Mil::Declaration::TypeDecl && sub->getType()) {
                    foreach (Mil::Declaration* msub, sub->getType()->subs) {
                        if (msub->kind == Mil::Declaration::Procedure)
                            msub->validated = false;
                    }
                }
            }
        }

        Mil::X86::Renderer renderer(&mdl);
        renderer.setCdeclReturns(cdeclRet);
        renderer.setEmitDwarf(dbg);

        if( !renderer.renderModule(module) )
        {
            qCritical() << "error generating x86 code for module" << module->name
                        << ":" << renderer.errorMessage();
            hasErrors = true;
            break;
        }

        const QString objFile = QDir(outPath).absoluteFilePath(Mil::CeeGen::escapeFilename(module->name) + ".mob");

        if( !renderer.writeToFile(objFile) )
        {
            qCritical() << "cannot write object file" << objFile;
            hasErrors = true;
            break;
        }
        qDebug() << "  generated" << objFile;
        objFiles << objFile;
    }

    if( !hasErrors )
    {
        qDebug() << "micc: generated" << objFiles.size() << "x86 object files";

        // Generate main.o that calls all module inits in dependency order
        QByteArrayList moduleNames;
        foreach( Mil::Declaration* module, mdl.getRootModules() )
        {
            if( module->name == "MIC$" || module->extern_ )
                continue;
            moduleNames << module->name;
        }
        const QString mainObj = QDir(outPath).absoluteFilePath("main+.o");
        if( Mil::X86::Renderer::generateMainObject(moduleNames, mainObj, indirectMain) )
        {
            qDebug() << "  generated" << mainObj;
            objFiles << mainObj;
        }else
        {
            qCritical() << "cannot generate main+.o";
            objFiles.clear();
        }
    }else
        objFiles.clear();
    return objFiles;
}

QStringList Backend::compileRv32(Mil::AstModel& mdl, const QString& outPath, bool dbg, bool indirectMain, bool useRvAbi,
                       bool hasFloat, bool hasHwDiv, bool esp32)
{
    // RV32 backend: generate ELF relocatable objects for each module
    mdl.calcMemoryLayouts(4 /*pointerWidth*/, 4 /*stackAlignment*/);

    QStringList objFiles;
    bool hasErrors = false;

    foreach( Mil::Declaration* module, mdl.getModulesInDependencyOrder() )
    {
        if( skipModule(module) )
            continue;

        // Reset all flags for this module's compile pass
        foreach( Mil::Declaration* m, mdl.getModules() )
        {
            m->translated = false;
            for (Mil::Declaration* sub = m->subs; sub; sub = sub->next) {
                if (sub->kind == Mil::Declaration::Procedure)
                    sub->validated = false;
                if (sub->kind == Mil::Declaration::TypeDecl && sub->getType()) {
                    foreach (Mil::Declaration* msub, sub->getType()->subs) {
                        if (msub->kind == Mil::Declaration::Procedure)
                            msub->validated = false;
                    }
                }
            }
        }

        Mil::Rv32::Renderer renderer(&mdl);
        renderer.setEmitDwarf(dbg);
        renderer.setUseRvAbi(useRvAbi);
        renderer.setHasFloat(hasFloat);
        renderer.setHardwareDivide(hasHwDiv);

        if( !renderer.renderModule(module) )
        {
            qCritical() << "error generating RV32 code for module" << module->name
                        << ":" << renderer.errorMessage();
            hasErrors = true;
            break;
        }

        // a generated object carries the module interface, hence .mob
        const QString objFile = QDir(outPath).absoluteFilePath(
                    Mil::CeeGen::escapeFilename(module->name) + ".mob");

        if( !renderer.writeToFile(objFile) )
        {
            qCritical() << "cannot write object file" << objFile;
            hasErrors = true;
            break;
        }
        qDebug() << "  generated" << objFile;
        objFiles << objFile;
    }

    if( !hasErrors )
    {
        qDebug() << "micc: generated" << objFiles.size() << "RV32 ELF relocatable object files";

        // Generate main.o that calls all module inits in dependency order
        QByteArrayList moduleNames;
        foreach( Mil::Declaration* module, mdl.getRootModules() )
        {
            if( module->name == "MIC$" || module->extern_ )
                continue;
            moduleNames << module->name;
        }
        const QString mainObj = QDir(outPath).absoluteFilePath("main+.o");
        if( Mil::Rv32::Renderer::generateMainObject(moduleNames, mainObj, indirectMain, useRvAbi ))
        {
            qDebug() << "  generated" << mainObj;
            objFiles << mainObj;
        }else
        {
            qCritical() << "cannot generate main+.o";
            objFiles.clear();
        }
    }else
        objFiles.clear();
    return objFiles;
}

QStringList Backend::compileArm(Mil::AstModel& mdl, const QString& outPath, bool dbg, bool indirectMain, bool useAapcs, bool hasHwDiv)
{
    // ARMv7 backend: generate ELF relocatable objects for each module
    mdl.calcMemoryLayouts(4 /*pointerWidth*/, 4 /*stackAlignment*/);

    QStringList objFiles;
    bool hasErrors = false;

    foreach( Mil::Declaration* module, mdl.getModulesInDependencyOrder() )
    {
        if( skipModule(module) )
            continue;

        // Reset all flags for this module's compile pass
        foreach( Mil::Declaration* m, mdl.getModules() )
        {
            m->translated = false;
            for (Mil::Declaration* sub = m->subs; sub; sub = sub->next) {
                if (sub->kind == Mil::Declaration::Procedure)
                    sub->validated = false;
                if (sub->kind == Mil::Declaration::TypeDecl && sub->getType()) {
                    foreach (Mil::Declaration* msub, sub->getType()->subs) {
                        if (msub->kind == Mil::Declaration::Procedure)
                            msub->validated = false;
                    }
                }
            }
        }

        Mil::Arm::Renderer renderer(&mdl);
        renderer.setEmitDwarf(dbg);
        renderer.setUseAapcs(useAapcs);
        renderer.setHardwareDivide(hasHwDiv); // set false for Cortex-A8 (BeagleBone)

        if( !renderer.renderModule(module) )
        {
            qCritical() << "error generating ARM code for module" << module->name
                        << ":" << renderer.errorMessage();
            hasErrors = true;
            break;
        }

        const QString objFile = QDir(outPath).absoluteFilePath(
                    Mil::CeeGen::escapeFilename(module->name) + ".mob");

        if( !renderer.writeToFile(objFile) )
        {
            qCritical() << "cannot write object file" << objFile;
            hasErrors = true;
            break;
        }
        qDebug() << "  generated" << objFile;
        objFiles << objFile;
    }

    if( !hasErrors )
    {
        qDebug() << "micc: generated" << objFiles.size() << "ELF relocatable object files";

        // Generate main.o that calls all module inits in dependency order
        QByteArrayList moduleNames;
        foreach( Mil::Declaration* module, mdl.getRootModules() )
        {
            if( module->name == "MIC$" || module->extern_ )
                continue;
            moduleNames << module->name;
        }
        const QString mainObj = QDir(outPath).absoluteFilePath("main+.o");
        if( Mil::Arm::Renderer::generateMainObject(moduleNames, mainObj, indirectMain) )
        {
            qDebug() << "  generated" << mainObj;
            objFiles << mainObj;
        }else
        {
            qCritical() << "cannot generate main+.o";
            objFiles.clear();
        }
    }else
        objFiles.clear();
    return objFiles;
}

static QByteArray esp32LayoutSpec()
{
    return QByteArray(        
        // this is the version which was empirically found for the ESP32-P4 revision v1.0 (Olimex ESP32-P4-PC);
        // for other revisions it may be too conservative or need adjusting via --layout;
        // exclusions because of the L2 cache region, the unstable top, the stack between .bss and .data , and the 0x4FF7F000 – 0x4FF80000 scratch page;
        // the safe areas depend on the silicon revision, because the L2 cache moved between revisions; on revision v1.x, both the bottom 128 KB and the top region are unusable.
        "entry _start\n"
        "memory IROM at 0x40010000 size 16M rx\n"
        "memory DROM follows IROM align 64K size 16M r\n"
        "memory SRAM_LO at 0x4FF20000 size 0x5D000 rw\n"    // .bss   4FF20000-4FF7D000
        "memory SRAM_ST at 0x4FF7D000 size 0x2000 rwx\n"    // stack  4FF7D000-4FF7F000
        "memory SRAM_HI at 0x4FF80000 size 0x2C000 rwx\n"   // .data  4FF80000-4FFAC000
        "place section \".vectab\" in IROM\n"
        "place section \".text.start\" in IROM\n"
        "place text in IROM\n"
        "place section \".rodata_desc\" in DROM\n"
        "place rodata in DROM\n"
        "place init in DROM\n"
        "place bss in SRAM_LO\n"
        "place data in SRAM_HI\n"
        "discard unwind\n"
        "stack 8K in SRAM_ST\n"
        );
}

static QByteArray baseLayoutSpec(quint64 base)
{
    const quint64 half = (0x100000000ULL - base) / 2;
    return QString::fromLatin1(
        "memory CODE at 0x%1 size 0x%2 rx\n"
          "memory DATA follows CODE align 4K size 0x%2 rw\n"
          "place section \".multiboot\" in CODE\n"
          "place text in CODE at 0x%3\n"
          "place rodata in CODE\n"
          "place init in CODE\n"
          "place data in DATA\n"
        "place bss in DATA\n"
          "discard unwind\n")
          .arg(QString::number(base, 16))
          .arg(QString::number(half, 16))
          .arg(QString::number(base + 0x20, 16)).toLatin1();
}

bool Backend::linkExecutable(const QStringList& objFiles, const QStringList& libDirs,
                           const QStringList& linkLibs, const QStringList& linkObjs,
                           const QString& exePath,
                           bool esp32, qint64 baseAddress, const QString& layoutFile)
{
    if( objFiles.isEmpty() )
    {
        qCritical() << "link error: no object files to link";
        return false;
    }

    Mil::ElfLinker linker;
    if( !layoutFile.isEmpty() )
    {
        QFile f(layoutFile);
        if( !f.open(QIODevice::ReadOnly) )
        {
            qCritical().noquote() << "link error: cannot open layout spec" << layoutFile;
            return false;
        }
        if( !linker.setLayoutSpec(f.readAll()) )
        {
            qCritical().noquote() << "link error:" << linker.errorMessage();
            return false;
        }
    }
    else if( esp32 || baseAddress >= 0 )
    {
        const QByteArray spec = esp32 ? esp32LayoutSpec() :
            baseLayoutSpec((quint64)baseAddress);
        if( !linker.setLayoutSpec(spec) )
        {
            qCritical().noquote() << "link error:" << linker.errorMessage();
            return false;
        }
    }

    // Add all compiler-generated object files
    for( int i = 0; i < objFiles.size(); i++ )
    {
        if( !linker.addFile(objFiles[i]) )
        {
            qCritical().noquote() << "link error:" << linker.errorMessage();
            return false;
        }
    }

    // Add the foreign object files given as positional arguments
    for( int i = 0; i < linkObjs.size(); i++ )
    {
        qDebug() << "  linking" << linkObjs[i];
        if( !linker.addFile(linkObjs[i]) )
        {
            qCritical().noquote() << "link error:" << linker.errorMessage();
            return false;
        }
    }

    // Add archive libraries specified by -l, searching in -L directories
    for( int i = 0; i < linkLibs.size(); i++ )
    {
        const QString libName = "lib" + linkLibs[i] + ".a";
        bool found = false;
        for( int j = 0; j < libDirs.size(); j++ )
        {
            const QString path = QDir(libDirs[j]).absoluteFilePath(libName);
            if( QFile::exists(path) )
            {
                qDebug() << "  linking archive" << path;
                if( !linker.addArchive(path) )
                {
                    qCritical().noquote() << "link error:" << linker.errorMessage();
                    return false;
                }
                found = true;
                break;
            }
        }
        if( !found )
        {
            qCritical() << "cannot find library -l" + linkLibs[i]
                        << "(searched:" << libDirs.join(", ") << ")";
            return false;
        }
    }

    qDebug() << "micc: linking" << exePath;
    QFile::remove(exePath); // no stale executable on error
    if( !linker.link(exePath) )
    {
        qCritical().noquote() << "link error:" << linker.errorMessage();
        QFile::remove(exePath);
        return false;
    }
    qDebug() << "micc: successfully linked" << exePath;
    return true;
}
