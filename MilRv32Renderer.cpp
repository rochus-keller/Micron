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

// This is a pretty direct translation of MilArmv7Renderer to RV32 with options for the ESP32-P4, C3, C5 and C6

#include "MilRv32Renderer.h"
#include "MicAtom.h"
#include "MilAstSerializer.h"
#include "MilRenderer.h"
#include <QtDebug>
#include <QFile>
#include <QBuffer>
#include <QFileInfo>
using namespace Mil;
using namespace Vm;
using namespace Rv32;

static const int Slot4 = 4;  // i4, u4, r4, p
static const int Slot8 = 8;  // i8, u8, r8, pp

// Convert Micron symbol names to ELF-compatible names: module!proc -> module$proc
static inline QByteArray elfSymName(const QByteArray& micronName)
{
    QByteArray result = micronName;
    result.replace('!', '$');
    return result;
}

// Frame layout:
//   [arguments]    FP + 8 + argOffset   (pushed by caller)
//   [saved RA]     FP + 4
//   [saved FP]     FP + 0               <- FP points here
//   [locals]       FP - localsSize ... FP - 4
//   [eval stack]   SP (grows downward)
static const int FP_TO_ARGS = 8;

Renderer::Renderer(AstModel* mdl)
    : d_mdl(mdl), d_code(mdl, 4, 4), d_hasFloat(true), d_emitDwarf(false), d_useRvAbi(false), d_hasHwDiv(true),
      d_dwarf(0), d_localsSize(0), d_argsSize(0), d_returnSize(0),
      d_textSymIdx(0), d_dataSymIdx(0), d_rodataSymIdx(0), d_globalsSymIdx(0),
      d_exceptionChainSymIdx(0), d_exceptionNilSymIdx(0), d_printStrSymIdx(0), d_exitSymIdx(0),
      d_unhandledExceptionMsgOff(-1),
      d_elf(ElfWriter::ArchRISCV), d_currentModule(0), d_materializing(false),
      d_deferProc(true), d_parkIntUsed(0), d_parkFloatUsed(0)
{
    d_emitter.setHook(this);
    d_code.setReverseArguments(true);
    memset(&d_sections, 0, sizeof(d_sections));
    d_code.registerExternals();
}

quint32 Renderer::getOrCreateExtSymbol(int procIdx)
{
    if (d_extProcSymbols.contains(procIdx))
        return d_extProcSymbols[procIdx];

    Vm::Procedure* proc = d_code.getProc(procIdx);
    Q_ASSERT(proc && proc->decl);

    // Foreign procedure with an explicit C linker name: use it verbatim.
    ForeignSym fs = proc->decl->foreignSym();
    QByteArray name;
    if (fs.kind == ForeignSym::Named)
        name = fs.name;
    else if (proc->decl->kind == Declaration::Module)
        name = elfSymName(proc->decl->name + QByteArray("$begin$"));
    else
        name = elfSymName(proc->decl->toPath());
    quint32 symIdx = d_elf.addSymbol(name, 0, 0, 0, STB_GLOBAL, STT_FUNC);
    d_extProcSymbols[procIdx] = symIdx;
    return symIdx;
}

quint32 Renderer::getOrCreateExceptionChainSymbol()
{
    if (!d_exceptionChainSymIdx) {
        static const quint16 SHN_COMMON = 0xFFF2;
        d_exceptionChainSymIdx = d_elf.addSymbol("MIC$$exchain", SHN_COMMON, 4, 4,
                                                  STB_GLOBAL, STT_OBJECT);
    }
    return d_exceptionChainSymIdx;
}

quint32 Renderer::getOrCreateExceptionNilSymbol()
{
    if (!d_exceptionNilSymIdx) {
        static const quint16 SHN_COMMON = 0xFFF2;
        d_exceptionNilSymIdx = d_elf.addSymbol("MIC$$exnil", SHN_COMMON, 4, 4,
                                                STB_GLOBAL, STT_OBJECT);
    }
    return d_exceptionNilSymIdx;
}

quint32 Renderer::getOrCreateRuntimeSymbol(quint32& cache, const char* name)
{
    if (!cache)
        cache = d_elf.addSymbol(name, 0, 0, 0, STB_GLOBAL, STT_FUNC);
    return cache;
}

quint32 Renderer::getUnhandledExceptionMessage()
{
    if (d_unhandledExceptionMsgOff < 0) {
        static const char message[] = "unhandled exception\n";
        d_unhandledExceptionMsgOff = d_elf.sectionSize(d_sections.rodata);
        d_elf.appendToSection(d_sections.rodata, message, sizeof(message));
    }
    return d_unhandledExceptionMsgOff;
}

void Renderer::emitUnhandledException()
{
    quint32 msgOff = getUnhandledExceptionMessage();
    loadAddr(T0, d_rodataSymIdx, msgOff);
    pushReg(T0);
    emitExternCall(getOrCreateRuntimeSymbol(d_printStrSymIdx, "MIC$$printStr"), 4, 0);

    loadImm32(T0, 1);
    pushReg(T0);
    emitExternCall(getOrCreateRuntimeSymbol(d_exitSymIdx, "MIC$$exit"), 4, 0);
}

static const int MaxExtensions = 16;

quint32 Renderer::getOrEmitVtable(int vtableIdx)
{
    if (d_vtableOffsets.contains(vtableIdx))
        return d_vtableOffsets[vtableIdx];

    Vm::Vtable* vt = d_code.getVtable(vtableIdx);
    Q_ASSERT(vt);

    Type* vtType = vt->type ? vt->type->deref() : 0;
    const bool isInterface = vtType && vtType->kind == Type::Interface;

    // Collect slot -> method decl by scanning each declaring module for bound procs whose receiver is the type decl
    QMap<int, Declaration*> slotDecls;
    for (Type* t = vtType; t; ) {
        Declaration* td = t->decl;
        Declaration* mod = td ? td->getModule() : 0;
        for (Declaration* m = mod ? mod->subs : 0; m; m = m->next) {
            if (m->kind == Declaration::Procedure && m->typebound && !m->forward
                    && m->outer == td && m->getPd()
                    && !slotDecls.contains(m->getPd()->slot))
                slotDecls[m->getPd()->slot] = m;
        }
        Type* b = t->getType();
        t = b ? b->deref() : 0;
    }
    quint32 nslots = (quint32)vt->methods.size();
    if (!slotDecls.isEmpty())
        nslots = qMax(nslots, (quint32)(slotDecls.lastKey() + 1));

    // Collect ancestor vtable indices (self at index 0, parent at 1, etc.)
    // Walk the Type hierarchy instead of Vtable.parent because parent links
    // are NULL when the base type is from an imported module.
    QList<int> ancestors;
    if( !isInterface )
    {
        Type* curType = vt->type;
        while (curType) {
            int idx = d_code.findVtableIdx(curType);
            if (idx >= 0) {
                if (idx != vtableIdx)
                    getOrEmitVtable(idx);
                ancestors.append(idx);
            }
            Type* baseType = curType->getType();
            curType = baseType ? baseType->deref() : nullptr;
        }
    }

    quint32 curSize = d_elf.sectionSize(d_sections.rodata);
    quint32 pad = (4 - (curSize & 3)) & 3;
    if (pad > 0) {
        char zeros[4] = {0};
        d_elf.appendToSection(d_sections.rodata, zeros, pad);
    }

    // Interface vtables contain only method entries.
    quint32 vtableOff = d_elf.sectionSize(d_sections.rodata) + (isInterface ? 0 : MaxExtensions * 4);
    d_vtableOffsets[vtableIdx] = vtableOff;

    if( !isInterface )
    {
        // Emit extension level array (MaxExtensions entries at negative offsets).
        int extlev = ancestors.size() - 1;
        for (int k = MaxExtensions - 1; k >= 0; k--) {
            quint32 entryPos = d_elf.sectionSize(d_sections.rodata);
            quint32 zero = 0;
            d_elf.appendToSection(d_sections.rodata, (const char*)&zero, 4);
            if (k <= extlev) {
                int ancestorIdx = ancestors[extlev - k];
                // Use canonical global vtable symbol so cross-module isinst works
                quint32 vtSym = getOrCreateVtableSymbol(ancestorIdx);
                d_fixups.recordRodataRef(entryPos, vtSym, 0);
            }
        }

        Q_ASSERT(d_elf.sectionSize(d_sections.rodata) == vtableOff);
    }

    for (quint32 i = 0; i < nslots; i++) {
        quint32 zero = 0;
        d_elf.appendToSection(d_sections.rodata, (const char*)&zero, 4);
        int procIdx = -1;
        if (i < vt->methods.size() && vt->methods[i]) {
            for (int p = 0; p < d_code.procCount(); p++) {
                if (d_code.getProc(p) == vt->methods[i]) {
                    procIdx = p;
                    break;
                }
            }
        }
        if (procIdx >= 0) {
            quint32 symIdx;
            if (d_procSymbols.contains(procIdx))
                symIdx = d_procSymbols[procIdx];
            else
                symIdx = getOrCreateExtSymbol(procIdx);
            d_fixups.recordRodataRef(vtableOff + i * 4, symIdx);
        } else {
            // Method not translated in this module (inherited or unused here):
            // bound procs are exported as GLOBAL symbols by their defining
            // module, so reference the implementing decl by name.
            Declaration* decl = 0;
            if (i < vt->methods.size() && vt->methods[i] && vt->methods[i]->decl)
                decl = vt->methods[i]->decl;
            else if (slotDecls.contains((int)i))
                decl = slotDecls[(int)i];
            if (decl) {
                quint32 symIdx = d_elf.addSymbol(elfSymName(decl->toPath()),
                                                 0, 0, 0, STB_GLOBAL, STT_FUNC);
                d_fixups.recordRodataRef(vtableOff + i * 4, symIdx);
            }
        }
    }
    d_vtableOffsets[vtableIdx] = vtableOff;
    return vtableOff;
}

quint32 Renderer::getOrCreateVtableSymbol(int vtableIdx)
{
    if (d_vtableSymbols.contains(vtableIdx))
        return d_vtableSymbols[vtableIdx];

    Vm::Vtable* vt = d_code.getVtable(vtableIdx);
    Q_ASSERT(vt && vt->type && vt->type->decl);

    QByteArray symName = elfSymName(vt->type->decl->toPath()) + "$vtab$";
    Declaration* declaringModule = vt->type->decl->getModule();

    quint32 symIdx;
    if (declaringModule == d_currentModule) {
        quint32 vtOff = d_vtableOffsets.value(vtableIdx, 0);
        symIdx = d_elf.addSymbol(symName, d_sections.rodata, vtOff, 0, STB_GLOBAL, STT_OBJECT);
    } else {
        symIdx = d_elf.addSymbol(symName, 0, 0, 0, STB_GLOBAL, STT_OBJECT);
    }
    d_vtableSymbols[vtableIdx] = symIdx;
    return symIdx;
}

void Renderer::emitVtableFixupAt(Register destReg, quint32 offset, Type* t,
                                  const char* memData, quint32 memSize)
{
    while (t && t->kind == Type::NameRef)
        t = t->getType();
    if (!t)
        return;

    Emitter& em = d_emitter;
    FixupTracker& fix = d_fixups;

    if (t->kind == Type::Object && offset + 4 <= memSize) {
        quint32 rawVtBits = 0;
        memcpy(&rawVtBits, memData + offset, 4);
        if (rawVtBits) {
            int vtIdx = -1;
            for (int i = 0; i < d_code.vtableCount(); i++) {
                quint32 vtLow;
                Vtable* vt = d_code.getVtable(i);
                memcpy(&vtLow, &vt, 4);
                if (vtLow == rawVtBits) {
                    vtIdx = i;
                    break;
                }
            }
            if (vtIdx >= 0) {
                quint32 vtOff = getOrEmitVtable(vtIdx);
                // Load vtable address into T4 via LUI+ADDI with relocation
                parkPending();
                quint32 luiOff = em.currentPosition();
                em.lui(T4, 0);
                em.addi(T4, T4, 0);
                fix.recordAbsAddr(luiOff, d_rodataSymIdx, vtOff);
                // Store vtable pointer at destReg + offset
                if (offset == 0) {
                    em.sw(T4, destReg, 0);
                } else if ((qint32)offset >= -2048 && (qint32)offset <= 2047) {
                    em.sw(T4, destReg, (qint32)offset);
                } else {
                    loadImm32(T5, offset);
                    em.add(T5, destReg, T5);
                    em.sw(T4, T5, 0);
                }
            }
        }
        foreach (Declaration* field, t->subs) {
            if (field->kind == Declaration::Field) {
                Type* ft = field->getType();
                while (ft && ft->kind == Type::NameRef)
                    ft = ft->getType();
                if (ft && ft->objectInit)
                    emitVtableFixupAt(destReg, offset + field->f.off, ft, memData, memSize);
            }
        }
    } else if (t->kind == Type::Struct) {
        foreach (Declaration* field, t->subs) {
            if (field->kind == Declaration::Field) {
                Type* ft = field->getType();
                while (ft && ft->kind == Type::NameRef)
                    ft = ft->getType();
                if (ft && ft->objectInit)
                    emitVtableFixupAt(destReg, offset + field->f.off, ft, memData, memSize);
            }
        }
    } else if (t->kind == Type::Array && t->len != 0) {
        Type* et = t->getType();
        while (et && et->kind == Type::NameRef)
            et = et->getType();
        if (et && et->objectInit) {
            quint32 elemSize = et->getByteSize(4);
            for (int i = 0; i < t->len; i++) {
                emitVtableFixupAt(destReg, offset + i * elemSize, et, memData, memSize);
            }
        }
    }
}

void Renderer::emitVtableFixups(Register destReg, const Vm::Template& tmpl)
{
    if (tmpl.type && tmpl.type->objectInit && tmpl.mem.size() >= 4) {
        emitVtableFixupAt(destReg, 0, tmpl.type, tmpl.mem.data(), tmpl.mem.size());
    }
}

void Renderer::initDataVtable(Type* t, quint32 baseOff)
{
    while (t && t->kind == Type::NameRef)
        t = t->getType();
    if (!t)
        return;

    // RISC-V relocation type for absolute 32-bit
    static const quint8 R_RISCV_32 = 1;

    if (t->kind == Type::Object) {
        int vtIdx = d_code.findVtableIdx(t);
        if (vtIdx >= 0) {
            quint32 vtOff = getOrEmitVtable(vtIdx);
            d_elf.addRelocation(d_sections.relData, baseOff, d_rodataSymIdx, R_RISCV_32, vtOff);
        }
        foreach (Declaration* field, t->subs) {
            if (field->kind == Declaration::Field) {
                Type* ft = field->getType();
                while (ft && ft->kind == Type::NameRef)
                    ft = ft->getType();
                if (ft && ft->objectInit)
                    initDataVtable(ft, baseOff + field->f.off);
            }
        }
    } else if (t->kind == Type::Struct) {
        foreach (Declaration* field, t->subs) {
            if (field->kind == Declaration::Field) {
                Type* ft = field->getType();
                while (ft && ft->kind == Type::NameRef)
                    ft = ft->getType();
                if (ft && ft->objectInit)
                    initDataVtable(ft, baseOff + field->f.off);
            }
        }
    } else if (t->kind == Type::Array && t->len != 0) {
        Type* et = t->getType();
        while (et && et->kind == Type::NameRef)
            et = et->getType();
        if (et && et->objectInit) {
            quint32 elemSize = et->getByteSize(4);
            for (int i = 0; i < t->len; i++) {
                initDataVtable(et, baseOff + i * elemSize);
            }
        }
    }
}

void Renderer::initGlobalVarVtables(Declaration* module)
{
    QList<Declaration*> vars = module->getVars();
    for (int v = 0; v < vars.size(); v++) {
        Declaration* var = vars[v];
        Type* t = var->getType();
        while (t && t->kind == Type::NameRef)
            t = t->getType();
        if (t && t->objectInit)
            initDataVtable(t, var->off);
    }
}

void Renderer::emitRuntimeVtableInit(Type* t, quint32 baseOff)
{
    while (t && t->kind == Type::NameRef)
        t = t->getType();
    if (!t)
        return;

    Emitter& em = d_emitter;
    FixupTracker& fix = d_fixups;

    if (t->kind == Type::Object) {
        int vtIdx = d_code.findVtableIdx(t);
        if (vtIdx >= 0) {
            quint32 vtOff = getOrEmitVtable(vtIdx);
            // Load address of global var at baseOff in MIC$GLOBALS
            parkPending();
            quint32 luiOff0 = em.currentPosition();
            em.lui(T0, 0);
            em.addi(T0, T0, 0);
            fix.recordAbsAddr(luiOff0, d_globalsSymIdx, baseOff);

            // Load address of vtable in .data
            parkPending();
            quint32 luiOff1 = em.currentPosition();
            em.lui(T1, 0);
            em.addi(T1, T1, 0);
            fix.recordAbsAddr(luiOff1, d_rodataSymIdx, vtOff);

            // Store vtable pointer
            em.sw(T1, T0, 0);
        }
        foreach (Declaration* field, t->subs) {
            if (field->kind == Declaration::Field) {
                Type* ft = field->getType();
                while (ft && ft->kind == Type::NameRef)
                    ft = ft->getType();
                if (ft && ft->objectInit)
                    emitRuntimeVtableInit(ft, baseOff + field->f.off);
            }
        }
    } else if (t->kind == Type::Struct) {
        foreach (Declaration* field, t->subs) {
            if (field->kind == Declaration::Field) {
                Type* ft = field->getType();
                while (ft && ft->kind == Type::NameRef)
                    ft = ft->getType();
                if (ft && ft->objectInit)
                    emitRuntimeVtableInit(ft, baseOff + field->f.off);
            }
        }
    } else if (t->kind == Type::Array && t->len != 0) {
        Type* et = t->getType();
        while (et && et->kind == Type::NameRef)
            et = et->getType();
        if (et && et->objectInit) {
            quint32 elemSize = et->getByteSize(4);
            for (int i = 0; i < t->len; i++) {
                emitRuntimeVtableInit(et, baseOff + i * elemSize);
            }
        }
    }
}

void Renderer::emitGlobalVarVtableInits(Declaration* module)
{
    QList<Declaration*> vars = module->getVars();
    for (int v = 0; v < vars.size(); v++) {
        Declaration* var = vars[v];
        Type* t = var->getType();
        while (t && t->kind == Type::NameRef)
            t = t->getType();
        if (t && t->objectInit)
            emitRuntimeVtableInit(t, var->off);
    }
}

quint32 Renderer::getOrEmitTemplate(quint32 templateIdx)
{
    if (d_templateOffsets.contains(templateIdx))
        return d_templateOffsets[templateIdx];

    const Vm::Template& tmpl = d_code.getTemplate(templateIdx);
    quint32 tmplSize = tmpl.mem.size();

    quint32 curSize = d_elf.sectionSize(d_sections.rodata);
    quint32 pad = (4 - (curSize & 3)) & 3;
    if (pad > 0) {
        char zeros[4] = {0};
        d_elf.appendToSection(d_sections.rodata, zeros, pad);
    }
    quint32 tmplOff = d_elf.sectionSize(d_sections.rodata);
    d_elf.appendToSection(d_sections.rodata, tmpl.mem.data(), tmplSize);
    d_templateOffsets[templateIdx] = tmplOff;
    return tmplOff;
}

Renderer::~Renderer()
{
    clearLabels();
    delete d_dwarf;
}

bool Renderer::renderModule(Declaration* module)
{
    Q_ASSERT(module && module->kind == Declaration::Module);
    d_currentModule = module;
    d_exceptionChainSymIdx = 0;
    d_exceptionNilSymIdx = 0;
    d_printStrSymIdx = 0;
    d_exitSymIdx = 0;
    d_unhandledExceptionMsgOff = -1;

    if (!d_code.compile(module))
        return setError(QString("VmCode compilation failed for module %1").arg(QString(module->name)));

    for (Declaration* d = module->subs; d; d = d->next) {
        if (d->kind == Declaration::Procedure && !d->forward && !d->extern_ && !d->foreign_) {
            if (d_code.findProc(d) < 0) {
                if (!d_code.compileProc(d))
                    return setError(QString("VmCode compilation failed for procedure %1").arg(QString(d->toPath())));
            }
        }
        if (d->kind == Declaration::TypeDecl && d->getType()) {
            Type* t = d->getType();
            if (t->kind == Type::Object || t->kind == Type::Struct) {
                foreach (Declaration* sub, t->subs) {
                    if (sub->kind == Declaration::Procedure && !sub->forward && !sub->extern_ && !sub->foreign_) {
                        if (d_code.findProc(sub) < 0) {
                            if (!d_code.compileProc(sub))
                                return setError(QString("VmCode compilation failed for procedure %1").arg(QString(sub->toPath())));
                        }
                    }
                }
            }
        }
    }

    // The C calling convention uses the soft-float ABI.
    if (d_hasFloat && !d_useRvAbi)
        d_elf.setElfFlags(0x4); // EF_RISCV_FLOAT_ABI_DOUBLE
    else
        d_elf.setElfFlags(0x0); // EF_RISCV_FLOAT_ABI_SOFT

    d_sections = d_elf.createStandardSections();
    d_sections.micronMod = d_elf.addSection(QByteArray(".micron.mod"), SHT_PROGBITS, 0, 1);

    d_textSymIdx = d_elf.addSectionSymbol(d_sections.text);
    d_dataSymIdx = d_elf.addSectionSymbol(d_sections.data);
    d_rodataSymIdx = d_elf.addSectionSymbol(d_sections.rodata);

    // Create DWARF debug sections and their LOCAL section symbols BEFORE any
    // GLOBAL symbols are added.  ElfWriter::addSymbol inserts LOCAL symbols
    // before globals, which shifts global indices.  By creating debug section
    // symbols here, we ensure no already-emitted relocations are invalidated.
    if (d_emitDwarf) {
        delete d_dwarf;
        d_dwarf = new DwarfEmitter(d_elf,ElfWriter::ArchRISCV);
        QByteArray srcFile = module->name + ".mic";
        QByteArray srcDir;
        if (module->md && !module->md->source.isEmpty())
        {
            QFileInfo info(module->md->source);
            srcDir = info.absolutePath().toUtf8();
            srcFile = info.fileName().toUtf8();
        }
        d_dwarf->beginCompilationUnit(srcFile, srcDir);
    }

    quint32 varMemSize = d_mdl->getVarMemSize();
    if (varMemSize > 0) {
        static const quint16 SHN_COMMON = 0xFFF2;
        d_globalsSymIdx = d_elf.addSymbol("MIC$GLOBALS", SHN_COMMON,
                                           4, varMemSize,
                                           STB_GLOBAL, STT_OBJECT);
    }

    // Reserve 4 bytes in .data for module init guard
    quint32 initGuardOff = d_elf.sectionSize(d_sections.data);
    {
        quint32 zero = 0;
        d_elf.appendToSection(d_sections.data, (const char*)&zero, 4);
    }

    struct ProcInfo {
        Declaration* decl;
        int codeIdx;
    };
    QList<ProcInfo> allProcs;

    {
        int idx = d_code.findProc(module);
        if (idx >= 0) {
            ProcInfo pi;
            pi.decl = module;
            pi.codeIdx = idx;
            allProcs.append(pi);
        }
    }

    for (Declaration* d = module->subs; d; d = d->next) {
        if (d->kind == Declaration::Procedure && !d->forward && !d->entryPoint) {
            int idx = d_code.findProc(d);
            if (idx >= 0) {
                ProcInfo pi;
                pi.decl = d;
                pi.codeIdx = idx;
                allProcs.append(pi);
            }
        }
        if (d->kind == Declaration::TypeDecl && d->getType()) {
            Type* t = d->getType();
            if (t->kind == Type::Object || t->kind == Type::Struct) {
                foreach (Declaration* sub, t->subs) {
                    if (sub->kind == Declaration::Procedure && !sub->forward) {
                        int idx = d_code.findProc(sub);
                        if (idx >= 0) {
                            ProcInfo pi;
                            pi.decl = sub;
                            pi.codeIdx = idx;
                            allProcs.append(pi);
                        }
                    }
                }
            }
        }
    }

    for (int i = 0; i < allProcs.size(); i++) {
        Declaration* d = allProcs[i].decl;
        QByteArray name;
        if (d->kind == Declaration::Module)
            name = elfSymName(d->name + QByteArray("$begin$"));
        else
            name = elfSymName(d->toPath());

        // In RV-ABI mode, all procedures must be GLOBAL so the linker can resolve cross-module references.
        // Bound procedures are always GLOBAL as well so they can be reverenced in vtables of other modules.
        bool isExported = (d->kind == Declaration::Module) || d->public_ || d->typebound || d_useRvAbi;
        quint8 binding = isExported ? STB_GLOBAL : STB_LOCAL;

        quint32 symIdx = d_elf.addSymbol(name, d_sections.text, 0, 0, binding, STT_FUNC);
        d_procSymbols[allProcs[i].codeIdx] = symIdx;
    }

    for (int i = 0; i < allProcs.size(); i++) {
        int procIdx = allProcs[i].codeIdx;
        Procedure* proc = d_code.getProc(procIdx);
        Q_ASSERT(proc);

        d_procTextOffsets[procIdx] = d_emitter.currentPosition();
        d_elf.setSymbolValue(d_procSymbols[procIdx], d_emitter.currentPosition());

        quint32 procStartPC = d_emitter.currentPosition();
        d_frameInstructions.clear();

        Rv32::Label initSkipLabel;
        bool isModuleInit = (allProcs[i].decl->kind == Declaration::Module);
        if (isModuleInit) {
            // Load guard address via LUI+ADDI with relocation
            materializePending();
            quint32 luiOff = d_emitter.currentPosition();
            d_emitter.lui(T0, 0);
            d_emitter.addi(T0, T0, 0);
            d_fixups.recordAbsAddr(luiOff, d_dataSymIdx, initGuardOff);
            // Load guard value
            d_emitter.lw(T1, T0, 0);
            // Test: if already initialized, skip
            d_emitter.bne(T1, Zero, initSkipLabel);
            // Mark as initialized
            d_emitter.addi(T1, Zero, 1);
            d_emitter.sw(T1, T0, 0);

            if (d_globalsSymIdx)
                emitGlobalVarVtableInits(allProcs[i].decl);

            // NOTE: Import $begin$ calls are NOT emitted here because RV32's JAL
            // clobbers RA before the procedure prologue (emitted by renderProcedure)
            // has a chance to save it. The MIL bytecode body already contains
            // the import init calls, so they are emitted by renderProcedure instead.
        }

        if (!renderProcedure(*proc, procIdx))
            return false;

        if (isModuleInit) {
            d_emitter.bind(initSkipLabel);
            recordFrameInstruction(DwarfEmitter::FrameInstruction::DefineCfa,Sp,0);
            recordFrameInstruction(DwarfEmitter::FrameInstruction::SameValue,Ra);
            recordFrameInstruction(DwarfEmitter::FrameInstruction::SameValue,Fp);
            d_emitter.ret();
        }

        if (d_dwarf) {
            Declaration* decl = allProcs[i].decl;
            quint32 procEndPC = d_emitter.currentPosition();

            QByteArray procName;
            if (decl->kind == Declaration::Module)
                procName = decl->name + "$begin$";
            else
                procName = decl->toPath();

            quint32 declLine = decl->pos.line();
            d_dwarf->addSubprogram(procName, procStartPC, procEndPC, declLine);
            d_dwarf->setFrameInstructions(d_frameInstructions);

            if (declLine > 0)
                d_dwarf->addLineEntry(procStartPC, declLine);

            if (decl->kind == Declaration::Procedure) {
                QList<Declaration*> params = decl->getParams();
                for (int p = 0; p < params.size(); p++) {
                    Declaration* param = params[p];
                    quint32 typeRef = d_dwarf->getOrCreateType(param->getType());
                    qint32 fpOff = FP_TO_ARGS + param->off;
                    d_dwarf->addParameter(param->name, fpOff, typeRef);
                }

                QList<Declaration*> locals = decl->getLocals();
                for (int l = 0; l < locals.size(); l++) {
                    Declaration* loc = locals[l];
                    quint32 typeRef = d_dwarf->getOrCreateType(loc->getType());
                    qint32 fpOff = -((qint32)d_localsSize) + loc->off;
                    d_dwarf->addLocalVariable(loc->name, fpOff, typeRef);
                }
            }

            if (decl->kind == Declaration::Procedure && !decl->forward) {
                ProcedureData* pd = decl->getPd();
                if (pd && pd->end.isValid())
                    d_dwarf->addLineEntry(procEndPC > 0 ? procEndPC - 4 : 0, pd->end.line());
            }

            d_dwarf->endSubprogram();
        }
    }

    d_elf.appendToSection(d_sections.text, d_emitter.machineCode());

    // Ensure every object type declared in this module has its vtable emitted and its
    // canonical GLOBAL symbol defined, even if no code in this module references it.
    for (int vi = 0; vi < d_code.vtableCount(); vi++) {
        Vm::Vtable* vt = d_code.getVtable(vi);
        Type* vtType = vt && vt->type ? vt->type->deref() : 0;
        if (vtType && vtType->kind != Type::Interface && vt->type->decl &&
                vt->type->decl->getModule() == d_currentModule) {
            getOrEmitVtable(vi);
            getOrCreateVtableSymbol(vi);
        }
    }

    d_fixups.generateRelocations(d_elf, d_sections.relText, d_sections.relData, d_sections.relRodata);

    // Serialize the module's public interface as MIL text into the .micron.mod section
    QByteArray modContent;
    {
        QBuffer buf(&modContent);
        buf.open(QIODevice::WriteOnly);
        IlAsmRenderer ir(&buf, false);
        AstSerializer::renderInterface(&ir, module);
        buf.close();
    }
    d_elf.appendToSection(d_sections.micronMod, modContent);

    if (d_dwarf) {
        QList<Declaration*> vars = module->getVars();
        for (int v = 0; v < vars.size(); v++) {
            Declaration* var = vars[v];
            quint32 typeRef = d_dwarf->getOrCreateType(var->getType());
            d_dwarf->addModuleVariable(var->name, var->off, typeRef, var->pos.line());
        }
    }

    if (d_dwarf) {
        d_dwarf->endCompilationUnit();
        d_dwarf->finalize(d_textSymIdx, d_dataSymIdx, d_globalsSymIdx);
    }

    return true;
}

bool Renderer::writeToFile(const QString& filename)
{
    return d_elf.write(filename);
}

QByteArray Renderer::toByteArray()
{
    return d_elf.toByteArray();
}

void Renderer::emitPrologue(quint32 localsSize)
{
    Emitter& em = d_emitter;
    d_pending.clear(); d_parkIntUsed = 0; d_parkFloatUsed = 0;

    if (d_useRvAbi) {
        // RISC-V ABI mode: dump a0-a7 (32 bytes) so args are at FP+8.
        em.addi(Sp, Sp, -32);
        recordFrameInstruction(DwarfEmitter::FrameInstruction::DefineCfa,Sp,32);
        em.sw(A0, Sp, 0);
        em.sw(A1, Sp, 4);
        em.sw(A2, Sp, 8);
        em.sw(A3, Sp, 12);
        em.sw(A4, Sp, 16);
        em.sw(A5, Sp, 20);
        em.sw(A6, Sp, 24);
        em.sw(A7, Sp, 28);
    }
    // Save RA and FP
    em.addi(Sp, Sp, -8);
    recordFrameInstruction(DwarfEmitter::FrameInstruction::DefineCfa,Sp,d_useRvAbi ? 40 : 8);
    em.sw(Ra, Sp, 4);  // saved RA at FP+4
    recordFrameInstruction(DwarfEmitter::FrameInstruction::SaveRegister,Ra,d_useRvAbi ? -36 : -4);
    em.sw(Fp, Sp, 0);  // saved FP at FP+0
    recordFrameInstruction(DwarfEmitter::FrameInstruction::SaveRegister,Fp,d_useRvAbi ? -40 : -8);
    em.mv(Fp, Sp);  // FP = SP
    recordFrameInstruction(DwarfEmitter::FrameInstruction::DefineCfa,Fp,d_useRvAbi ? 40 : 8);

    // Allocate locals
    if (localsSize > 0) {
        if (localsSize <= 2047) {
            em.addi(Sp, Sp, -(qint32)localsSize);
        } else {
            loadImm32(T3, localsSize);
            em.sub(Sp, Sp, T3);
        }
    }
}

void Renderer::emitEpilogue()
{
    Emitter& em = d_emitter;
    materializePending();
    Q_ASSERT(pendingEmpty());
    // SP = FP (discard locals and eval stack)
    em.mv(Sp, Fp);
    recordFrameInstruction(DwarfEmitter::FrameInstruction::DefineCfa,Sp,d_useRvAbi ? 40 : 8);
    // Restore FP and RA
    em.lw(Fp, Sp, 0);
    recordFrameInstruction(DwarfEmitter::FrameInstruction::SameValue,Fp);
    em.lw(Ra, Sp, 4);
    recordFrameInstruction(DwarfEmitter::FrameInstruction::SameValue,Ra);
    em.addi(Sp, Sp, 8);
    recordFrameInstruction(DwarfEmitter::FrameInstruction::DefineCfa,Sp,d_useRvAbi ? 32 : 0);

    if (d_useRvAbi) {
        if (d_returnSize <= 8) {
            // Pop the a0-a7 dump area
            em.addi(Sp, Sp, 32);
            recordFrameInstruction(DwarfEmitter::FrameInstruction::DefineCfa,Sp,0);
        }
    }

    em.ret();
    recordFrameBody();
}

void Renderer::recordFrameInstruction(DwarfEmitter::FrameInstruction::Kind kind, quint32 reg,
                                     qint32 offset)
{
    if( d_dwarf )
        d_frameInstructions.append(DwarfEmitter::FrameInstruction(
            d_emitter.currentPosition(),kind,reg,offset));
}

void Renderer::recordFrameBody()
{
    recordFrameInstruction(DwarfEmitter::FrameInstruction::DefineCfa,Fp,d_useRvAbi ? 40 : 8);
    recordFrameInstruction(DwarfEmitter::FrameInstruction::SaveRegister,Ra,d_useRvAbi ? -36 : -4);
    recordFrameInstruction(DwarfEmitter::FrameInstruction::SaveRegister,Fp,d_useRvAbi ? -40 : -8);
}

void Renderer::loadImm32(Register rd, quint32 value)
{
    d_emitter.li(rd, value);
}

void Renderer::loadAddr(Register rd, quint32 symbolIdx, qint32 addend)
{
    parkPending();
    quint32 luiOff = d_emitter.currentPosition();
    d_emitter.lui(rd, 0);
    d_emitter.addi(rd, rd, 0);
    d_fixups.recordAbsAddr(luiOff, symbolIdx, addend);
}


void Renderer::loadFromSp(Register rd, quint32 offset, Register tmp)
{
    if (offset <= 2047)
        d_emitter.lw(rd, Sp, (qint32)offset);
    else
    {
        loadImm32(tmp, offset);
        d_emitter.add(tmp, Sp, tmp);
        d_emitter.lw(rd, tmp, 0);
    }
}

void Renderer::copyWords(Register dst, qint32 dstOff, Register src, qint32 srcOff,
                         quint32 size, Register word, Register tmpDst, Register tmpSrc)
{
    const quint32 aligned = (size + 3) & ~3;
    const quint32 words = size & ~3; // the tail is copied byte-wise so nothing is written past the end
    if (size == 0)
        return;
    const quint32 chunk = 2044; // the largest multiple of 4 which fits the 12 bit immediate
    if (dstOff + (qint32)aligned <= (qint32)chunk && srcOff + (qint32)aligned <= (qint32)chunk &&
            dstOff >= 0 && srcOff >= 0)
    {
        for (quint32 i = 0; i < words; i += 4)
        {
            d_emitter.lw(word, src, srcOff + (qint32)i);
            d_emitter.sw(word, dst, dstOff + (qint32)i);
        }
        for (quint32 i = words; i < size; i++)
        {
            d_emitter.lbu(word, src, srcOff + (qint32)i);
            d_emitter.sb(word, dst, dstOff + (qint32)i);
        }
        return;
    }
    // the offsets don't fit, so the bases are advanced from chunk to chunk
    if (dstOff == 0)
        d_emitter.mv(tmpDst, dst);
    else if (dstOff >= -2048 && dstOff <= 2047)
        d_emitter.addi(tmpDst, dst, dstOff);
    else
    {
        loadImm32(tmpDst, dstOff);
        d_emitter.add(tmpDst, dst, tmpDst);
    }
    if (srcOff == 0)
        d_emitter.mv(tmpSrc, src);
    else if (srcOff >= -2048 && srcOff <= 2047)
        d_emitter.addi(tmpSrc, src, srcOff);
    else
    {
        loadImm32(tmpSrc, srcOff);
        d_emitter.add(tmpSrc, src, tmpSrc);
    }
    quint32 off = 0;
    while (off < words)
    {
        const quint32 n = qMin(chunk, words - off);
        for (quint32 i = 0; i < n; i += 4)
        {
            d_emitter.lw(word, tmpSrc, (qint32)i);
            d_emitter.sw(word, tmpDst, (qint32)i);
        }
        off += n;
        if (off < size)
        {
            d_emitter.addi(tmpSrc, tmpSrc, (qint32)n);
            d_emitter.addi(tmpDst, tmpDst, (qint32)n);
        }
    }
    for (quint32 i = 0; i < size - words; i++)
    {
        d_emitter.lbu(word, tmpSrc, (qint32)i);
        d_emitter.sb(word, tmpDst, (qint32)i);
    }
}

bool Renderer::s_deferStack = true;

// The registers a deferred abstract stack slot is parked in
// the renderer never uses these otherwise 
static const Register s_parkInt[] = { S11, S10, S9, S8, S7, S6, S5, S4 };
static const int s_parkIntCount = sizeof(s_parkInt)/sizeof(s_parkInt[0]);
static const FRegister s_parkFloat[] = { Fs11, Fs10, Fs9, Fs8 };
static const int s_parkFloatCount = sizeof(s_parkFloat)/sizeof(s_parkFloat[0]);

void Renderer::beforeEmit(quint32 inst)
{
    // The abstract stack slots in d_pending are not in memory yet
    if( d_pending.isEmpty() || d_materializing )
        return;

    const quint8 opcode = inst & 0x7F;
    const quint8 rd = (inst >> 7) & 0x1F;
    const quint8 rs1 = (inst >> 15) & 0x1F;
    const quint8 rs2 = (inst >> 20) & 0x1F;
    const quint8 funct7 = (inst >> 25) & 0x7F;

    bool writesInt = false, writesFloat = false, readsSp = false;
    switch( opcode ) // NOTE: the RV32IMAF encodings, see MilRv32Emitter.cpp
    {
    case 0x13: // OP-IMM
    case 0x03: // LOAD
        writesInt = true;
        readsSp = rs1 == (quint8)Sp;
        break;
    case 0x33: // OP (incl. M extension)
        writesInt = true;
        readsSp = rs1 == (quint8)Sp || rs2 == (quint8)Sp;
        break;
    case 0x37: // LUI
    case 0x17: // AUIPC
        writesInt = true;
        break;
    case 0x23: // STORE
        readsSp = rs1 == (quint8)Sp;
        break;
    case 0x07: // LOAD-FP (flw)
        writesFloat = true;
        readsSp = rs1 == (quint8)Sp;
        break;
    case 0x27: // STORE-FP (fsw)
        readsSp = rs1 == (quint8)Sp;
        break;
    case 0x53: // OP-FP
        // fcvt.w[u].s, fmv.x.w, fclass.s and the comparisons write an integer
        // register, everything else a float register
        if( funct7 == 0x60 || funct7 == 0x70 || funct7 == 0x50 )
            writesInt = true;
        else
            writesFloat = true;
        break;
    default:
        // branches, jumps, calls, system instructions, fences, atomics: the code
        // after this point can also be reached with a different stack state, and a
        // callee or handler sees the stack as it is in memory
        materializePending();
        return;
    }

    if( readsSp || ( writesInt && rd == (quint8)Sp ) )
    {
        materializePending();
        return;
    }

    // The park registers belong to the deferred slots as long as there are any; no
    // other code of this procedure may write them (see scanBranchTargets).
    for( int i = 0; i < d_pending.size(); i++ )
    {
        const Pending& p = d_pending[i];
        if( !p.parked )
            continue;
        if( p.kind == Pending::Float )
            Q_ASSERT( !writesFloat || rd != (quint8)s_parkFloat[p.slot] );
        else
        {
            Q_ASSERT( !writesInt || rd != (quint8)s_parkInt[p.slot] );
            Q_ASSERT( !writesInt || p.kind != Pending::Pair || rd != (quint8)s_parkInt[p.slot+1] );
        }
    }

    if( writesInt || writesFloat )
        parkPending(rd, writesInt);
}

void Renderer::parkPending(int rd, bool intReg)
{
    // Copy each slot which is still in the scratch register it was pushed from into
    // the register reserved for its stack position. One move per slot, once.
    if( d_pending.isEmpty() || d_materializing )
        return;

    d_materializing = true; // the moves themselves must not be intercepted
    for( int i = 0; i < d_pending.size(); i++ )
    {
        Pending& p = d_pending[i];
        if( p.parked )
            continue;
        if( rd >= 0 )
        {
            // only the slot whose register is about to be overwritten
            if( p.kind == Pending::Float )
            {
                if( intReg || rd != (int)p.f )
                    continue;
            }else if( intReg )
            {
                if( rd != (int)p.lo && ( p.kind != Pending::Pair || rd != (int)p.hi ) )
                    continue;
            }else
                continue;
        }
        switch( p.kind )
        {
        case Pending::Reg:
            if( p.lo != Zero )
            {
                const Register park = s_parkInt[p.slot];
                d_emitter.mv(park, p.lo);
                p.lo = park;
            }
            break;
        case Pending::Pair:
            {
                const Register parkLo = s_parkInt[p.slot];
                const Register parkHi = s_parkInt[p.slot+1];
                d_emitter.mv(parkLo, p.lo);
                d_emitter.mv(parkHi, p.hi);
                p.lo = parkLo;
                p.hi = parkHi;
            }
            break;
        case Pending::Float:
            {
                const FRegister park = s_parkFloat[p.slot];
                d_emitter.fmv_s(park, p.f);
                p.f = park;
            }
            break;
        default:
            Q_ASSERT(false);
            break;
        }
        p.parked = true;
    }
    d_materializing = false;
}

bool Renderer::allocPending(Pending& p)
{
    // A slot is only deferred if it has a register of its own to be parked in.
    if( p.kind == Pending::Float )
    {
        if( d_parkFloatUsed >= s_parkFloatCount )
            return false;
        p.slot = d_parkFloatUsed++;
        return true;
    }
    const int need = p.kind == Pending::Pair ? 2 : 1;
    if( d_parkIntUsed + need > s_parkIntCount )
        return false;
    p.slot = d_parkIntUsed;
    d_parkIntUsed += need;
    return true;
}

void Renderer::freePending(const Pending& p)
{
    if( p.kind == Pending::Float )
    {
        Q_ASSERT(d_parkFloatUsed == p.slot + 1);
        d_parkFloatUsed = p.slot;
    }else
    {
        Q_ASSERT(d_parkIntUsed == p.slot + (p.kind == Pending::Pair ? 2 : 1));
        d_parkIntUsed = p.slot;
    }
}

void Renderer::materializePending()
{
    if( d_pending.isEmpty() )
        return;
    const QList<Pending> pending = d_pending;
    d_pending.clear();
    d_parkIntUsed = 0;
    d_parkFloatUsed = 0;
    // sp still is where it was before the first of these pushes, so the slots are
    // simply pushed now, in the order in which they were pushed abstractly
    d_materializing = true;
    for( int i = 0; i < pending.size(); i++ )
    {
        const Pending& p = pending[i];
        switch( p.kind )
        {
        case Pending::Reg:
            d_emitter.addi(Sp, Sp, -Slot4);
            d_emitter.sw(p.lo, Sp, 0);
            break;
        case Pending::Pair:
            d_emitter.addi(Sp, Sp, -Slot8);
            d_emitter.sw(p.lo, Sp, 0);
            d_emitter.sw(p.hi, Sp, 4);
            break;
        case Pending::Float:
            d_emitter.addi(Sp, Sp, -Slot4);
            d_emitter.fsw(p.f, Sp, 0);
            break;
        default:
            Q_ASSERT(false);
            break;
        }
    }
    d_materializing = false;
}

bool Renderer::takePending(Pending::Kind kind, Pending& out)
{
    if( d_pending.isEmpty() )
        return false;
    if( d_pending.last().kind != kind )
    {
        // the slot is consumed in another shape than it was produced, which the
        // deferred form cannot express; the memory form always can
        materializePending();
        return false;
    }
    out = d_pending.takeLast();
    freePending(out);
    return true;
}

void Renderer::pushReg(Register r)
{
    if( s_deferStack && d_deferProc )
    {
        Pending p;
        p.kind = Pending::Reg;
        p.lo = r;
        if( allocPending(p) )
        {
            d_pending.append(p);
            return;
        }
    }
    materializePending();
    d_emitter.addi(Sp, Sp, -Slot4);
    d_emitter.sw(r, Sp, 0);
}

void Renderer::popReg(Register r)
{
    if( !d_pending.isEmpty() && d_pending.last().kind == Pending::Float )
    {
        // a single precision slot read as a word, i.e. its bits
        const Pending p = d_pending.takeLast();
        freePending(p);
        d_emitter.fmvx_w(r, p.f);
        return;
    }
    Pending p;
    if( takePending(Pending::Reg, p) )
    {
        // the slot never reached memory, the value is still in its register
        if( r != p.lo )
            d_emitter.mv(r, p.lo);
        return;
    }
    d_emitter.lw(r, Sp, 0);
    d_emitter.addi(Sp, Sp, Slot4);
}

void Renderer::pushRegPair(Register rLo, Register rHi)
{
    if( s_deferStack && d_deferProc && rLo != rHi )
    {
        Pending p;
        p.kind = Pending::Pair;
        p.lo = rLo;
        p.hi = rHi;
        if( allocPending(p) )
        {
            d_pending.append(p);
            return;
        }
    }
    materializePending();
    d_emitter.addi(Sp, Sp, -Slot8);
    d_emitter.sw(rLo, Sp, 0);
    d_emitter.sw(rHi, Sp, 4);
}

void Renderer::popRegPair(Register rLo, Register rHi)
{
    if( !d_pending.isEmpty() && d_pending.last().kind == Pending::Pair &&
        rLo == d_pending.last().hi && rHi == d_pending.last().lo )
        materializePending(); // a swap would need a scratch register

    Pending p;
    if( takePending(Pending::Pair, p) )
    {
        // the moves must not overwrite a source before it is read
        if( rLo == p.hi )
        {
            d_emitter.mv(rHi, p.hi);
            d_emitter.mv(rLo, p.lo);
        }else
        {
            if( rLo != p.lo )
                d_emitter.mv(rLo, p.lo);
            if( rHi != p.hi )
                d_emitter.mv(rHi, p.hi);
        }
        return;
    }
    d_emitter.lw(rLo, Sp, 0);
    d_emitter.lw(rHi, Sp, 4);
    d_emitter.addi(Sp, Sp, Slot8);
}

void Renderer::pushFloat(FRegister f)
{
    if( s_deferStack && d_deferProc )
    {
        Pending p;
        p.kind = Pending::Float;
        p.f = f;
        if( allocPending(p) )
        {
            d_pending.append(p);
            return;
        }
    }
    materializePending();
    d_emitter.addi(Sp, Sp, -Slot4);
    d_emitter.fsw(f, Sp, 0);
}

void Renderer::popFloat(FRegister f)
{
    if( !d_pending.isEmpty() && d_pending.last().kind == Pending::Reg &&
        d_pending.last().lo != Zero )
    {
        // a word slot read as single precision, i.e. its bits
        const Pending p = d_pending.takeLast();
        freePending(p);
        d_emitter.fmvw_x(f, p.lo);
        return;
    }
    Pending p;
    if( takePending(Pending::Float, p) )
    {
        if( f != p.f )
            d_emitter.fmv_s(f, p.f);
        return;
    }
    d_emitter.flw(f, Sp, 0);
    d_emitter.addi(Sp, Sp, Slot4);
}

void Renderer::pushDouble_soft(Register rLo, Register rHi)
{
    pushRegPair(rLo, rHi);
}

void Renderer::popDouble_soft(Register rLo, Register rHi)
{
    popRegPair(rLo, rHi);
}


void Renderer::loadLocalAddr(Register rd, quint32 milOffset)
{
    // Local at FP - d_localsSize + milOffset
    qint32 fpOff = -((qint32)d_localsSize) + (qint32)milOffset;
    if (fpOff >= -2048 && fpOff <= 2047) {
        d_emitter.addi(rd, Fp, fpOff);
    } else {
        loadImm32(rd, (quint32)((fpOff < 0) ? -fpOff : fpOff));
        if (fpOff < 0)
            d_emitter.sub(rd, Fp, rd);
        else
            d_emitter.add(rd, Fp, rd);
    }
}

void Renderer::loadArgAddr(Register rd, quint32 milOffset)
{
    qint32 fpOff = FP_TO_ARGS + (qint32)milOffset;
    if (fpOff >= -2048 && fpOff <= 2047) {
        d_emitter.addi(rd, Fp, fpOff);
    } else {
        loadImm32(rd, (quint32)fpOff);
        d_emitter.add(rd, Fp, rd);
    }
}

void Renderer::loadVarAddr(Register rd, quint32 milOffset)
{
    // Load address of module variable via LUI+ADDI with relocation against MIC$GLOBALS
    parkPending(); 
    quint32 luiOff = d_emitter.currentPosition();
    d_emitter.lui(rd, 0);
    d_emitter.addi(rd, rd, 0);
    d_fixups.recordAbsAddr(luiOff, d_globalsSymIdx, milOffset);
}


quint32 Renderer::emitArgAlignment(Declaration* decl)
{
    if (!decl)
        return 0;

    QList<Declaration*> params = decl->getParams(true);
    if (params.isEmpty())
        return 0;

    const quint8 ptrwidth = 4;
    const quint8 stackalig = 4;

    quint32 pushedSize = 0;
    for (int i = 0; i < params.size(); i++) {
        Type* t = params[i]->getType();
        int size = t->getByteSize(ptrwidth);
        pushedSize += d_code.stackAligned(qMax(size, (int)stackalig)); // TODO: test
    }

    // NOTE: calcParamsLocalsLayout no longer inserts alignment padding between
    // parameters; it packs them densely (each rounded up to stackAlignment).
    // We must do the same here.
    quint32 alignedSize = 0;
    {
        int off_p = 0;
        for (int i = 0; i < params.size(); i++) {
            Type* t = params[i]->getType();
            int size = t->getByteSize(ptrwidth);
            off_p += d_code.stackAligned(qMax(size, (int)stackalig));
        }
        alignedSize = d_code.stackAligned(off_p);
    }

    quint32 gap = alignedSize - pushedSize;
    if (gap == 0)
        return 0;

    Emitter& em = d_emitter;

    if (gap <= 2047)
        em.addi(Sp, Sp, -(qint32)gap);
    else {
        loadImm32(T3, gap);
        em.sub(Sp, Sp, T3);
    }

    struct ParamInfo {
        quint32 contigOff;
        quint32 alignedOff;
        quint32 size;
    };
    QVector<ParamInfo> pinfo(params.size());

    quint32 coff = 0;
    for (int i = 0; i < params.size(); i++) {
        Type* t = params[i]->getType();
        int size = t->getByteSize(ptrwidth);
        int ssize = d_code.stackAligned(qMax(size, (int)stackalig));
        pinfo[i].contigOff = coff;
        pinfo[i].size = ssize;
        coff += ssize;
    }

    // Must match calcParamsLocalsLayout: dense packing, no alignment padding.
    {
        int off_p = 0;
        for (int i = 0; i < params.size(); i++) {
            Type* t = params[i]->getType();
            int size = t->getByteSize(ptrwidth);
            pinfo[i].alignedOff = off_p;
            off_p += d_code.stackAligned(qMax(size, (int)stackalig));
        }
    }

    for (int i = params.size() - 1; i >= 0; i--) {
        quint32 srcOff = gap + pinfo[i].contigOff;
        quint32 dstOff = pinfo[i].alignedOff;
        if (srcOff == dstOff)
            continue;
        for (quint32 w = 0; w < pinfo[i].size; w += 4) {
            qint32 src = (qint32)(srcOff + w);
            qint32 dst = (qint32)(dstOff + w);
            if (src >= -2048 && src <= 2047 && dst >= -2048 && dst <= 2047) {
                em.lw(T0, Sp, src);
                em.sw(T0, Sp, dst);
            } else {
                loadImm32(T3, srcOff + w);
                em.add(T3, Sp, T3);
                em.lw(T0, T3, 0);
                loadImm32(T3, dstOff + w);
                em.add(T3, Sp, T3);
                em.sw(T0, T3, 0);
            }
        }
    }

    return gap;
}


void Renderer::scanBranchTargets(Procedure& proc)
{
    d_deferProc = s_deferStack;
    for (int pc = 0; pc < (int)proc.ops.size(); pc++) {
        LL_op op = (LL_op)proc.ops[pc].op;
        if (op == LL_br || op == LL_brfalse_i4) {
            int target = pc + 1 + (proc.ops[pc].minus ? -1 : 1) * (int)proc.ops[pc].val;
            getLabel(target);
        }
        if (op == LL_getreg || op == LL_putreg) {
            // this procedure reads and writes machine registers by number, so no
            // register may be used behind its back to hold a deferred stack slot
            d_deferProc = false;
        }
    }
}

Label& Renderer::getLabel(int milPc)
{
    if (!d_branchLabels.contains(milPc)) {
        Label* lbl = new Label();
        d_branchLabels[milPc] = lbl;
        d_allLabels.append(lbl);
    }
    return *d_branchLabels[milPc];
}

void Renderer::bindLabelIfNeeded(int milPc)
{
    if (d_branchLabels.contains(milPc)) {
        // a branch target may be reached with a different physical stack state,
        // so nothing may be assumed to still live in a register across it
        materializePending();
        Q_ASSERT(pendingEmpty());
        d_emitter.bind(*d_branchLabels[milPc]);
    }
}

void Renderer::clearLabels()
{
    qDeleteAll(d_allLabels);
    d_allLabels.clear();
    d_branchLabels.clear();
}


void Renderer::emitCallStackAdj(quint32 argsSize, quint32 returnSize)
{
    Emitter& em = d_emitter;

    if (returnSize == 0) {
        if (argsSize > 0) {
            if (argsSize <= 2047)
                em.addi(Sp, Sp, (qint32)argsSize);
            else {
                loadImm32(T3, argsSize);
                em.add(Sp, Sp, T3);
            }
        }
    } else {
        qint32 adj = (qint32)argsSize - (qint32)returnSize;
        if (adj > 0) {
            for (qint32 w = (qint32)returnSize - 4; w >= 0; w -= 4) {
                qint32 srcOff = w;
                qint32 dstOff = w + adj;
                if (srcOff >= -2048 && srcOff <= 2047)
                    em.lw(T0, Sp, srcOff);
                else {
                    loadImm32(T3, (quint32)srcOff);
                    em.add(T3, Sp, T3);
                    em.lw(T0, T3, 0);
                }
                if (dstOff >= -2048 && dstOff <= 2047)
                    em.sw(T0, Sp, dstOff);
                else {
                    loadImm32(T3, (quint32)dstOff);
                    em.add(T3, Sp, T3);
                    em.sw(T0, T3, 0);
                }
            }
            if (adj <= 2047)
                em.addi(Sp, Sp, adj);
            else {
                loadImm32(T3, (quint32)adj);
                em.add(Sp, Sp, T3);
            }
        } else if (adj < 0) {
            quint32 neg = (quint32)(-adj);
            if (neg <= 2047)
                em.addi(Sp, Sp, -(qint32)neg);
            else {
                loadImm32(T3, neg);
                em.sub(Sp, Sp, T3);
            }
            for (quint32 w = 0; w < returnSize; w += 4) {
                qint32 srcOff = (qint32)(w + neg);
                qint32 dstOff = (qint32)w;
                if (srcOff >= -2048 && srcOff <= 2047)
                    em.lw(T0, Sp, srcOff);
                else {
                    loadImm32(T3, (quint32)srcOff);
                    em.add(T3, Sp, T3);
                    em.lw(T0, T3, 0);
                }
                if (dstOff >= -2048 && dstOff <= 2047)
                    em.sw(T0, Sp, dstOff);
                else {
                    loadImm32(T3, (quint32)dstOff);
                    em.add(T3, Sp, T3);
                    em.sw(T0, T3, 0);
                }
            }
        }
    }
}

bool Renderer::setError(const QString& msg)
{
    d_error = msg;
    qCritical() << "Rv32Renderer:" << msg;
    return false;
}


void Renderer::emitCall(quint32 symbolIdx)
{
    // Emit AUIPC+JALR pair (8 bytes) with R_RISCV_CALL relocation
    materializePending(); 
    quint32 callOff = d_emitter.currentPosition();
    d_emitter.auipc(T3, 0); // T3 = PC + hi20
    d_emitter.jalr(Ra, T3, 0);  // call T3 + lo12
    d_fixups.recordCall(callOff, symbolIdx);
}

void Renderer::emitIndirectCall(Register target)
{
    d_emitter.jalr(Ra, target, 0);
}

void Renderer::emitIndirectCallWithArgs(Register target, quint32 argsSize, quint32 returnSize)
{
    Emitter& em = d_emitter;
    if (d_useRvAbi) {
        quint32 regBytes = argsSize < 32 ? argsSize : 32;
        quint32 overflowBytes = argsSize > 32 ? argsSize - 32 : 0;
        if (regBytes >= 4)  em.lw(A0, Sp, 0);
        if (regBytes >= 8)  em.lw(A1, Sp, 4);
        if (regBytes >= 12) em.lw(A2, Sp, 8);
        if (regBytes >= 16) em.lw(A3, Sp, 12);
        if (regBytes >= 20) em.lw(A4, Sp, 16);
        if (regBytes >= 24) em.lw(A5, Sp, 20);
        if (regBytes >= 28) em.lw(A6, Sp, 24);
        if (regBytes >= 32) em.lw(A7, Sp, 28);
        if (regBytes > 0) {
            if (regBytes <= 2047)
                em.addi(Sp, Sp, (qint32)regBytes);
            else {
                loadImm32(T4, regBytes);
                em.add(Sp, Sp, T4);
            }
        }

        quint32 paddingNeeded = 0;
        if (returnSize > 8) {
            qint32 extra = (qint32)returnSize - 32 - (qint32)overflowBytes;
            if (extra > 0) {
                paddingNeeded = ((quint32)extra + 3) & ~3;
                if (paddingNeeded <= 2047)
                    em.addi(Sp, Sp, -(qint32)paddingNeeded);
                else {
                    loadImm32(T4, paddingNeeded);
                    em.sub(Sp, Sp, T4);
                }
                for (quint32 w = 0; w < overflowBytes; w += 4) {
                    em.lw(T4, Sp, (qint32)(paddingNeeded + w));
                    em.sw(T4, Sp, (qint32)w);
                }
            }
        }

        emitIndirectCall(target);

        if (returnSize <= 8) {
            if (overflowBytes > 0) {
                if (overflowBytes <= 2047)
                    em.addi(Sp, Sp, (qint32)overflowBytes);
                else {
                    loadImm32(T3, overflowBytes);
                    em.add(Sp, Sp, T3);
                }
            }
            if (returnSize >= 8)
                pushRegPair(A0, A1);
            else if( returnSize > 0 )
                pushReg(A0);
        } else {
            quint32 totalOnStack = 32 + overflowBytes + paddingNeeded;
            if (totalOnStack > returnSize) {
                quint32 excess = totalOnStack - returnSize;
                for (qint32 w = (qint32)returnSize - 4; w >= 0; w -= 4) {
                    em.lw(T4, Sp, w);
                    em.sw(T4, Sp, (qint32)((qint32)w + (qint32)excess));
                }
                if (excess <= 2047)
                    em.addi(Sp, Sp, (qint32)excess);
                else {
                    loadImm32(T4, excess);
                    em.add(Sp, Sp, T4);
                }
            }
        }
    } else {
        emitIndirectCall(target);
        emitCallStackAdj(argsSize, returnSize);
    }
}

// Call an external C function (e.g. __mic$ helpers, MIC$$alloc/free).
// In RV-ABI mode: loads args from the eval stack into a0-a7, calls,
// and pushes the return value (from a0/a0:a1) back onto the eval stack.
// In old convention mode: args are already on the stack; uses emitCallStackAdj.
void Renderer::emitExternCall(quint32 symbolIdx, quint32 argsSize, quint32 returnSize,
                              bool swapHalves)
{
    // swapHalves: for binary operations (e.g. add, sub, div, cmp) where the eval
    // stack has the RIGHT operand on top and the LEFT operand below, but the C
    // function expects the left operand first (in lower-numbered registers).
    // When true, loads the bottom half of the stack area into a0..aN first,
    // then the top half into aN+1..aM.

    using namespace Rv32;
    Emitter& em = d_emitter;

    if (d_useRvAbi) {
        quint32 words = argsSize / 4;
        Q_ASSERT(words <= 8);
        if (swapHalves && words >= 2) {
            // Binary operation: stack has [sp+0]=right_op, [sp+half]=left_op
            // C function expects a0..=left_op, then right_op
            quint32 half = words / 2;
            quint32 reg = 0;
            // Load left operand (from bottom half of stack area) into a0..
            for (quint32 i = 0; i < half; i++)
                em.lw((Register)(A0 + reg++), Sp, (qint32)((half + i) * 4));
            // Load right operand (from top half of stack area) into next regs
            for (quint32 i = 0; i < half; i++)
                em.lw((Register)(A0 + reg++), Sp, (qint32)(i * 4));
        } else {
            for (quint32 i = 0; i < words; i++)
                em.lw((Register)(A0 + i), Sp, (qint32)(i * 4));
        }
        if (argsSize > 0) {
            if ((qint32)argsSize <= 2047)
                em.addi(Sp, Sp, (qint32)argsSize);
            else {
                loadImm32(T3, argsSize);
                em.add(Sp, Sp, T3);
            }
        }
        emitCall(symbolIdx);
        if (returnSize >= 8)
            pushRegPair(A0, A1);
        else if( returnSize > 0 )
            pushReg(A0);
    } else {
        // The callee writes its return value to the base of the argument area, so
        // the area must be at least returnSize wide; otherwise the words above the
        // arguments, which still belong to the caller, are overwritten (as in
        // LL_call of the old convention).
        quint32 padding = 0;
        if (returnSize > argsSize)
            padding = returnSize - argsSize;
        if (padding > 0) {
            if (padding <= 2047)
                em.addi(Sp, Sp, -(qint32)padding);
            else {
                loadImm32(T3, padding);
                em.sub(Sp, Sp, T3);
            }
            for (quint32 w = 0; w < argsSize; w += 4) {
                em.lw(T0, Sp, (qint32)(padding + w));
                em.sw(T0, Sp, (qint32)w);
            }
        }
        emitCall(symbolIdx);
        emitCallStackAdj(argsSize + padding, returnSize);
    }
}


#define LOAD_LOCAL_I4(reg, off) \
    do { qint32 _fo = -((qint32)d_localsSize) + (qint32)(off); \
         if (_fo >= -2048 && _fo <= 2047) d_emitter.lw(reg, Fp, _fo); \
         else { loadLocalAddr(T6, off); d_emitter.lw(reg, T6, 0); } } while(0)

#define STORE_LOCAL_I4(reg, off) \
    do { qint32 _fo = -((qint32)d_localsSize) + (qint32)(off); \
         if (_fo >= -2048 && _fo <= 2047) d_emitter.sw(reg, Fp, _fo); \
         else { loadLocalAddr(T6, off); d_emitter.sw(reg, T6, 0); } } while(0)

#define LOAD_ARG_I4(reg, off) \
    do { qint32 _fo = FP_TO_ARGS + (qint32)(off); \
         if (_fo >= -2048 && _fo <= 2047) d_emitter.lw(reg, Fp, _fo); \
         else { loadArgAddr(T6, off); d_emitter.lw(reg, T6, 0); } } while(0)

#define STORE_ARG_I4(reg, off) \
    do { qint32 _fo = FP_TO_ARGS + (qint32)(off); \
         if (_fo >= -2048 && _fo <= 2047) d_emitter.sw(reg, Fp, _fo); \
         else { loadArgAddr(T6, off); d_emitter.sw(reg, T6, 0); } } while(0)

static Rv32::Register rv32RegFromNum(quint16 regNum)
{
    switch (regNum) {
    case 0:  return Zero;
    case 1:  return Ra;
    case 2:  return Sp;
    case 3:  return Gp;
    case 4:  return Tp;
    case 5:  return T0;
    case 6:  return T1;
    case 7:  return T2;
    case 8:  return S0;
    case 9:  return S1;
    case 10: return A0;
    case 11: return A1;
    case 12: return A2;
    case 13: return A3;
    case 14: return A4;
    case 15: return A5;
    case 16: return A6;
    case 17: return A7;
    case 18: return S2;
    case 19: return S3;
    case 20: return S4;
    case 21: return S5;
    case 22: return S6;
    case 23: return S7;
    case 24: return S8;
    case 25: return S9;
    case 26: return S10;
    case 27: return S11;
    case 28: return T3;
    case 29: return T4;
    case 30: return T5;
    case 31: return T6;
    default: return Zero;
    }
}

// GETREG/PUTREG register numbers above the general registers x0..x31 designate the control and
// status registers and the operations which have no operand
enum SysRegNum {
    CsrFirst = 32, CsrLast = 79,
    FENCE_ = 80, FENCE_I = 81,
    WFI_ = 84,
    MRET_ = 96, SRET_ = 97,
    ECALL_ = 100, EBREAK_ = 101,
    CsrSpace = 4096 // 4096+n is the control and status register n, for those not named below
};

struct CsrReg {
    quint16 num;
    quint16 csr;
    bool get, put;
};

static const CsrReg csrRegs[] = {
    { 32, 0xF14, true,  false },  // mhartid
    { 33, 0x301, true,  false },  // misa
    { 34, 0x300, true,  true  },  // mstatus
    { 35, 0x305, true,  true  },  // mtvec, machine trap vector
    { 36, 0x304, true,  true  },  // mie, machine interrupt enable
    { 37, 0x344, true,  true  },  // mip, machine interrupt pending
    { 38, 0x341, true,  true  },  // mepc, machine exception program counter
    { 39, 0x342, true,  false },  // mcause
    { 40, 0x343, true,  false },  // mtval
    { 41, 0x340, true,  true  },  // mscratch
    { 42, 0x307, true,  true  },  // mtvt, vectored trap table (Esp32 interrupt controller)
    { 43, 0x3A0, true,  true  },  // pmpcfg0
    { 44, 0x3B0, true,  true  },  // pmpaddr0
    { 48, 0x100, true,  true  },  // sstatus
    { 49, 0x105, true,  true  },  // stvec
    { 50, 0x104, true,  true  },  // sie
    { 51, 0x144, true,  true  },  // sip
    { 52, 0x141, true,  true  },  // sepc
    { 53, 0x142, true,  false },  // scause
    { 54, 0x143, true,  false },  // stval
    { 55, 0x180, true,  true  },  // satp, address translation
    { 64, 0xB00, true,  true  },  // mcycle
    { 65, 0xB02, true,  true  },  // minstret
    { 66, 0xC00, true,  false },  // cycle
    { 67, 0xC01, true,  false },  // time
    { 72, 0x003, true,  true  },  // fcsr, floating point control and status
    { 73, 0x002, true,  true  },  // frm, floating point rounding mode
    { 74, 0x001, true,  true  },  // fflags
};

static const CsrReg* csrRegFromNum(quint16 num)
{
    for( int i = 0; i < (int)(sizeof(csrRegs)/sizeof(CsrReg)); i++ )
    {
        if( csrRegs[i].num == num )
            return &csrRegs[i];
    }
    return 0;
}

bool Renderer::getSysReg(quint16 regNum)
{
    if( regNum >= CsrSpace )
    {
        if( regNum >= CsrSpace + 4096 )
            return false;
        d_emitter.csrr(T0, (Rv32::CSR)(regNum - CsrSpace));
        return true;
    }
    const CsrReg* r = csrRegFromNum(regNum);
    if( r == 0 || !r->get )
        return false;
    d_emitter.csrr(T0, (Rv32::CSR)r->csr);
    return true;
}

bool Renderer::putSysReg(quint16 regNum)
{
    if( regNum >= CsrSpace )
    {
        if( regNum >= CsrSpace + 4096 )
            return false;
        d_emitter.csrw((Rv32::CSR)(regNum - CsrSpace), T0);
        return true;
    }
    switch( regNum )
    {
    case FENCE_:
        d_emitter.fence();
        return true;
    case FENCE_I:
        d_emitter.fence_i();
        return true;
    case WFI_:
        d_emitter.wfi();
        return true;
    case MRET_:
        d_emitter.mret();
        return true;
    case SRET_:
        d_emitter.emitWord(0x10200073); // sret
        return true;
    case ECALL_:
        d_emitter.ecall();
        return true;
    case EBREAK_:
        d_emitter.emitWord(0x00100073); // ebreak
        return true;
    }
    const CsrReg* r = csrRegFromNum(regNum);
    if( r == 0 || !r->put )
        return false;
    d_emitter.csrw((Rv32::CSR)r->csr, T0);
    return true;
}

static inline const char* allocator(LL_op opcode)
{
    switch(opcode)
    {
    case LL_alloc1:
    case LL_allocN:
        return "MIC$$alloc";
    case LL_calloc1:
    case LL_callocN:
        return "MIC$$calloc";
    case LL_gcalloc1:
    case LL_gcallocN:
        return "MIC$$gcalloc";
    }
    return "???";
}

int Renderer::emitOp(Procedure& proc, int pc)
{
    const Operation& op = proc.ops[pc];
    const LL_op opcode = (LL_op)op.op;
    const quint32 val = op.val;
    Emitter& em = d_emitter;
    FixupTracker& fix = d_fixups;

    switch (opcode) {

    case LL_ldc_i4: {
        qint64 intVal = d_code.getInt(val);
        loadImm32(T0, (quint32)(qint32)intVal);
        pushReg(T0);
        return 1;
    }
    case LL_ldc_i8: {
        qint64 intVal = d_code.getInt(val);
        loadImm32(T0, (quint32)(intVal & 0xFFFFFFFF));
        loadImm32(T1, (quint32)((intVal >> 32) & 0xFFFFFFFF));
        pushRegPair(T0, T1);
        return 1;
    }
    case LL_ldc_i4_m1:
        loadImm32(T0, 0xFFFFFFFF); pushReg(T0);
        return 1;
    case LL_ldc_i4_0:
        pushReg(Zero);
        return 1;
    case LL_ldc_i4_1:
        em.addi(T0, Zero, 1); pushReg(T0);
        return 1;
    case LL_ldc_i4_2:
        em.addi(T0, Zero, 2); pushReg(T0);
        return 1;
    case LL_ldc_i4_3:
        em.addi(T0, Zero, 3); pushReg(T0);
        return 1;
    case LL_ldc_i4_4:
        em.addi(T0, Zero, 4); pushReg(T0);
        return 1;
    case LL_ldc_i4_5:
        em.addi(T0, Zero, 5); pushReg(T0);
        return 1;
    case LL_ldc_i4_6:
        em.addi(T0, Zero, 6); pushReg(T0);
        return 1;
    case LL_ldc_i4_7:
        em.addi(T0, Zero, 7); pushReg(T0);
        return 1;
    case LL_ldc_i4_8:
        em.addi(T0, Zero, 8); pushReg(T0);
        return 1;

    case LL_ldc_r4: {
        double dval = d_code.getDouble(val);
        float fval = (float)dval;
        quint32 rodataOff;
        if (d_floatOffsets.contains(val)) {
            rodataOff = d_floatOffsets[val];
        } else {
            quint32 curSize = d_elf.sectionSize(d_sections.rodata);
            if (curSize & 3) {
                quint32 pad = 4 - (curSize & 3);
                char zeros[4] = {0};
                d_elf.appendToSection(d_sections.rodata, zeros, pad);
            }
            rodataOff = d_elf.sectionSize(d_sections.rodata);
            d_elf.appendToSection(d_sections.rodata, (const char*)&fval, sizeof(float));
            d_floatOffsets[val] = rodataOff;
        }
        if (d_hasFloat) {
            // Load via LUI+FLW
            parkPending(); 
            quint32 luiOff = em.currentPosition();
            em.lui(T3, 0);
            em.flw(Ft0, T3, 0);
            fix.recordAbsLoad(luiOff, d_rodataSymIdx, rodataOff);
            pushFloat(Ft0);
        } else {
            // No F extension: load as integer bits
            parkPending();
            quint32 luiOff = em.currentPosition();
            em.lui(T3, 0);
            em.lw(T0, T3, 0);
            fix.recordAbsLoad(luiOff, d_rodataSymIdx, rodataOff);
            pushReg(T0);
        }
        return 1;
    }
    case LL_ldc_r8: {
        double dval = d_code.getDouble(val);
        quint32 rodataOff;
        if (d_doubleOffsets.contains(val)) {
            rodataOff = d_doubleOffsets[val];
        } else {
            quint32 curSize = d_elf.sectionSize(d_sections.rodata);
            if (curSize & 7) {
                quint32 pad = 8 - (curSize & 7);
                char zeros[8] = {0};
                d_elf.appendToSection(d_sections.rodata, zeros, pad);
            }
            rodataOff = d_elf.sectionSize(d_sections.rodata);
            d_elf.appendToSection(d_sections.rodata, (const char*)&dval, sizeof(double));
            d_doubleOffsets[val] = rodataOff;
        }
        // Doubles are always soft-float on RV32IMAF: load as two words
        parkPending();
        quint32 luiOff = em.currentPosition();
        em.lui(T3, 0);
        em.addi(T3, T3, 0);
        fix.recordAbsAddr(luiOff, d_rodataSymIdx, rodataOff);
        em.lw(T0, T3, 0);
        em.lw(T1, T3, 4);
        pushRegPair(T0, T1);
        return 1;
    }

    case LL_ldnull:
        pushReg(Zero);
        return 1;

    case LL_ldnull_pp:
        pushRegPair(Zero, Zero);
        return 1;

    case LL_ldstr: {
        const char* str = d_code.getString(val);
        quint32 rodataOff;
        if (d_stringOffsets.contains(val)) {
            rodataOff = d_stringOffsets[val];
        } else {
            rodataOff = d_elf.sectionSize(d_sections.rodata);
            QByteArray sdata(str);
            sdata.append('\0');
            d_elf.appendToSection(d_sections.rodata, sdata);
            d_stringOffsets[val] = rodataOff;
        }
        loadAddr(T0, d_rodataSymIdx, rodataOff);
        pushReg(T0);
        return 1;
    }

    case LL_ldobj: {
        const std::vector<char>& obj = d_code.getObject(val);
        quint32 curSize = d_elf.sectionSize(d_sections.rodata);
        if (curSize & 3) {
            quint32 pad = 4 - (curSize & 3);
            char zeros[4] = {0};
            d_elf.appendToSection(d_sections.rodata, zeros, pad);
        }
        quint32 rodataOff = d_elf.sectionSize(d_sections.rodata);
        d_elf.appendToSection(d_sections.rodata, obj.data(), obj.size());
        loadAddr(T3, d_rodataSymIdx, rodataOff);
        quint32 size = obj.size();
        quint32 aligned = (size + 3) & ~3;
        if (aligned <= 2047)
            em.addi(Sp, Sp, -(qint32)aligned);
        else {
            loadImm32(T4, aligned);
            em.sub(Sp, Sp, T4);
        }
        copyWords(Sp, 0, T3, 0, aligned);
        return 1;
    }

    case LL_ldloc_i1: {
        loadLocalAddr(T3, val);
        em.lb(T0, T3, 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldloc_i2: {
        loadLocalAddr(T3, val);
        em.lh(T0, T3, 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldloc_i4:
    case LL_ldloc_u4: {
        LOAD_LOCAL_I4(T0, val);
        pushReg(T0);
        return 1;
    }
    case LL_ldloc_i8:
    case LL_ldloc_u8: {
        qint32 fo = -((qint32)d_localsSize) + (qint32)val;
        if (fo >= -2048 && fo + 4 <= 2047) {
            em.lw(T0, Fp, fo);
            em.lw(T1, Fp, fo + 4);
        } else {
            loadLocalAddr(T3, val);
            em.lw(T0, T3, 0);
            em.lw(T1, T3, 4);
        }
        pushRegPair(T0, T1);
        return 1;
    }
    case LL_ldloc_u1: {
        loadLocalAddr(T3, val);
        em.lbu(T0, T3, 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldloc_u2: {
        loadLocalAddr(T3, val);
        em.lhu(T0, T3, 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldloc_r4: {
        LOAD_LOCAL_I4(T0, val);
        pushReg(T0);
        return 1;
    }
    case LL_ldloc_r8: {
        qint32 fo = -((qint32)d_localsSize) + (qint32)val;
        if (fo >= -2048 && fo + 4 <= 2047) {
            em.lw(T0, Fp, fo);
            em.lw(T1, Fp, fo + 4);
        } else {
            loadLocalAddr(T3, val);
            em.lw(T0, T3, 0);
            em.lw(T1, T3, 4);
        }
        pushRegPair(T0, T1);
        return 1;
    }
    case LL_ldloc_p: {
        LOAD_LOCAL_I4(T0, val);
        pushReg(T0);
        return 1;
    }
    case LL_ldloc_pp: {
        qint32 fo = -((qint32)d_localsSize) + (qint32)val;
        if (fo >= -2048 && fo + 4 <= 2047) {
            em.lw(T0, Fp, fo);
            em.lw(T1, Fp, fo + 4);
        } else {
            loadLocalAddr(T3, val);
            em.lw(T0, T3, 0);
            em.lw(T1, T3, 4);
        }
        pushRegPair(T0, T1);
        return 1;
    }
    case LL_ldloca:
        loadLocalAddr(T0, val);
        pushReg(T0);
        return 1;
    case LL_ldloc_vt: {
        Q_ASSERT(pc + 1 < (int)proc.ops.size());
        quint32 size = proc.ops[pc + 1].val;
        quint32 aligned = (size + 3) & ~3;
        loadLocalAddr(T3, val);
        if (aligned <= 2047)
            em.addi(Sp, Sp, -(qint32)aligned);
        else {
            loadImm32(T4, aligned);
            em.sub(Sp, Sp, T4);
        }
        copyWords(Sp, 0, T3, 0, aligned);
        return 2;
    }

    case LL_stloc_i1: {
        popReg(T0);
        loadLocalAddr(T3, val);
        em.sb(T0, T3, 0);
        return 1;
    }
    case LL_stloc_i2: {
        popReg(T0);
        loadLocalAddr(T3, val);
        em.sh(T0, T3, 0);
        return 1;
    }
    case LL_stloc_i4:
    case LL_stloc_r4:
    case LL_stloc_p: {
        popReg(T0);
        STORE_LOCAL_I4(T0, val);
        return 1;
    }
    case LL_stloc_i8:
    case LL_stloc_r8: {
        popRegPair(T0, T1);
        qint32 fo = -((qint32)d_localsSize) + (qint32)val;
        if (fo >= -2048 && fo + 4 <= 2047) {
            em.sw(T0, Fp, fo);
            em.sw(T1, Fp, fo + 4);
        } else {
            loadLocalAddr(T3, val);
            em.sw(T0, T3, 0);
            em.sw(T1, T3, 4);
        }
        return 1;
    }
    case LL_stloc_pp: {
        popRegPair(T0, T1);
        qint32 fo = -((qint32)d_localsSize) + (qint32)val;
        if (fo >= -2048 && fo + 4 <= 2047) {
            em.sw(T0, Fp, fo);
            em.sw(T1, Fp, fo + 4);
        } else {
            loadLocalAddr(T3, val);
            em.sw(T0, T3, 0);
            em.sw(T1, T3, 4);
        }
        return 1;
    }
    case LL_stloc_vt: {
        Q_ASSERT(pc + 1 < (int)proc.ops.size());
        quint32 size = proc.ops[pc + 1].val;
        quint32 aligned = (size + 3) & ~3;
        loadLocalAddr(T3, val);
        copyWords(T3, 0, Sp, 0, aligned);
        if (aligned <= 2047)
            em.addi(Sp, Sp, (qint32)aligned);
        else {
            loadImm32(T4, aligned);
            em.add(Sp, Sp, T4);
        }
        return 2;
    }

    case LL_ldarg_i1: {
        loadArgAddr(T3, val);
        em.lb(T0, T3, 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldarg_i2: {
        loadArgAddr(T3, val);
        em.lh(T0, T3, 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldarg_i4:
    case LL_ldarg_u4:
    case LL_ldarg_r4:
    case LL_ldarg_p: {
        LOAD_ARG_I4(T0, val);
        pushReg(T0);
        return 1;
    }
    case LL_ldarg_i8:
    case LL_ldarg_u8:
    case LL_ldarg_r8: {
        qint32 fo = FP_TO_ARGS + (qint32)val;
        if (fo >= -2048 && fo + 4 <= 2047) {
            em.lw(T0, Fp, fo);
            em.lw(T1, Fp, fo + 4);
        } else {
            loadArgAddr(T3, val);
            em.lw(T0, T3, 0);
            em.lw(T1, T3, 4);
        }
        pushRegPair(T0, T1);
        return 1;
    }
    case LL_ldarg_u1: {
        loadArgAddr(T3, val);
        em.lbu(T0, T3, 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldarg_u2: {
        loadArgAddr(T3, val);
        em.lhu(T0, T3, 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldarg_pp: {
        qint32 fo = FP_TO_ARGS + (qint32)val;
        if (fo >= -2048 && fo + 4 <= 2047) {
            em.lw(T0, Fp, fo);
            em.lw(T1, Fp, fo + 4);
        } else {
            loadArgAddr(T3, val);
            em.lw(T0, T3, 0);
            em.lw(T1, T3, 4);
        }
        pushRegPair(T0, T1);
        return 1;
    }
    case LL_ldarg_vt: {
        Q_ASSERT(pc + 1 < (int)proc.ops.size());
        quint32 size = proc.ops[pc + 1].val;
        quint32 aligned = (size + 3) & ~3;
        loadArgAddr(T3, val);
        if (aligned <= 2047)
            em.addi(Sp, Sp, -(qint32)aligned);
        else {
            loadImm32(T4, aligned);
            em.sub(Sp, Sp, T4);
        }
        copyWords(Sp, 0, T3, 0, aligned);
        return 2;
    }
    case LL_ldarga:
        loadArgAddr(T0, val);
        pushReg(T0);
        return 1;

    case LL_starg_i1: {
        popReg(T0);
        loadArgAddr(T3, val);
        em.sb(T0, T3, 0);
        return 1;
    }
    case LL_starg_i2: {
        popReg(T0);
        loadArgAddr(T3, val);
        em.sh(T0, T3, 0);
        return 1;
    }
    case LL_starg_i4:
    case LL_starg_r4:
    case LL_starg_p: {
        popReg(T0);
        STORE_ARG_I4(T0, val);
        return 1;
    }
    case LL_starg_i8:
    case LL_starg_r8: {
        popRegPair(T0, T1);
        qint32 fo = FP_TO_ARGS + (qint32)val;
        if (fo >= -2048 && fo + 4 <= 2047) {
            em.sw(T0, Fp, fo);
            em.sw(T1, Fp, fo + 4);
        } else {
            loadArgAddr(T3, val);
            em.sw(T0, T3, 0);
            em.sw(T1, T3, 4);
        }
        return 1;
    }
    case LL_starg_pp: {
        popRegPair(T0, T1);
        qint32 fo = FP_TO_ARGS + (qint32)val;
        if (fo >= -2048 && fo + 4 <= 2047) {
            em.sw(T0, Fp, fo);
            em.sw(T1, Fp, fo + 4);
        } else {
            loadArgAddr(T3, val);
            em.sw(T0, T3, 0);
            em.sw(T1, T3, 4);
        }
        return 1;
    }
    case LL_starg_vt: {
        Q_ASSERT(pc + 1 < (int)proc.ops.size());
        quint32 size = proc.ops[pc + 1].val;
        quint32 aligned = (size + 3) & ~3;
        loadArgAddr(T3, val);
        copyWords(T3, 0, Sp, 0, aligned);
        if (aligned <= 2047)
            em.addi(Sp, Sp, (qint32)aligned);
        else {
            loadImm32(T4, aligned);
            em.add(Sp, Sp, T4);
        }
        return 2;
    }

    case LL_ldvar_i1:
        loadVarAddr(T3, val);
        em.lb(T0, T3, 0);
        pushReg(T0);
        return 1;
    case LL_ldvar_i2:
        loadVarAddr(T3, val);
        em.lh(T0, T3, 0);
        pushReg(T0);
        return 1;
    case LL_ldvar_i4:
    case LL_ldvar_u4:
    case LL_ldvar_r4:
    case LL_ldvar_p:
        loadVarAddr(T3, val);
        em.lw(T0, T3, 0);
        pushReg(T0);
        return 1;
    case LL_ldvar_i8:
    case LL_ldvar_u8:
    case LL_ldvar_r8:
    case LL_ldvar_pp:
        loadVarAddr(T3, val);
        em.lw(T0, T3, 0);
        em.lw(T1, T3, 4);
        pushRegPair(T0, T1);
        return 1;
    case LL_ldvar_u1:
        loadVarAddr(T3, val);
        em.lbu(T0, T3, 0);
        pushReg(T0);
        return 1;
    case LL_ldvar_u2:
        loadVarAddr(T3, val);
        em.lhu(T0, T3, 0);
        pushReg(T0);
        return 1;
    case LL_ldvara:
        loadVarAddr(T0, val);
        pushReg(T0);
        return 1;
    case LL_ldvar_vt: {
        Q_ASSERT(pc + 1 < (int)proc.ops.size());
        quint32 size = proc.ops[pc + 1].val;
        quint32 aligned = (size + 3) & ~3;
        loadVarAddr(T3, val);
        if (aligned <= 2047)
            em.addi(Sp, Sp, -(qint32)aligned);
        else {
            loadImm32(T4, aligned);
            em.sub(Sp, Sp, T4);
        }
        copyWords(Sp, 0, T3, 0, aligned);
        return 2;
    }

    case LL_stvar_i1:
        popReg(T0);
        loadVarAddr(T3, val);
        em.sb(T0, T3, 0);
        return 1;
    case LL_stvar_i2:
        popReg(T0);
        loadVarAddr(T3, val);
        em.sh(T0, T3, 0);
        return 1;
    case LL_stvar_i4:
    case LL_stvar_r4:
    case LL_stvar_p:
        popReg(T0);
        loadVarAddr(T3, val);
        em.sw(T0, T3, 0);
        return 1;
    case LL_stvar_i8:
    case LL_stvar_r8:
    case LL_stvar_pp:
        popRegPair(T0, T1);
        loadVarAddr(T3, val);
        em.sw(T0, T3, 0);
        em.sw(T1, T3, 4);
        return 1;
    case LL_stvar_vt: {
        Q_ASSERT(pc + 1 < (int)proc.ops.size());
        quint32 size = proc.ops[pc + 1].val;
        quint32 aligned = (size + 3) & ~3;
        loadVarAddr(T3, val);
        copyWords(T3, 0, Sp, 0, aligned);
        if (aligned <= 2047)
            em.addi(Sp, Sp, (qint32)aligned);
        else {
            loadImm32(T4, aligned);
            em.add(Sp, Sp, T4);
        }
        return 2;
    }

    case LL_add_i4:
        popReg(T1); popReg(T0);
        em.add(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_sub_i4:
        popReg(T1); popReg(T0);
        em.sub(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_mul_i4:
        popReg(T1); popReg(T0);
        em.mul(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_div_i4:
        popReg(T1); popReg(T0);
        em.div(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_div_un_i4:
        popReg(T1); popReg(T0);
        em.divu(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_rem_i4:
        popReg(T1); popReg(T0);
        em.rem(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_rem_un_i4:
        popReg(T1); popReg(T0);
        em.remu(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_neg_i4:
        popReg(T0);
        em.sub(T0, Zero, T0);
        pushReg(T0);
        return 1;
    case LL_abs_i4: {
        popReg(T0);
        // if T0 < 0, negate: T1 = T0 >> 31 (all sign bits)
        em.srai(T1, T0, 31);
        em.xor_(T0, T0, T1); // flip bits if negative
        em.sub(T0, T0, T1); // add 1 if negative
        pushReg(T0);
        return 1;
    }

    case LL_add_i8:
        popRegPair(T4, T5); popRegPair(T0, T1);
        // 64-bit add: lo = T0+T4, carry = (lo < T0), hi = T1+T5+carry
        em.add(T2, T0, T4); // T2 = lo
        em.sltu(T3, T2, T0); // T3 = carry
        em.add(T1, T1, T5);
        em.add(T1, T1, T3); // hi += carry
        em.mv(T0, T2);
        pushRegPair(T0, T1);
        return 1;
    case LL_sub_i8:
        popRegPair(T4, T5); popRegPair(T0, T1);
        em.sltu(T3, T0, T4);  // borrow = (T0 < T4)
        em.sub(T0, T0, T4);
        em.sub(T1, T1, T5);
        em.sub(T1, T1, T3);  // hi -= borrow
        pushRegPair(T0, T1);
        return 1;
    case LL_mul_i8:
        // 64x64->64: result_lo = lo(a_lo*b_lo), result_hi = hi(a_lo*b_lo) + a_lo*b_hi + a_hi*b_lo
        popRegPair(T4, T5); popRegPair(T0, T1);
        // T2 = hi(T0 * T4), T3 = lo(T0 * T4)
        em.mulhu(T2, T0, T4);    // hi of unsigned a_lo * b_lo
        em.mul(T3, T0, T4); // lo = a_lo * b_lo
        em.mul(T6, T0, T5); // a_lo * b_hi
        em.add(T2, T2, T6);
        em.mul(T6, T1, T4);  // a_hi * b_lo
        em.add(T2, T2, T6);
        em.mv(T0, T3);
        em.mv(T1, T2);
        pushRegPair(T0, T1);
        return 1;
    case LL_div_i8:
    case LL_div_un_i8:
    case LL_rem_i8:
    case LL_rem_un_i8: {
        // 64-bit div/rem via __mic$ intrinsic call (C function).
        // Stack has b (top) then a.
        const char* funcName;
        switch ((LL_op)op.op) {
        case LL_div_i8:
            funcName = "__mic$div_i8"; break;
        case LL_div_un_i8:
            funcName = "__mic$div_un_i8"; break;
        case LL_rem_i8:
            funcName = "__mic$rem_i8"; break;
        default:
            funcName = "__mic$rem_un_i8"; break;
        }
        quint32 sym = d_elf.addSymbol(funcName, 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 16, 8, true);
        return 1;
    }
    case LL_neg_i8:
        popRegPair(T0, T1);
        // negate 64-bit: ~T0:T1 + 1
        em.xori(T0, T0, -1);
        em.xori(T1, T1, -1);
        em.addi(T0, T0, 1);
        em.seqz(T2, T0); // carry if lo was 0 after +1 (wrapped)
        em.add(T1, T1, T2);
        pushRegPair(T0, T1);
        return 1;
    case LL_abs_i8: {
        popRegPair(T0, T1);
        // if hi < 0, negate
        Rv32::Label skipNeg;
        em.bge(T1, Zero, skipNeg);
        em.xori(T0, T0, -1);
        em.xori(T1, T1, -1);
        em.addi(T0, T0, 1);
        em.seqz(T2, T0);
        em.add(T1, T1, T2);
        em.bind(skipNeg);
        pushRegPair(T0, T1);
        return 1;
    }

    case LL_add_r4:
        if (d_hasFloat) {
            popFloat(Ft1); popFloat(Ft0);
            em.fadd_s(Ft0, Ft0, Ft1);
            pushFloat(Ft0);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$add_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 8, 4, true);
        }
        return 1;
    case LL_sub_r4:
        if (d_hasFloat) {
            popFloat(Ft1); popFloat(Ft0);
            em.fsub_s(Ft0, Ft0, Ft1);
            pushFloat(Ft0);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$sub_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 8, 4, true);
        }
        return 1;
    case LL_mul_r4:
        if (d_hasFloat) {
            popFloat(Ft1); popFloat(Ft0);
            em.fmul_s(Ft0, Ft0, Ft1);
            pushFloat(Ft0);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$mul_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 8, 4, true);
        }
        return 1;
    case LL_div_r4:
        if (d_hasFloat) {
            popFloat(Ft1); popFloat(Ft0);
            em.fdiv_s(Ft0, Ft0, Ft1);
            pushFloat(Ft0);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$div_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 8, 4, true);
        }
        return 1;
    case LL_neg_r4:
        if (d_hasFloat) {
            popFloat(Ft0);
            em.fneg_s(Ft0, Ft0);
            pushFloat(Ft0);
        } else {
            // Flip sign bit in integer representation
            popReg(T0);
            em.lui(T1, 0x80000);  // 0x80000000
            em.xor_(T0, T0, T1);
            pushReg(T0);
        }
        return 1;
    case LL_abs_r4:
        if (d_hasFloat) {
            popFloat(Ft0);
            em.fabs_s(Ft0, Ft0);
            pushFloat(Ft0);
        } else {
            // Clear sign bit
            popReg(T0);
            em.lui(T1, 0x80000);  // 0x80000000
            em.addi(T1, T1, -1);  // 0x7FFFFFFF
            em.and_(T0, T0, T1);
            pushReg(T0);
        }
        return 1;

    case LL_add_r8: {
        quint32 sym = d_elf.addSymbol("__mic$add_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 16, 8);
        return 1;
    }
    case LL_sub_r8: {
        quint32 sym = d_elf.addSymbol("__mic$sub_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 16, 8);
        return 1;
    }
    case LL_mul_r8: {
        quint32 sym = d_elf.addSymbol("__mic$mul_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 16, 8);
        return 1;
    }
    case LL_div_r8: {
        quint32 sym = d_elf.addSymbol("__mic$div_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 16, 8);
        return 1;
    }
    case LL_neg_r8:
        popRegPair(T0, T1);
        em.lui(T2, 0x80000);
        em.xor_(T1, T1, T2);  // flip sign bit in high word
        pushRegPair(T0, T1);
        return 1;
    case LL_abs_r8:
        popRegPair(T0, T1);
        em.lui(T2, 0x80000);
        em.addi(T2, T2, -1);  // 0x7FFFFFFF
        em.and_(T1, T1, T2);  // clear sign bit in high word
        pushRegPair(T0, T1);
        return 1;

    case LL_and_i4:
        popReg(T1); popReg(T0);
        em.and_(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_or_i4:
        popReg(T1); popReg(T0);
        em.or_(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_xor_i4:
        popReg(T1); popReg(T0);
        em.xor_(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_not_i4:
        popReg(T0);
        em.xori(T0, T0, -1);  // NOT = XOR with all 1s
        pushReg(T0);
        return 1;
    case LL_shl_i4:
        popReg(T1); popReg(T0);
        em.sll(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_shr_i4:
        popReg(T1); popReg(T0);
        em.sra(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_shr_un_i4:
        popReg(T1); popReg(T0);
        em.srl(T0, T0, T1);
        pushReg(T0);
        return 1;

    case LL_and_i8:
        popRegPair(T4, T5); popRegPair(T0, T1);
        em.and_(T0, T0, T4);
        em.and_(T1, T1, T5);
        pushRegPair(T0, T1);
        return 1;
    case LL_or_i8:
        popRegPair(T4, T5); popRegPair(T0, T1);
        em.or_(T0, T0, T4);
        em.or_(T1, T1, T5);
        pushRegPair(T0, T1);
        return 1;
    case LL_xor_i8:
        popRegPair(T4, T5); popRegPair(T0, T1);
        em.xor_(T0, T0, T4);
        em.xor_(T1, T1, T5);
        pushRegPair(T0, T1);
        return 1;
    case LL_not_i8:
        popRegPair(T0, T1);
        em.xori(T0, T0, -1);
        em.xori(T1, T1, -1);
        pushRegPair(T0, T1);
        return 1;
    case LL_shl_i8:
        // 64-bit shift left by T4 (shift amount from stack as i4)
        popReg(T4); popRegPair(T0, T1);
        // T1 = (T1 << T4) | (T0 >> (32-T4)); T0 = T0 << T4
        em.addi(T5, Zero, 32);
        em.sub(T5, T5, T4);  // T5 = 32 - shift
        em.srl(T6, T0, T5);   // T6 = T0 >> (32 - shift)
        em.sll(T1, T1, T4);  // T1 <<= shift
        em.or_(T1, T1, T6);
        em.sll(T0, T0, T4);
        pushRegPair(T0, T1);
        return 1;
    case LL_shr_i8:
        popReg(T4); popRegPair(T0, T1);
        em.addi(T5, Zero, 32);
        em.sub(T5, T5, T4);
        em.sll(T6, T1, T5);
        em.srl(T0, T0, T4);
        em.or_(T0, T0, T6);
        em.sra(T1, T1, T4);
        pushRegPair(T0, T1);
        return 1;
    case LL_shr_un_i8:
        popReg(T4); popRegPair(T0, T1);
        em.addi(T5, Zero, 32);
        em.sub(T5, T5, T4);
        em.sll(T6, T1, T5);
        em.srl(T0, T0, T4);
        em.or_(T0, T0, T6);
        em.srl(T1, T1, T4);
        pushRegPair(T0, T1);
        return 1;

    case LL_ceq_i4:
        popReg(T1); popReg(T0);
        em.xor_(T0, T0, T1);
        em.seqz(T0, T0);
        pushReg(T0);
        return 1;
    case LL_cgt_i4:
        popReg(T1); popReg(T0);
        em.slt(T0, T1, T0);  // T0 > T1 iff T1 < T0
        pushReg(T0);
        return 1;
    case LL_clt_i4:
        popReg(T1); popReg(T0);
        em.slt(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_cgt_u4:
        popReg(T1); popReg(T0);
        em.sltu(T0, T1, T0);
        pushReg(T0);
        return 1;
    case LL_clt_u4:
        popReg(T1); popReg(T0);
        em.sltu(T0, T0, T1);
        pushReg(T0);
        return 1;
    case LL_ceq_p:
    case LL_cgt_p:
    case LL_clt_p:
        popReg(T1); popReg(T0);
        if (opcode == LL_ceq_p) {
            em.xor_(T0, T0, T1);
            em.seqz(T0, T0);
        } else if (opcode == LL_cgt_p) {
            em.sltu(T0, T1, T0);
        } else {
            em.sltu(T0, T0, T1);
        }
        pushReg(T0);
        return 1;

    case LL_ceq_i8: {
        popRegPair(T4, T5); popRegPair(T0, T1);
        em.xor_(T0, T0, T4);
        em.xor_(T1, T1, T5);
        em.or_(T0, T0, T1);
        em.seqz(T0, T0);
        pushReg(T0);
        return 1;
    }
    case LL_cgt_i8: {
        // a > b (signed): hi(a) > hi(b) || (hi(a)==hi(b) && lo(a) > lo(b) unsigned)
        popRegPair(T4, T5); popRegPair(T0, T1);
        Rv32::Label hiGt, hiLt, done8;
        em.blt(T5, T1, hiGt);  // if b_hi < a_hi -> a > b
        em.blt(T1, T5, hiLt);   // if a_hi < b_hi -> a <= b
        // hi equal: unsigned compare lo
        em.sltu(T0, T4, T0);   // lo(a) > lo(b) unsigned
        em.j(done8);
        em.bind(hiGt);
        em.addi(T0, Zero, 1);
        em.j(done8);
        em.bind(hiLt);
        em.mv(T0, Zero);
        em.bind(done8);
        pushReg(T0);
        return 1;
    }
    case LL_clt_i8: {
        popRegPair(T4, T5); popRegPair(T0, T1);
        Rv32::Label hiLt2, hiGt2, done82;
        em.blt(T1, T5, hiLt2);
        em.blt(T5, T1, hiGt2);
        em.sltu(T0, T0, T4);
        em.j(done82);
        em.bind(hiLt2);
        em.addi(T0, Zero, 1);
        em.j(done82);
        em.bind(hiGt2);
        em.mv(T0, Zero);
        em.bind(done82);
        pushReg(T0);
        return 1;
    }
    case LL_cgt_u8: {
        popRegPair(T4, T5); popRegPair(T0, T1);
        Rv32::Label hiGtu, hiLtu, doneu;
        em.bltu(T5, T1, hiGtu);
        em.bltu(T1, T5, hiLtu);
        em.sltu(T0, T4, T0);
        em.j(doneu);
        em.bind(hiGtu);
        em.addi(T0, Zero, 1);
        em.j(doneu);
        em.bind(hiLtu);
        em.mv(T0, Zero);
        em.bind(doneu);
        pushReg(T0);
        return 1;
    }
    case LL_clt_u8: {
        popRegPair(T4, T5); popRegPair(T0, T1);
        Rv32::Label hiLtu2, hiGtu2, doneu2;
        em.bltu(T1, T5, hiLtu2);
        em.bltu(T5, T1, hiGtu2);
        em.sltu(T0, T0, T4);
        em.j(doneu2);
        em.bind(hiLtu2);
        em.addi(T0, Zero, 1);
        em.j(doneu2);
        em.bind(hiGtu2);
        em.mv(T0, Zero);
        em.bind(doneu2);
        pushReg(T0);
        return 1;
    }

    case LL_ceq_r4:
        if (d_hasFloat) {
            popFloat(Ft1); popFloat(Ft0);
            em.feq_s(T0, Ft0, Ft1);
            pushReg(T0);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$ceq_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 8, 4, true);
        }
        return 1;
    case LL_cgt_r4:
        if (d_hasFloat) {
            popFloat(Ft1); popFloat(Ft0);
            em.flt_s(T0, Ft1, Ft0); // a > b iff b < a
            pushReg(T0);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$cgt_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 8, 4, true);
        }
        return 1;
    case LL_clt_r4:
        if (d_hasFloat) {
            popFloat(Ft1); popFloat(Ft0);
            em.flt_s(T0, Ft0, Ft1);
            pushReg(T0);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$clt_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 8, 4, true);
        }
        return 1;

    case LL_ceq_r8: {
        quint32 sym = d_elf.addSymbol("__mic$ceq_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 16, 4);
        return 1;
    }
    case LL_cgt_r8: {
        quint32 sym = d_elf.addSymbol("__mic$cgt_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 16, 4);
        return 1;
    }
    case LL_clt_r8: {
        quint32 sym = d_elf.addSymbol("__mic$clt_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 16, 4);
        return 1;
    }

    case LL_ceq_pp:
        popRegPair(T4, T5); popRegPair(T0, T1);
        em.xor_(T0, T0, T4);
        em.xor_(T1, T1, T5);
        em.or_(T0, T0, T1);
        em.seqz(T0, T0);
        pushReg(T0);
        return 1;

    case LL_ceq_ipp:
        // Compare two interface references by their object pointer only (high word)
        popRegPair(T4, T5); popRegPair(T0, T1);
        em.xor_(T0, T1, T5);
        em.seqz(T0, T0);
        pushReg(T0);
        return 1;

    case LL_conv_i1_i4:
        popReg(T0);
        em.slli(T0, T0, 24);
        em.srai(T0, T0, 24);
        pushReg(T0);
        return 1;
    case LL_conv_i1_i8:
        popRegPair(T0, T1);
        em.slli(T0, T0, 24);
        em.srai(T0, T0, 24);
        pushReg(T0);
        return 1;
    case LL_conv_i1_r4:
        if (d_hasFloat) {
            popFloat(Ft0);
            em.fcvtw_s(T0, Ft0);
            em.slli(T0, T0, 24);
            em.srai(T0, T0, 24);
            pushReg(T0);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$conv_i4_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 4, 4);
            popReg(T0);
            em.slli(T0, T0, 24);
            em.srai(T0, T0, 24);
            pushReg(T0);
        }
        return 1;
    case LL_conv_i1_r8: {
        quint32 sym = d_elf.addSymbol("__mic$conv_i4_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 8, 4);
        popReg(T0);
        em.slli(T0, T0, 24);
        em.srai(T0, T0, 24);
        pushReg(T0);
        return 1;
    }
    case LL_conv_i2_i4:
        popReg(T0);
        em.slli(T0, T0, 16);
        em.srai(T0, T0, 16);
        pushReg(T0);
        return 1;
    case LL_conv_i2_i8:
        popRegPair(T0, T1);
        em.slli(T0, T0, 16);
        em.srai(T0, T0, 16);
        pushReg(T0);
        return 1;
    case LL_conv_i2_r4:
        if (d_hasFloat) {
            popFloat(Ft0);
            em.fcvtw_s(T0, Ft0);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$conv_i4_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 4, 4);
            popReg(T0);
        }
        em.slli(T0, T0, 16);
        em.srai(T0, T0, 16);
        pushReg(T0);
        return 1;
    case LL_conv_i2_r8: {
        quint32 sym = d_elf.addSymbol("__mic$conv_i4_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 8, 4);
        popReg(T0);
        em.slli(T0, T0, 16);
        em.srai(T0, T0, 16);
        pushReg(T0);
        return 1;
    }
    case LL_conv_i4_i8:
        popRegPair(T0, T1);
        pushReg(T0);
        return 1;
    case LL_conv_i4_r4:
        if (d_hasFloat) {
            popFloat(Ft0);
            em.fcvtw_s(T0, Ft0);
            pushReg(T0);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$conv_i4_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 4, 4);
        }
        return 1;
    case LL_conv_i4_r8: {
        quint32 sym = d_elf.addSymbol("__mic$conv_i4_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 8, 4);
        return 1;
    }
    case LL_conv_i8_i4:
        popReg(T0);
        em.srai(T1, T0, 31);
        pushRegPair(T0, T1);
        return 1;
    case LL_conv_i8_r4:
        if (d_hasFloat) {
            popFloat(Ft0);
            em.fcvtw_s(T0, Ft0);
            em.srai(T1, T0, 31);
            pushRegPair(T0, T1);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$conv_i4_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 4, 4);
            popReg(T0);
            em.srai(T1, T0, 31);
            pushRegPair(T0, T1);
        }
        return 1;
    case LL_conv_i8_r8: {
        quint32 sym = d_elf.addSymbol("__mic$conv_i4_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 8, 4);
        popReg(T0);
        em.srai(T1, T0, 31);
        pushRegPair(T0, T1);
        return 1;
    }
    case LL_conv_u1_i4:
        popReg(T0);
        em.andi(T0, T0, 0xFF);
        pushReg(T0);
        return 1;
    case LL_conv_u1_i8:
        popRegPair(T0, T1);
        em.andi(T0, T0, 0xFF);
        pushReg(T0);
        return 1;
    case LL_conv_u1_r4:
        if (d_hasFloat) {
            popFloat(Ft0);
            em.fcvtw_s(T0, Ft0);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$conv_i4_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 4, 4);
            popReg(T0);
        }
        em.andi(T0, T0, 0xFF);
        pushReg(T0);
        return 1;
    case LL_conv_u1_r8: {
        quint32 sym = d_elf.addSymbol("__mic$conv_i4_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 8, 4);
        popReg(T0);
        em.andi(T0, T0, 0xFF);
        pushReg(T0);
        return 1;
    }
    case LL_conv_u2_i4:
        popReg(T0);
        em.slli(T0, T0, 16);
        em.srli(T0, T0, 16);
        pushReg(T0);
        return 1;
    case LL_conv_u2_i8:
        popRegPair(T0, T1);
        em.slli(T0, T0, 16);
        em.srli(T0, T0, 16);
        pushReg(T0);
        return 1;
    case LL_conv_u2_r4:
        if (d_hasFloat) {
            popFloat(Ft0);
            em.fcvtw_s(T0, Ft0);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$conv_i4_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 4, 4);
            popReg(T0);
        }
        em.slli(T0, T0, 16);
        em.srli(T0, T0, 16);
        pushReg(T0);
        return 1;
    case LL_conv_u2_r8: {
        quint32 sym = d_elf.addSymbol("__mic$conv_i4_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 8, 4);
        popReg(T0);
        em.slli(T0, T0, 16);
        em.srli(T0, T0, 16);
        pushReg(T0);
        return 1;
    }
    case LL_conv_u4_i8:
        popRegPair(T0, T1);
        pushReg(T0);
        return 1;
    case LL_conv_u4_r4:
        if (d_hasFloat) {
            popFloat(Ft0);
            em.fcvtwu_s(T0, Ft0);
            pushReg(T0);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$conv_u4_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 4, 4);
        }
        return 1;
    case LL_conv_u4_r8: {
        quint32 sym = d_elf.addSymbol("__mic$conv_u4_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 8, 4);
        return 1;
    }
    case LL_conv_u8_i4:
        popReg(T0);
        em.mv(T1, Zero);
        pushRegPair(T0, T1);
        return 1;
    case LL_conv_u8_r4:
        if (d_hasFloat) {
            popFloat(Ft0);
            em.fcvtwu_s(T0, Ft0);
            em.mv(T1, Zero);
            pushRegPair(T0, T1);
        } else {
            quint32 sym = d_elf.addSymbol("__mic$conv_u4_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 4, 4);
            popReg(T0);
            em.mv(T1, Zero);
            pushRegPair(T0, T1);
        }
        return 1;
    case LL_conv_u8_r8: {
        quint32 sym = d_elf.addSymbol("__mic$conv_u4_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 8, 4);
        popReg(T0);
        em.mv(T1, Zero);
        pushRegPair(T0, T1);
        return 1;
    }
    // val != 0 means the source integer is unsigned.
    case LL_conv_r4_i4:
        if (d_hasFloat) {
            popReg(T0);
            em.fmvw_x(Ft0, T0);
            if (val)
                em.fcvts_wu(Ft0, T0);
            else
                em.fcvts_w(Ft0, T0);
            pushFloat(Ft0);
        } else {
            quint32 sym = d_elf.addSymbol(val ? "__mic$conv_r4_u4" : "__mic$conv_r4_i4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
            emitExternCall(sym, 4, 4);
        }
        return 1;
    case LL_conv_r4_i8: {
        // Full 64-bit source. RV32 has no 64-bit int->float instruction (and
        // float arithmetic is done in software), so use a runtime helper that
        // takes the full 8-byte value rather than truncating to 32 bits.
        quint32 sym = d_elf.addSymbol(val ? "__mic$conv_r4_u8" : "__mic$conv_r4_i8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 8, 4);
        return 1;
    }
    case LL_conv_r4_r8: {
        quint32 sym = d_elf.addSymbol("__mic$conv_r4_r8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 8, 4);
        return 1;
    }
    case LL_conv_r8_i4: {
        quint32 sym = d_elf.addSymbol(val ? "__mic$conv_r8_u4" : "__mic$conv_r8_i4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 4, 8);
        return 1;
    }
    case LL_conv_r8_i8: {
        // Full 64-bit source -> f64 via a runtime helper taking the full 8-byte
        // value rather than truncating to 32 bits.
        quint32 sym = d_elf.addSymbol(val ? "__mic$conv_r8_u8" : "__mic$conv_r8_i8", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 8, 8);
        return 1;
    }
    case LL_conv_r8_r4: {
        quint32 sym = d_elf.addSymbol("__mic$conv_r8_r4", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        emitExternCall(sym, 4, 8);
        return 1;
    }

    case LL_br: {
        int target = pc + 1 + (op.minus ? -1 : 1) * (int)val;
        Label& lbl = getLabel(target);
        em.j(lbl);
        return 1;
    }
    case LL_brfalse_i4: {
        int target = pc + 1 + (op.minus ? -1 : 1) * (int)val;
        popReg(T0);
        Label& lbl = getLabel(target);
        em.beq(T0, Zero, lbl);
        return 1;
    }

    case LL_call:
    case LL_callinst: {
        Procedure* callee = d_code.getProc(val);

        if (d_useRvAbi) {
            quint32 alignGap = emitArgAlignment(callee->decl);
            Q_UNUSED(alignGap);

            quint32 argsSize = callee->argsSize;
            quint32 returnSize = callee->returnSize;
            quint32 regBytes = argsSize < 32 ? argsSize : 32;
            quint32 overflowBytes = argsSize > 32 ? argsSize - 32 : 0;

            if (regBytes >= 4)
                em.lw(A0, Sp, 0);
            if (regBytes >= 8)
                em.lw(A1, Sp, 4);
            if (regBytes >= 12)
                em.lw(A2, Sp, 8);
            if (regBytes >= 16)
                em.lw(A3, Sp, 12);
            if (regBytes >= 20)
                em.lw(A4, Sp, 16);
            if (regBytes >= 24)
                em.lw(A5, Sp, 20);
            if (regBytes >= 28)
                em.lw(A6, Sp, 24);
            if (regBytes >= 32)
                em.lw(A7, Sp, 28);

            if (regBytes > 0) {
                if (regBytes <= 2047)
                    em.addi(Sp, Sp, (qint32)regBytes);
                else {
                    loadImm32(T3, regBytes);
                    em.add(Sp, Sp, T3);
                }
            }

            quint32 paddingNeeded = 0;
            if (returnSize > 8) {
                qint32 extra = (qint32)returnSize - 32 - (qint32)overflowBytes;
                if (extra > 0) {
                    paddingNeeded = ((quint32)extra + 3) & ~3;
                    if (paddingNeeded <= 2047)
                        em.addi(Sp, Sp, -(qint32)paddingNeeded);
                    else {
                        loadImm32(T3, paddingNeeded);
                        em.sub(Sp, Sp, T3);
                    }
                    for (quint32 w = 0; w < overflowBytes; w += 4) {
                        em.lw(T3, Sp, (qint32)(paddingNeeded + w));
                        em.sw(T3, Sp, (qint32)w);
                    }
                }
            }

            ForeignSym fs = callee->decl->foreignSym();
            if (fs.kind == ForeignSym::Address) {
                // Foreign procedure bound to an absolute address: indirect call via T3,
                // a temporary not used to pass arguments (a0-a7).
                loadImm32(T3, (quint32)fs.address);
                emitIndirectCall(T3);
            } else if (fs.kind == ForeignSym::Named)
                // A foreign proc with an explicit name is always an external reference.
                emitCall(getOrCreateExtSymbol(val));
            else if (d_procSymbols.contains(val))
                emitCall(d_procSymbols[val]);
            else
                emitCall(getOrCreateExtSymbol(val));

            if (returnSize <= 8) {
                if (overflowBytes > 0) {
                    if (overflowBytes <= 2047)
                        em.addi(Sp, Sp, (qint32)overflowBytes);
                    else {
                        loadImm32(T3, overflowBytes);
                        em.add(Sp, Sp, T3);
                    }
                }
                if (returnSize >= 8)
                    pushRegPair(A0, A1);
                else if( returnSize > 0 )
                    pushReg(A0);
            } else {
                quint32 totalOnStack = 32 + overflowBytes + paddingNeeded;
                if (totalOnStack > returnSize) {
                    quint32 excess = totalOnStack - returnSize;
                    for (qint32 w = (qint32)returnSize - 4; w >= 0; w -= 4) {
                        em.lw(T3, Sp, w);
                        em.sw(T3, Sp, (qint32)((qint32)w + (qint32)excess));
                    }
                    if (excess <= 2047)
                        em.addi(Sp, Sp, (qint32)excess);
                    else {
                        loadImm32(T3, excess);
                        em.add(Sp, Sp, T3);
                    }
                }
            }
        } else {
            // Old convention
            quint32 alignGap = emitArgAlignment(callee->decl);
            Q_UNUSED(alignGap);

            quint32 padding = 0;
            if (callee->returnSize > callee->argsSize)
                padding = callee->returnSize - callee->argsSize;
            if (padding > 0) {
                if (padding <= 2047)
                    em.addi(Sp, Sp, -(qint32)padding);
                else {
                    loadImm32(T3, padding);
                    em.sub(Sp, Sp, T3);
                }
                for (quint32 w = 0; w < callee->argsSize; w += 4) {
                    em.lw(T0, Sp, (qint32)(padding + w));
                    em.sw(T0, Sp, (qint32)w);
                }
            }

            ForeignSym fs = callee->decl->foreignSym();
            if (fs.kind == ForeignSym::Address) {
                // Foreign procedure bound to an absolute address: indirect call via T3.
                loadImm32(T3, (quint32)fs.address);
                emitIndirectCall(T3);
            } else if (fs.kind == ForeignSym::Named)
                // A foreign proc with an explicit name is always an external reference.
                emitCall(getOrCreateExtSymbol(val));
            else if (d_procSymbols.contains(val))
                emitCall(d_procSymbols[val]);
            else
                emitCall(getOrCreateExtSymbol(val));

            emitCallStackAdj(callee->argsSize + padding, callee->returnSize);
        }
        return 1;
    }

    case LL_ret: {
        quint32 retSize = val;
        if (d_useRvAbi) {
            if (retSize <= 8) {
                if (retSize >= 8)
                    popRegPair(A0, A1);
                else if( retSize > 0 )
                    popReg(A0);
            } else {
                for (quint32 w = 0; w < retSize; w += 4) {
                    em.lw(T0, Sp, (qint32)w);
                    qint32 dstOff = (qint32)(8 + w);
                    if (dstOff >= -2048 && dstOff <= 2047)
                        em.sw(T0, Fp, dstOff);
                    else {
                        loadImm32(T3, (quint32)dstOff);
                        em.add(T3, Fp, T3);
                        em.sw(T0, T3, 0);
                    }
                }
            }
        } else {
            for (quint32 w = 0; w < retSize; w += 4) {
                em.lw(T0, Sp, (qint32)w);
                qint32 dstOff = (qint32)(FP_TO_ARGS + w);
                if (dstOff >= -2048 && dstOff <= 2047)
                    em.sw(T0, Fp, dstOff);
                else {
                    loadImm32(T3, (quint32)dstOff);
                    em.add(T3, Fp, T3);
                    em.sw(T0, T3, 0);
                }
            }
        }
        emitEpilogue();
        return 1;
    }
    case LL_ret_void:
        emitEpilogue();
        return 1;

    case LL_ldind_i1:
        popReg(T0); em.lb(T0, T0, 0); pushReg(T0);
        return 1;
    case LL_ldind_i2:
        popReg(T0); em.lh(T0, T0, 0); pushReg(T0);
        return 1;
    case LL_ldind_i4:
    case LL_ldind_u4:
    case LL_ldind_r4:
    case LL_ldind_p:
        popReg(T0); em.lw(T0, T0, 0); pushReg(T0);
        return 1;
    case LL_ldind_i8:
    case LL_ldind_u8:
    case LL_ldind_r8:
        popReg(T3);
        em.lw(T0, T3, 0);
        em.lw(T1, T3, 4);
        pushRegPair(T0, T1);
        return 1;
    case LL_ldind_u1:
        popReg(T0); em.lbu(T0, T0, 0); pushReg(T0);
        return 1;
    case LL_ldind_u2:
        popReg(T0); em.lhu(T0, T0, 0); pushReg(T0);
        return 1;
    case LL_ldind_vt: {
        quint32 size = val;
        quint32 aligned = (size + 3) & ~3;
        popReg(T3);
        if (aligned <= 2047)
            em.addi(Sp, Sp, -(qint32)aligned);
        else {
            loadImm32(T4, aligned);
            em.sub(Sp, Sp, T4);
        }
        copyWords(Sp, 0, T3, 0, aligned);
        return 1;
    }
    case LL_ldind_str: {
        quint32 size = val;
        quint32 aligned = (size + 3) & ~3;
        popReg(T3);
        if (aligned <= 2047)
            em.addi(Sp, Sp, -(qint32)aligned);
        else {
            loadImm32(T4, aligned);
            em.sub(Sp, Sp, T4);
        }
        copyWords(Sp, 0, T3, 0, aligned);
        return 1;
    }

    case LL_stind_i1:
        popReg(T0); popReg(T1);
        em.sb(T0, T1, 0);
        return 1;
    case LL_stind_i2:
        popReg(T0); popReg(T1);
        em.sh(T0, T1, 0);
        return 1;
    case LL_stind_i4:
    case LL_stind_r4:
    case LL_stind_p:
        popReg(T0); popReg(T1);
        em.sw(T0, T1, 0);
        return 1;
    case LL_stind_i8:
    case LL_stind_r8:
        popRegPair(T0, T1);
        popReg(T4);
        em.sw(T0, T4, 0);
        em.sw(T1, T4, 4);
        return 1;
    case LL_stind_vt: {
        quint32 size = val;
        quint32 aligned = (size + 3) & ~3;
        loadFromSp(T3, aligned);
        copyWords(T3, 0, Sp, 0, size);
        quint32 total = aligned + Slot4;
        if (total <= 2047)
            em.addi(Sp, Sp, (qint32)total);
        else {
            loadImm32(T4, total);
            em.add(Sp, Sp, T4);
        }
        return 1;
    }

    case LL_ldfld_i1: {
        popReg(T0);
        qint32 off = (qint32)val;
        if (off >= -2048 && off <= 2047) {
            em.lb(T0, T0, off);
        } else {
            loadImm32(T3, val);
            em.add(T0, T0, T3);
            em.lb(T0, T0, 0);
        }
        pushReg(T0);
        return 1;
    }
    case LL_ldfld_i2: {
        popReg(T0);
        qint32 off = (qint32)val;
        if (off >= -2048 && off <= 2047) {
            em.lh(T0, T0, off);
        } else {
            loadImm32(T3, val);
            em.add(T0, T0, T3);
            em.lh(T0, T0, 0);
        }
        pushReg(T0);
        return 1;
    }
    case LL_ldfld_i4:
    case LL_ldfld_u4:
    case LL_ldfld_r4:
    case LL_ldfld_p: {
        popReg(T3);
        qint32 off = (qint32)val;
        if (off >= -2048 && off <= 2047) {
            em.lw(T0, T3, off);
        } else {
            loadImm32(T4, val);
            em.add(T3, T3, T4);
            em.lw(T0, T3, 0);
        }
        pushReg(T0);
        return 1;
    }
    case LL_ldfld_i8:
    case LL_ldfld_u8:
    case LL_ldfld_r8: {
        popReg(T3);
        qint32 off = (qint32)val;
        if (off >= -2048 && off + 4 <= 2047) {
            em.lw(T0, T3, off);
            em.lw(T1, T3, off + 4);
        } else {
            loadImm32(T4, val);
            em.add(T3, T3, T4);
            em.lw(T0, T3, 0);
            em.lw(T1, T3, 4);
        }
        pushRegPair(T0, T1);
        return 1;
    }
    case LL_ldfld_u1: {
        popReg(T0);
        qint32 off = (qint32)val;
        if (off >= -2048 && off <= 2047) {
            em.lbu(T0, T0, off);
        } else {
            loadImm32(T3, val);
            em.add(T0, T0, T3);
            em.lbu(T0, T0, 0);
        }
        pushReg(T0);
        return 1;
    }
    case LL_ldfld_u2: {
        popReg(T0);
        qint32 off = (qint32)val;
        if (off >= -2048 && off <= 2047) {
            em.lhu(T0, T0, off);
        } else {
            loadImm32(T3, val);
            em.add(T0, T0, T3);
            em.lhu(T0, T0, 0);
        }
        pushReg(T0);
        return 1;
    }
    case LL_ldfld_pp: {
        popReg(T3);
        qint32 off = (qint32)val;
        if (off >= -2048 && off + 4 <= 2047) {
            em.lw(T0, T3, off);
            em.lw(T1, T3, off + 4);
        } else {
            loadImm32(T4, val);
            em.add(T3, T3, T4);
            em.lw(T0, T3, 0);
            em.lw(T1, T3, 4);
        }
        pushRegPair(T0, T1);
        return 1;
    }
    case LL_ldflda:
        popReg(T0);
        if (val != 0) {
            if ((qint32)val >= -2048 && (qint32)val <= 2047)
                em.addi(T0, T0, (qint32)val);
            else {
                loadImm32(T3, val);
                em.add(T0, T0, T3);
            }
        }
        pushReg(T0);
        return 1;
    case LL_ldfld_vt: {
        Q_ASSERT(pc + 1 < (int)proc.ops.size());
        quint32 size = proc.ops[pc + 1].val;
        quint32 aligned = (size + 3) & ~3;
        popReg(T3);
        if (val != 0) {
            if ((qint32)val >= -2048 && (qint32)val <= 2047)
                em.addi(T3, T3, (qint32)val);
            else {
                loadImm32(T4, val);
                em.add(T3, T3, T4);
            }
        }
        if (aligned <= 2047)
            em.addi(Sp, Sp, -(qint32)aligned);
        else {
            loadImm32(T4, aligned);
            em.sub(Sp, Sp, T4);
        }
        copyWords(Sp, 0, T3, 0, aligned);
        return 2;
    }

    case LL_stfld_i1: {
        popReg(T0); popReg(T1);
        qint32 off = (qint32)val;
        if (off >= -2048 && off <= 2047)
            em.sb(T0, T1, off);
        else {
            loadImm32(T3, val);
            em.add(T1, T1, T3);
            em.sb(T0, T1, 0);
        }
        return 1;
    }
    case LL_stfld_i2: {
        popReg(T0); popReg(T1);
        qint32 off = (qint32)val;
        if (off >= -2048 && off <= 2047)
            em.sh(T0, T1, off);
        else {
            loadImm32(T3, val);
            em.add(T1, T1, T3);
            em.sh(T0, T1, 0);
        }
        return 1;
    }
    case LL_stfld_i4:
    case LL_stfld_r4:
    case LL_stfld_p: {
        popReg(T0); popReg(T1);
        qint32 off = (qint32)val;
        if (off >= -2048 && off <= 2047)
            em.sw(T0, T1, off);
        else {
            loadImm32(T3, val);
            em.add(T1, T1, T3);
            em.sw(T0, T1, 0);
        }
        return 1;
    }
    case LL_stfld_i8:
    case LL_stfld_r8: {
        popRegPair(T0, T1); popReg(T4);
        qint32 off = (qint32)val;
        if (off >= -2048 && off + 4 <= 2047) {
            em.sw(T0, T4, off);
            em.sw(T1, T4, off + 4);
        } else {
            loadImm32(T3, val);
            em.add(T4, T4, T3);
            em.sw(T0, T4, 0);
            em.sw(T1, T4, 4);
        }
        return 1;
    }
    case LL_stfld_pp: {
        popRegPair(T0, T1); popReg(T4);
        qint32 off = (qint32)val;
        if (off >= -2048 && off + 4 <= 2047) {
            em.sw(T0, T4, off);
            em.sw(T1, T4, off + 4);
        } else {
            loadImm32(T3, val);
            em.add(T4, T4, T3);
            em.sw(T0, T4, 0);
            em.sw(T1, T4, 4);
        }
        return 1;
    }
    case LL_stfld_vt: {
        Q_ASSERT(pc + 1 < (int)proc.ops.size());
        quint32 size = proc.ops[pc + 1].val;
        quint32 aligned = (size + 3) & ~3;
        loadFromSp(T3, aligned);
        if (val != 0) {
            if ((qint32)val >= -2048 && (qint32)val <= 2047)
                em.addi(T3, T3, (qint32)val);
            else {
                loadImm32(T4, val);
                em.add(T3, T3, T4);
            }
        }
        copyWords(T3, 0, Sp, 0, size);
        quint32 total = aligned + Slot4;
        if (total <= 2047)
            em.addi(Sp, Sp, (qint32)total);
        else {
            loadImm32(T4, total);
            em.add(Sp, Sp, T4);
        }
        return 2;
    }

    case LL_ldelem_i1: {
        popReg(T1); popReg(T0);
        em.add(T0, T0, T1);
        em.lb(T0, T0, 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldelem_i2: {
        popReg(T1); popReg(T0);
        em.slli(T1, T1, 1);
        em.add(T0, T0, T1);
        em.lh(T0, T0, 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldelem_i4:
    case LL_ldelem_u4:
    case LL_ldelem_r4:
    case LL_ldelem_p: {
        popReg(T1); popReg(T0);
        em.slli(T1, T1, 2);
        em.add(T0, T0, T1);
        em.lw(T0, T0, 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldelem_i8:
    case LL_ldelem_u8:
    case LL_ldelem_r8: {
        popReg(T1); popReg(T3);
        em.slli(T1, T1, 3);
        em.add(T3, T3, T1);
        em.lw(T0, T3, 0);
        em.lw(T1, T3, 4);
        pushRegPair(T0, T1);
        return 1;
    }
    case LL_ldelem_u1: {
        popReg(T1); popReg(T0);
        em.add(T0, T0, T1);
        em.lbu(T0, T0, 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldelem_u2: {
        popReg(T1); popReg(T0);
        em.slli(T1, T1, 1);
        em.add(T0, T0, T1);
        em.lhu(T0, T0, 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldelema: {
        popReg(T1); popReg(T0);
        if (val == 1)
            em.add(T0, T0, T1);
        else if (val == 2) {
            em.slli(T1, T1, 1);
            em.add(T0, T0, T1);
        } else if (val == 4) {
            em.slli(T1, T1, 2);
            em.add(T0, T0, T1);
        } else if (val == 8) {
            em.slli(T1, T1, 3);
            em.add(T0, T0, T1);
        } else {
            loadImm32(T4, val);
            em.mul(T1, T1, T4);
            em.add(T0, T0, T1);
        }
        pushReg(T0);
        return 1;
    }
    case LL_ldelem_vt: {
        quint32 elemSize = val;
        quint32 aligned = (elemSize + 3) & ~3;
        popReg(T1); popReg(T3);
        if (elemSize == 4) {
            em.slli(T1, T1, 2);
            em.add(T3, T3, T1);
        } else {
            loadImm32(T4, elemSize);
            em.mul(T1, T1, T4);
            em.add(T3, T3, T1);
        }
        if (aligned <= 2047)
            em.addi(Sp, Sp, -(qint32)aligned);
        else {
            loadImm32(T4, aligned);
            em.sub(Sp, Sp, T4);
        }
        copyWords(Sp, 0, T3, 0, aligned);
        return 1;
    }

    case LL_stelem_i1: {
        popReg(T0); popReg(T1); popReg(T4);
        em.add(T4, T4, T1);
        em.sb(T0, T4, 0);
        return 1;
    }
    case LL_stelem_i2: {
        popReg(T0); popReg(T1); popReg(T4);
        em.slli(T1, T1, 1);
        em.add(T4, T4, T1);
        em.sh(T0, T4, 0);
        return 1;
    }
    case LL_stelem_i4:
    case LL_stelem_r4:
    case LL_stelem_p: {
        popReg(T0); popReg(T1); popReg(T4);
        em.slli(T1, T1, 2);
        em.add(T4, T4, T1);
        em.sw(T0, T4, 0);
        return 1;
    }
    case LL_stelem_i8:
    case LL_stelem_r8: {
        popRegPair(T0, T1);
        popReg(T4);
        popReg(T5);
        em.slli(T4, T4, 3);
        em.add(T5, T5, T4);
        em.sw(T0, T5, 0);
        em.sw(T1, T5, 4);
        return 1;
    }
    case LL_stelem_vt: {
        quint32 elemSize = val;
        quint32 aligned = (elemSize + 3) & ~3;
        loadFromSp(T1, aligned, T5);
        loadFromSp(T4, aligned + Slot4, T5);
        if (elemSize == 4) {
            em.slli(T1, T1, 2);
            em.add(T3, T4, T1);
        } else {
            loadImm32(T5, elemSize);
            em.mul(T1, T1, T5);
            em.add(T3, T4, T1);
        }
        copyWords(T3, 0, Sp, 0, elemSize);
        quint32 total = aligned + Slot4 + Slot4;
        if (total <= 2047)
            em.addi(Sp, Sp, (qint32)total);
        else {
            loadImm32(T4, total);
            em.add(Sp, Sp, T4);
        }
        return 1;
    }

    case LL_pop: {
        quint32 aligned = (val + 3) & ~3;
        if (aligned <= 2047)
            em.addi(Sp, Sp, (qint32)aligned);
        else {
            loadImm32(T3, aligned);
            em.add(Sp, Sp, T3);
        }
        return 1;
    }
    case LL_dup: {
        quint32 aligned = (val + 3) & ~3;
        if (aligned <= 2047)
            em.addi(Sp, Sp, -(qint32)aligned);
        else {
            loadImm32(T3, aligned);
            em.sub(Sp, Sp, T3);
        }
        copyWords(Sp, 0, Sp, (qint32)aligned, aligned);
        return 1;
    }

    case LL_alloc1:
    case LL_calloc1:
    case LL_gcalloc1: {
        quint32 allocSize;
        if (op.minus) {
            const Template& tmpl = d_code.getTemplate(val);
            allocSize = tmpl.mem.size();
        } else {
            allocSize = val;
        }
        quint32 allocSym = d_elf.addSymbol(allocator(opcode), 0, 0, 0, STB_GLOBAL, STT_FUNC);
        if (d_useRvAbi) {
            // RV-ABI: arg in a0, return in a0
            loadImm32(A0, allocSize);
            emitCall(allocSym);
            em.mv(T0, A0); // T0 = allocated ptr
            pushReg(T0); // push result on eval stack
        } else {
            // Old convention: push size on stack, call MIC$$alloc
            loadImm32(T0, allocSize);
            pushReg(T0);
            emitCall(allocSym);
            emitCallStackAdj(4, 4); // noop: arg=4, ret=4
        }

        // T0 = allocated pointer (peek from stack top)
        em.lw(T0, Sp, 0);

        if (op.minus) {
            const Template& tmpl = d_code.getTemplate(val);
            quint32 tmplSize = tmpl.mem.size();
            if (tmplSize > 0) {
                quint32 tmplOff = getOrEmitTemplate(val);
                loadAddr(T1, d_rodataSymIdx, tmplOff);
                quint32 aligned = (tmplSize + 3) & ~3;
                copyWords(T0, 0, T1, 0, aligned, T4);
            }
            emitVtableFixups(T0, tmpl);
        }
        return 1;
    }
    case LL_allocN:
    case LL_callocN:
    case LL_gcallocN: {
        quint32 elemSize;
        if (op.minus) {
            const Template& tmpl = d_code.getTemplate(val);
            elemSize = tmpl.mem.size();
        } else {
            elemSize = val;
        }
        popReg(T0); // T0 = count
        loadImm32(T1, elemSize);
        em.mul(T0, T0, T1); // T0 = totalSize

        quint32 allocSym = d_elf.addSymbol(allocator(opcode), 0, 0, 0, STB_GLOBAL, STT_FUNC);
        if (d_useRvAbi) {
            // RV-ABI: arg in a0, return in a0
            materializePending();
            em.addi(Sp, Sp, -4);
            em.sw(T0, Sp, 0);
            em.mv(A0, T0);   // a0 = totalSize (arg for MIC$$alloc)
            emitCall(allocSym);
            // a0 = allocated pointer
            em.mv(T0, A0);  // T0 = allocated ptr
            em.lw(T5, Sp, 0);
            em.addi(Sp, Sp, 4);
        } else {
            // Old convention: push size on stack, call MIC$$alloc
            pushReg(T0); // save totalSize
            pushReg(T0); // arg for alloc
            emitCall(allocSym);
            emitCallStackAdj(4, 4);
            // Stack: [totalSize] [ptr], the callee returned the pointer in the argument slot
            em.lw(T0, Sp, 0);  // T0 = allocated ptr
            em.lw(T5, Sp, 4);  // T5 = totalSize
            em.addi(Sp, Sp, 8); // pop both; the pointer is pushed again below
        }

        if (op.minus) {
            const Template& tmpl = d_code.getTemplate(val);
            quint32 tmplSize = tmpl.mem.size();
            if (tmplSize > 0) {
                quint32 tmplOff = getOrEmitTemplate(val);
                // Save base ptr
                pushReg(T0);
                if( d_useRvAbi )
                    materializePending();
                // T3 = current dest, T5 = end
                em.mv(T3, T0);
                em.add(T5, T0, T5); // T5 = end
                loadAddr(T1, d_rodataSymIdx, tmplOff);
                Rv32::Label loopLbl, doneLbl;
                em.bind(loopLbl);
                em.bgeu(T3, T5, doneLbl);
                copyWords(T3, 0, T1, 0, tmplSize, T4, T0, T2);
                // Save regs before vtable fixup
                pushReg(T5); pushReg(T3); pushReg(T1);
                emitVtableFixups(T3, tmpl);
                popReg(T1); popReg(T3); popReg(T5);
                loadImm32(T4, tmplSize);
                em.add(T3, T3, T4);
                em.j(loopLbl);
                em.bind(doneLbl);
                popReg(T0); // restore base ptr
            }
        }
        pushReg(T0);
        return 1;
    }
    case LL_free: {
        quint32 freeSym = d_elf.addSymbol("MIC$$free", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        if (d_useRvAbi) {
            // RV-ABI: arg in a0
            popReg(A0);
            emitCall(freeSym);
        } else {
            // Old convention: ptr already on stack
            emitCall(freeSym);
            em.addi(Sp, Sp, 4); // pop arg
        }
        return 1;
    }
    case LL_initobj: {
        // obsolete
        popReg(T0);
        if (op.minus) {
            const Template& tmpl = d_code.getTemplate(val);
            quint32 tmplSize = tmpl.mem.size();
            if (tmplSize > 0) {
                quint32 tmplOff = getOrEmitTemplate(val);
                loadAddr(T1, d_rodataSymIdx, tmplOff);
                quint32 aligned = (tmplSize + 3) & ~3;
                copyWords(T0, 0, T1, 0, aligned, T4);
            }
            emitVtableFixups(T0, tmpl);
        }
        return 1;
    }

    case LL_strcpy: {
        popReg(T1); popReg(T0); // T1=src, T0=dst
        loadImm32(T4, val); // T4 = max length
        Rv32::Label loopLabel, doneLabel;
        em.bind(loopLabel);
        em.beq(T4, Zero, doneLabel);
        em.lbu(T5, T1, 0);
        em.sb(T5, T0, 0);
        em.beq(T5, Zero, doneLabel);
        em.addi(T1, T1, 1);
        em.addi(T0, T0, 1);
        em.addi(T4, T4, -1);
        em.j(loopLabel);
        em.bind(doneLabel);
        return 1;
    }

    case LL_calli: {
        quint32 argsSize = val & 0x7FF;
        quint32 returnSize = ((val >> 11) & 0x7FF) & ~1u; // bit 0 encodes fpReturn
        popReg(T3); // func ptr
        emitIndirectCallWithArgs(T3, argsSize, returnSize);
        return 1;
    }
    case LL_callmi: {
        quint32 argsSize = val & 0x7FF;
        quint32 returnSize = ((val >> 11) & 0x7FF) & ~1u; // bit 0 encodes fpReturn
        popReg(T3); // method_ptr
        popReg(T0); // obj_ptr

        if (d_useRvAbi) {
            em.mv(A0, T0); // self in A0
            quint32 remainArgs = argsSize >= 4 ? argsSize - 4 : 0;
            quint32 regBytes = remainArgs < 28 ? remainArgs : 28;
            quint32 overflowBytes = remainArgs > 28 ? remainArgs - 28 : 0;
            if (regBytes >= 4)
                em.lw(A1, Sp, 0);
            if (regBytes >= 8)
                em.lw(A2, Sp, 4);
            if (regBytes >= 12)
                em.lw(A3, Sp, 8);
            if (regBytes >= 16)
                em.lw(A4, Sp, 12);
            if (regBytes >= 20)
                em.lw(A5, Sp, 16);
            if (regBytes >= 24)
                em.lw(A6, Sp, 20);
            if (regBytes >= 28)
                em.lw(A7, Sp, 24);
            if (regBytes > 0) {
                if (regBytes <= 2047)
                    em.addi(Sp, Sp, (qint32)regBytes);
                else {
                    loadImm32(T4, regBytes);
                    em.add(Sp, Sp, T4);
                }
            }

            quint32 paddingNeeded = 0;
            if (returnSize > 8) {
                qint32 extra = (qint32)returnSize - 32 - (qint32)overflowBytes;
                if (extra > 0) {
                    paddingNeeded = ((quint32)extra + 3) & ~3;
                    if (paddingNeeded <= 2047)
                        em.addi(Sp, Sp, -(qint32)paddingNeeded);
                    else {
                        loadImm32(T4, paddingNeeded);
                        em.sub(Sp, Sp, T4);
                    }
                    for (quint32 w = 0; w < overflowBytes; w += 4) {
                        em.lw(T4, Sp, (qint32)(paddingNeeded + w));
                        em.sw(T4, Sp, (qint32)w);
                    }
                }
            }

            emitIndirectCall(T3);

            if (returnSize <= 8) {
                if (overflowBytes > 0) {
                    if (overflowBytes <= 2047)
                        em.addi(Sp, Sp, (qint32)overflowBytes);
                    else {
                        loadImm32(T4, overflowBytes);
                        em.add(Sp, Sp, T4);
                    }
                }
                if (returnSize >= 8)
                    pushRegPair(A0, A1);
                else if( returnSize > 0 )
                    pushReg(A0);
            } else {
                quint32 totalOnStack = 32 + overflowBytes + paddingNeeded;
                if (totalOnStack > returnSize) {
                    quint32 excess = totalOnStack - returnSize;
                    for (qint32 w = (qint32)returnSize - 4; w >= 0; w -= 4) {
                        em.lw(T4, Sp, w);
                        em.sw(T4, Sp, (qint32)((qint32)w + (qint32)excess));
                    }
                    if (excess <= 2047)
                        em.addi(Sp, Sp, (qint32)excess);
                    else {
                        loadImm32(T4, excess);
                        em.add(Sp, Sp, T4);
                    }
                }
            }
        } else {
            pushReg(T0); // push obj_ptr back as first arg
            emitIndirectCall(T3);
            emitCallStackAdj(argsSize, returnSize);
        }
        return 1;
    }

    case LL_callvirt: {
        Procedure* callee = d_code.getProc(val);
        quint32 alignGap = emitArgAlignment(callee->decl);
        Q_UNUSED(alignGap);

        quint32 argsSize = callee->argsSize;
        quint32 returnSize = callee->returnSize;

        // Load self pointer from SP (first arg)
        em.lw(T0, Sp, 0); // T0 = self
        em.lw(T1, T0, 0); // T1 = vtable pointer

        quint32 slot = 0;
        if (callee->decl && callee->decl->getPd())
            slot = callee->decl->getPd()->slot;
        qint32 slotOff = (qint32)(slot * 4);
        if (slotOff >= -2048 && slotOff <= 2047)
            em.lw(T3, T1, slotOff);
        else {
            loadImm32(T4, slot * 4);
            em.add(T1, T1, T4);
            em.lw(T3, T1, 0);
        }

        if (d_useRvAbi) {
            quint32 regBytes = argsSize < 32 ? argsSize : 32;
            quint32 overflowBytes = argsSize > 32 ? argsSize - 32 : 0;
            if (regBytes >= 4)
                em.lw(A0, Sp, 0);
            if (regBytes >= 8)
                em.lw(A1, Sp, 4);
            if (regBytes >= 12)
                em.lw(A2, Sp, 8);
            if (regBytes >= 16)
                em.lw(A3, Sp, 12);
            if (regBytes >= 20)
                em.lw(A4, Sp, 16);
            if (regBytes >= 24)
                em.lw(A5, Sp, 20);
            if (regBytes >= 28)
                em.lw(A6, Sp, 24);
            if (regBytes >= 32)
                em.lw(A7, Sp, 28);
            if (regBytes > 0) {
                if (regBytes <= 2047)
                    em.addi(Sp, Sp, (qint32)regBytes);
                else {
                    loadImm32(T4, regBytes);
                    em.add(Sp, Sp, T4);
                }
            }

            quint32 paddingNeeded = 0;
            if (returnSize > 8) {
                qint32 extra = (qint32)returnSize - 32 - (qint32)overflowBytes;
                if (extra > 0) {
                    paddingNeeded = ((quint32)extra + 3) & ~3;
                    if (paddingNeeded <= 2047)
                        em.addi(Sp, Sp, -(qint32)paddingNeeded);
                    else {
                        loadImm32(T4, paddingNeeded);
                        em.sub(Sp, Sp, T4);
                    }
                    for (quint32 w = 0; w < overflowBytes; w += 4) {
                        em.lw(T4, Sp, (qint32)(paddingNeeded + w));
                        em.sw(T4, Sp, (qint32)w);
                    }
                }
            }

            emitIndirectCall(T3);

            if (returnSize <= 8) {
                if (overflowBytes > 0) {
                    if (overflowBytes <= 2047)
                        em.addi(Sp, Sp, (qint32)overflowBytes);
                    else {
                        loadImm32(T4, overflowBytes);
                        em.add(Sp, Sp, T4);
                    }
                }
                if (returnSize >= 8)
                    pushRegPair(A0, A1);
                else if( returnSize > 0 )
                    pushReg(A0);
            } else {
                quint32 totalOnStack = 32 + overflowBytes + paddingNeeded;
                if (totalOnStack > returnSize) {
                    quint32 excess = totalOnStack - returnSize;
                    for (qint32 w = (qint32)returnSize - 4; w >= 0; w -= 4) {
                        em.lw(T4, Sp, w);
                        em.sw(T4, Sp, (qint32)((qint32)w + (qint32)excess));
                    }
                    if (excess <= 2047)
                        em.addi(Sp, Sp, (qint32)excess);
                    else {
                        loadImm32(T4, excess);
                        em.add(Sp, Sp, T4);
                    }
                }
            }
        } else {
            emitIndirectCall(T3);
            emitCallStackAdj(argsSize, returnSize);
        }
        return 1;
    }

    case LL_ldproc: {
        loadAddr(T0, d_procSymbols.contains(val) ? d_procSymbols[val] : getOrCreateExtSymbol(val), 0);
        pushReg(T0);
        return 1;
    }
    case LL_ldmeth_struct: {
        popReg(T1); // T1 = obj pointer
        loadAddr(T0, d_procSymbols.contains(val) ? d_procSymbols[val] : getOrCreateExtSymbol(val), 0);
        pushRegPair(T0, T1);
        return 1;
    }
    case LL_ldmeth: {
        popReg(T1); // T1 = object pointer
        em.lw(T4, T1, 0); // T4 = vtable pointer
        qint32 slotOff = (qint32)(val * 4);
        if (slotOff >= -2048 && slotOff <= 2047)
            em.lw(T0, T4, slotOff);
        else {
            loadImm32(T3, val * 4);
            em.add(T4, T4, T3);
            em.lw(T0, T4, 0);
        }
        pushRegPair(T0, T1);
        return 1;
    }
    case LL_ldmeth_iface: {
        popRegPair(T4, T1); // T4 = vtable_addr, T1 = obj
        qint32 slotOff = (qint32)(val * 4);
        if (slotOff >= -2048 && slotOff <= 2047)
            em.lw(T0, T4, slotOff);
        else {
            loadImm32(T3, val * 4);
            em.add(T4, T4, T3);
            em.lw(T0, T4, 0);
        }
        pushRegPair(T0, T1);
        return 1;
    }
    case LL_ldiface: {
        popReg(T1); // T1 = obj pointer
        quint32 vtableOff = getOrEmitVtable(val);
        loadAddr(T0, d_rodataSymIdx, vtableOff);
        pushRegPair(T0, T1);
        return 1;
    }

    case LL_isinst: {
        // Runtime type check using OP2-style extension level array.
        // val = vtable index of the target type.
        // O(1): load ancestor pointer from [vtable - (extlev+1)*4], compare with target.
        Vm::Vtable* refVt = d_code.getVtable(val);

        // Compute target type's extension level via the Type hierarchy
        // (Vtable.parent may be NULL for imported base types)
        int extlev = 0;
        {
            Type* curType = refVt->type;
            while (curType) {
                Type* baseType = curType->getType();
                curType = baseType ? baseType->deref() : nullptr;
                if (curType) extlev++;
            }
        }

        popReg(T0); // T0 = object pointer

        // if obj == NULL, result is 0
        Label nullLabel, matchLabel, doneLabel;
        em.beq(T0, Zero, nullLabel);

        // T1 = object's vtable pointer (loaded from [obj+0])
        em.lw(T1, T0, 0);

        // Load ancestor pointer from [T1 - (extlev+1)*4]
        qint32 ancestorOff = -(qint32)(extlev + 1) * 4;
        em.lw(T1, T1, ancestorOff);

        // T2 = target vtable's canonical global symbol
        getOrEmitVtable(val); // ensure vtable is emitted
        quint32 vtSym = getOrCreateVtableSymbol(val);
        loadAddr(T2, vtSym, 0);

        // Compare
        em.beq(T1, T2, matchLabel);

        // No match: result = 0
        em.bind(nullLabel);
        em.addi(T0, Zero, 0);
        em.j(doneLabel);

        // Match: result = 1
        em.bind(matchLabel);
        em.addi(T0, Zero, 1);

        em.bind(doneLabel);
        pushReg(T0);
        return 1;
    }

    case LL_vt_size:
        Q_ASSERT(false);
        return 1;

    case LL_line:
        if( d_dwarf && val > 0 )
        {
            materializePending();
            d_dwarf->addLineEntry(em.currentPosition(),val);
        }
        return 1;

    case LL_invalid:
        return 1;

    case LL_nop:
        em.nop();
        return 1;

    case LL_cli:
        em.cli_macro();
        return 1;

    case LL_sti:
        em.sti_macro();
        return 1;

    case LL_getreg: {
        const quint16 regNum = val & 0xffff;
        const quint8 byteWidth = (val >> 16) & 0xff;
        if (regNum > 31) {
            if (!getSysReg(regNum))
                return setError(QString("GETREG: no such register: %1").arg(regNum)) ? -1 : -1;
            pushReg(T0);
            return 1;
        }
        Rv32::Register hwReg = rv32RegFromNum(regNum);
        if (byteWidth == 8) {
            Rv32::Register hwRegHi = rv32RegFromNum(regNum + 1);
            pushRegPair(hwReg, hwRegHi);
        } else {
            pushReg(hwReg);
        }
        return 1;
    }

    case LL_putreg: {
        const quint16 regNum = val & 0xffff;
        const quint8 byteWidth = (val >> 16) & 0xff;
        if (regNum > 31) {
            popReg(T0);
            if (!putSysReg(regNum))
                return setError(QString("PUTREG: no such register: %1").arg(regNum)) ? -1 : -1;
            return 1;
        }
        Rv32::Register hwReg = rv32RegFromNum(regNum);
        if (hwReg == Sp) {
            // the value cannot be popped to the stack pointer itself
            popReg(T0);
            em.mv(Sp, T0);
            return 1;
        }
        if (byteWidth == 8) {
            Rv32::Register hwRegHi = rv32RegFromNum(regNum + 1);
            popRegPair(hwReg, hwRegHi);
        } else {
            popReg(hwReg);
        }
        return 1;
    }

    case LL_newvla:
        qWarning() << "Rv32Renderer: not yet implemented:" << Code::op_names[opcode];
        em.nop();
        return 1;

    case LL_pcall: {
        const quint32 argsSize = val & 0x7FF;
        Q_ASSERT(proc.pcallRecordOffset >= 0);
        popReg(T3);
        materializePending();

        const quint32 chainSym = getOrCreateExceptionChainSymbol();
        const quint32 recordOffset = proc.pcallRecordOffset;
        loadLocalAddr(T0, recordOffset);
        loadAddr(T1, chainSym);
        em.lw(T2, T1, 0);
        em.sw(T2, T0, 0);
        em.sw(Fp, T0, 8);
        if (argsSize <= 2047)
            em.addi(T2, Sp, (qint32)argsSize);
        else {
            loadImm32(T2, argsSize);
            em.add(T2, Sp, T2);
        }
        em.sw(T2, T0, 12);

        Rv32::Label skipLandingPad, join;
        em.jal(T2, skipLandingPad);
        loadLocalAddr(T1, recordOffset);
        em.lw(T2, T1, 0);
        loadAddr(T1, chainSym);
        em.sw(T2, T1, 0);
        em.j(join);

        em.bind(skipLandingPad);
        em.sw(T2, T0, 4);
        em.sw(T0, T1, 0);
        emitIndirectCallWithArgs(T3, argsSize, 0);

        loadLocalAddr(T0, recordOffset);
        em.lw(T2, T0, 0);
        loadAddr(T1, chainSym);
        em.sw(T2, T1, 0);
        loadImm32(T0, 0);

        em.bind(join);
        pushReg(T0);
        return 1;
    }

    case LL_raise: {
        popReg(T0);
        materializePending();

        Rv32::Label hasException, handled, exitReturned;
        em.bne(T0, Zero, hasException);
        loadAddr(T0, getOrCreateExceptionNilSymbol());
        em.bind(hasException);

        loadAddr(T1, getOrCreateExceptionChainSymbol());
        em.lw(T1, T1, 0);
        em.bne(T1, Zero, handled);
        emitUnhandledException();
        em.j(exitReturned);

        em.bind(handled);
        em.lw(T2, T1, 4);
        em.lw(Fp, T1, 8);
        em.lw(Sp, T1, 12);
        em.jalr(Zero, T2, 0);
        em.bind(exitReturned);
        em.j(exitReturned);
        return 1;
    }

    default:
        return setError(QString("Unknown/unimplemented LL_op: %1").arg(opcode)) ? -1 : -1;
    }

    return 1;
}

bool Renderer::renderProcedure(Procedure& proc, int procIdx)
{
    if (d_useRvAbi)
        d_localsSize = (proc.localsSize + 7) & ~7;
    else
        d_localsSize = (proc.localsSize + 3) & ~3;
    d_argsSize = proc.argsSize;
    d_returnSize = proc.returnSize;

    scanBranchTargets(proc);

    emitPrologue(d_localsSize);

    if (proc.finallyPc >= 0) {
        Q_ASSERT(proc.finallyRecordOffset >= 0);
        const quint32 recordOffset = proc.finallyRecordOffset;
        const quint32 chainSym = getOrCreateExceptionChainSymbol();
        loadLocalAddr(T0, recordOffset);
        loadAddr(T1, chainSym);
        d_emitter.lw(T2, T1, 0);
        d_emitter.sw(T2, T0, 0);
        d_emitter.sw(Fp, T0, 8);
        d_emitter.sw(Sp, T0, 12);

        Rv32::Label skipLandingPad;
        d_emitter.jal(T2, skipLandingPad);
        loadLocalAddr(T1, proc.exceptionOffset);
        d_emitter.sw(T0, T1, 0);
        loadImm32(T1, 1);
        loadLocalAddr(T2, proc.unwindOffset);
        d_emitter.sw(T1, T2, 0);
        d_emitter.j(getLabel(proc.finallyPc));

        d_emitter.bind(skipLandingPad);
        d_emitter.sw(T2, T0, 4);
        d_emitter.sw(T0, T1, 0);
    }

    // Initialize local object variables (vtable pointers + template data)
    for (size_t i = 0; i < proc.locals.size(); i++) {
        const Vm::Template& tmpl = proc.locals[i].second;
        if (tmpl.type && tmpl.type->objectInit && !tmpl.mem.empty()) {
            quint32 localOff = proc.locals[i].first;
            quint32 tmplSize = tmpl.mem.size();
            // Emit template into .rodata
            quint32 curSize = d_elf.sectionSize(d_sections.rodata);
            quint32 pad = (4 - (curSize & 3)) & 3;
            if (pad > 0) {
                char zeros[4] = {0};
                d_elf.appendToSection(d_sections.rodata, zeros, pad);
            }
            quint32 tmplOff = d_elf.sectionSize(d_sections.rodata);
            d_elf.appendToSection(d_sections.rodata, tmpl.mem.data(), tmplSize);
            // T0 = local address
            loadLocalAddr(T0, localOff);
            // T1 = template source
            loadAddr(T1, d_rodataSymIdx, tmplOff);
            // Word-by-word copy
            quint32 aligned = (tmplSize + 3) & ~3;
            for (quint32 j = 0; j < aligned; j += 4) {
                d_emitter.lw(T4, T1, (qint32)j);
                d_emitter.sw(T4, T0, (qint32)j);
            }
            // Fix vtable pointers
            emitVtableFixups(T0, tmpl);
        }
    }

    int pc = 0;
    while (pc < (int)proc.ops.size()) {
        bindLabelIfNeeded(pc);

        if (pc == proc.finallyPc) {
            const quint32 chainSym = getOrCreateExceptionChainSymbol();
            loadLocalAddr(T0, proc.finallyRecordOffset);
            loadAddr(T1, chainSym);
            d_emitter.lw(T2, T0, 0);
            d_emitter.sw(T2, T1, 0);
        }

        int consumed = emitOp(proc, pc);
        if (consumed < 0)
            return false;
        pc += consumed;
    }

    bindLabelIfNeeded(pc);

    emitEpilogue();

    clearLabels();

    return true;
}

static void appendLE32f(QByteArray& frame, quint32 val) {
    char b[4];
    b[0] = val & 0xFF; b[1] = (val >> 8) & 0xFF;
    b[2] = (val >> 16) & 0xFF; b[3] = (val >> 24) & 0xFF;
    frame.append(b, 4);
}
static void patchLE32f(QByteArray& frame, int off, quint32 val) {
    frame[off]   = val & 0xFF;
    frame[off+1] = (val >> 8) & 0xFF;
    frame[off+2] = (val >> 16) & 0xFF;
    frame[off+3] = (val >> 24) & 0xFF;
}
static void appendULEB128f(QByteArray& frame, quint32 val) {
    do {
        quint8 byte = val & 0x7F;
        val >>= 7;
        if (val) byte |= 0x80;
        frame.append(static_cast<char>(byte));
    } while (val);
}
static void appendSLEB128f(QByteArray& frame, qint32 val) {
    bool more = true;
    while (more) {
        quint8 byte = val & 0x7F;
        val >>= 7;
        if ((val == 0 && !(byte & 0x40)) || (val == -1 && (byte & 0x40)))
            more = false;
        else
            byte |= 0x80;
        frame.append(static_cast<char>(byte));
    }
}

bool Renderer::generateMainObject(const QByteArrayList& moduleNames, const QString& outputPath, bool indirect, bool useRvAbi)
{
    using namespace Rv32;

    ElfWriter elf(ElfWriter::ArchRISCV);
    if (useRvAbi)
        elf.setElfFlags(0x0); // EF_RISCV_FLOAT_ABI_SOFT
    else
        elf.setElfFlags(0x4); // EF_RISCV_FLOAT_ABI_DOUBLE
    Rv32::Emitter em;

    ElfWriter::StandardSections sec = elf.createStandardSections();
    quint32 textSymIdx = elf.addSectionSymbol(sec.text);

    QList<quint32> initSymbols;
    for (int i = 0; i < moduleNames.size(); i++) {
        // TODO: consider inline entry points which need a calling convention not depending on a stack
        QByteArray symName = moduleNames[i] + "$begin$";
        quint32 symIdx = elf.addSymbol(symName, 0, 0, 0, STB_GLOBAL, STT_FUNC);
        initSymbols.append(symIdx);
    }

    Rv32::FixupTracker fix;
    quint32 micMainOff = 0; // offset of __mic$main within .text (indirect mode only)

    if (indirect) {
        quint32 micInitSym = elf.addSymbol("__mic$init", 0, 0, 0, STB_GLOBAL, STT_FUNC);

        // _start:
        em.li(Fp, 0);  // clear frame pointer
        em.lw(A0, Sp, 0); // A0 = argc
        em.addi(Sp, Sp, 4); // pop argc
        em.mv(A1, Sp);  // A1 = argv

        // call __mic$init
        quint32 callOff = em.currentPosition();
        em.auipc(Ra, 0);
        em.jalr(Ra, Ra, 0);
        fix.recordCall(callOff, micInitSym);

        em.ebreak(); // should never return

        micMainOff = em.currentPosition();

        // __mic$main:
        em.addi(Sp, Sp, -8);
        em.sw(Ra, Sp, 4);
        em.sw(Fp, Sp, 0);
        em.mv(Fp, Sp);

        for (int i = 0; i < initSymbols.size(); i++) {
            quint32 off = em.currentPosition();
            em.auipc(Ra, 0);
            em.jalr(Ra, Ra, 0);
            fix.recordCall(off, initSymbols[i]);
        }

        em.li(A0, 0); // return 0
        em.mv(Sp, Fp);
        em.lw(Fp, Sp, 0);
        em.lw(Ra, Sp, 4);
        em.addi(Sp, Sp, 8);
        em.jalr(Zero, Ra, 0); // ret

        elf.appendToSection(sec.text, em.machineCode());
        fix.generateRelocations(elf, sec.relText, sec.relData, sec.relRodata);

        elf.addSymbol("_start", sec.text, 0, micMainOff, STB_GLOBAL, STT_FUNC);
        elf.addSymbol("__mic$main", sec.text, micMainOff,
                       em.currentPosition() - micMainOff, STB_GLOBAL, STT_FUNC);
    } else {
        // _start:
        em.li(Fp, 0);

        for (int i = 0; i < initSymbols.size(); i++) {
            quint32 off = em.currentPosition();
            em.auipc(Ra, 0);
            em.jalr(Ra, Ra, 0);
            fix.recordCall(off, initSymbols[i]);
        }

#if 0
        // exit makes no sense for the ESP32-P4 target
        em.li(A0, 0);
        quint32 exitSym = elf.addSymbol("MIC$$exit", 0, 0, 0, STB_GLOBAL, STT_FUNC);
        quint32 exitOff = em.currentPosition();
        em.auipc(Ra, 0);
        em.jalr(Ra, Ra, 0);
        fix.recordCall(exitOff, exitSym);
#else
        // instead in case we really arrive here, just loop forever
        Rv32::Label haltLabel;
        em.bind(haltLabel);
        em.j(haltLabel);
        em.ebreak();  // should never come here
#endif

        elf.appendToSection(sec.text, em.machineCode());
        fix.generateRelocations(elf, sec.relText, sec.relData, sec.relRodata);

        elf.addSymbol("_start", sec.text, 0, em.currentPosition(), STB_GLOBAL, STT_FUNC);
    }

    // Emit .debug_frame with CIE + FDE for _start (and __mic$main if indirect).
    // The FDE for _start uses DW_CFA_undefined for the return address register
    // to tell the debugger this is the outermost frame — stop unwinding here.
    // Without this, debuggers show spurious "??" entries above the top frame.
    {
        static const quint8 DW_CFA_nop_  = 0x00;
        static const quint8 DW_CFA_undefined_ = 0x07;
        static const quint8 DW_CFA_def_cfa_ = 0x0C;
        static const quint8 DW_CFA_offset_ = 0x80;
        static const quint8 DW_CFA_advance_loc_ = 0x40;
        static const quint8 DW_CFA_def_cfa_offset_ = 0x0E;
        static const quint8 DW_CFA_def_cfa_register_ = 0x0D;
        const quint8 SP_REG = 2, FP_REG = 8, RA_REG = 1;
        // RISC-V DWARF: sp=x2, s0/fp=x8, ra=x1

        quint32 frameSec = elf.addSection(QByteArray(".debug_frame"), 1 /*SHT_PROGBITS*/, 0, 4);
        quint32 relFrameSec = elf.addSection(QByteArray(".rela.debug_frame"), 4 /*SHT_RELA*/, 0, 4);
        elf.configureRelSection(relFrameSec, frameSec);
        quint32 textSym = textSymIdx;

        QByteArray frame;

        // CIE
        int cieStart = frame.size();
        appendLE32f(frame, 0);             // length placeholder
        appendLE32f(frame, 0xFFFFFFFF);    // CIE id
        frame.append(char(4));      // version 4
        frame.append('\0');         // augmentation (empty)
        frame.append(char(4));      // address_size
        frame.append(char(0));      // segment_size
        appendULEB128f(frame, 2);          // code_alignment_factor (RV32 = 2-byte compressed or 4-byte)
        appendSLEB128f(frame, -4);         // data_alignment_factor
        appendULEB128f(frame, RA_REG);     // return_address_register = ra (x1)
        // Initial instructions: CFA = SP + 0
        frame.append(char(DW_CFA_def_cfa_));
        appendULEB128f(frame, SP_REG);
        appendULEB128f(frame, 0);
        while ((frame.size() - cieStart) % 4 != 0)
            frame.append(char(DW_CFA_nop_));
        patchLE32f(frame, cieStart, frame.size() - cieStart - 4);

        // FDE for _start: mark return address as undefined (outermost frame)
        int fdeStart = frame.size();
        appendLE32f(frame, 0);             // length placeholder
        appendLE32f(frame, cieStart);      // CIE pointer
        // initial_location (relocated to .text + 0)
        elf.addRelocation(relFrameSec, frame.size(), textSym, 1 /*R_RISCV_32*/);
        appendLE32f(frame, 0);             // _start offset (0)
        appendLE32f(frame, em.currentPosition()); // address range
        // li fp, 0 is a pseudo-instruction (lui+addi or just addi), typically 4 bytes
        // After clearing fp: mark ra as undefined — no caller
        frame.append(char(DW_CFA_advance_loc_ | 2)); // 2 * code_align(2) = 4 bytes
        frame.append(char(DW_CFA_undefined_));
        appendULEB128f(frame, RA_REG);
        while ((frame.size() - fdeStart) % 4 != 0)
            frame.append(char(DW_CFA_nop_));
        patchLE32f(frame, fdeStart, frame.size() - fdeStart - 4);

        if (indirect) {
            // FDE for __mic$main: addi sp,-8; sw ra,4(sp); sw fp,0(sp); mv fp,sp
            int fde2Start = frame.size();
            appendLE32f(frame, 0);             // length placeholder
            appendLE32f(frame, cieStart);      // CIE pointer
            elf.addRelocation(relFrameSec, frame.size(), textSym, 1 /*R_RISCV_32*/);
            appendLE32f(frame, micMainOff);    // __mic$main offset
            appendLE32f(frame, em.currentPosition() - micMainOff);
            // addi sp, sp, -8 (4 bytes): CFA = SP + 8
            frame.append(char(DW_CFA_advance_loc_ | 2)); // 2 * 2 = 4 bytes
            frame.append(char(DW_CFA_def_cfa_offset_));
            appendULEB128f(frame, 8);
            // sw ra, 4(sp) (4 bytes): ra saved at CFA-4
            frame.append(char(DW_CFA_advance_loc_ | 2));
            frame.append(char(DW_CFA_offset_ | RA_REG));
            appendULEB128f(frame, 1);          // ra at CFA - 1*4
            // sw fp, 0(sp) (4 bytes): fp saved at CFA-8
            frame.append(char(DW_CFA_advance_loc_ | 2));
            frame.append(char(DW_CFA_offset_ | FP_REG));
            appendULEB128f(frame, 2);          // fp at CFA - 2*4
            // mv fp, sp (4 bytes): CFA = FP + 8
            frame.append(char(DW_CFA_advance_loc_ | 2));
            frame.append(char(DW_CFA_def_cfa_register_));
            appendULEB128f(frame, FP_REG);
            while ((frame.size() - fde2Start) % 4 != 0)
                frame.append(char(DW_CFA_nop_));
            patchLE32f(frame, fde2Start, frame.size() - fde2Start - 4);
        }

        elf.appendToSection(frameSec, frame);
    }

    return elf.write(outputPath);
}
