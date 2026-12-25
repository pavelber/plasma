# Microsoft Developer Studio Generated NMAKE File, Format Version 4.00
# ** DO NOT EDIT **

# TARGTYPE "Win32 (x86) Console Application" 0x0103

!IF "$(CFG)" == ""
CFG=Code4 - Win32 Debug
!MESSAGE No configuration specified.  Defaulting to Code4 - Win32 Debug.
!ENDIF 

!IF "$(CFG)" != "Code4 - Win32 Release" && "$(CFG)" != "Code4 - Win32 Debug"
!MESSAGE Invalid configuration "$(CFG)" specified.
!MESSAGE You can specify a configuration when running NMAKE on this makefile
!MESSAGE by defining the macro CFG on the command line.  For example:
!MESSAGE 
!MESSAGE NMAKE /f "Code4.mak" CFG="Code4 - Win32 Debug"
!MESSAGE 
!MESSAGE Possible choices for configuration are:
!MESSAGE 
!MESSAGE "Code4 - Win32 Release" (based on "Win32 (x86) Console Application")
!MESSAGE "Code4 - Win32 Debug" (based on "Win32 (x86) Console Application")
!MESSAGE 
!ERROR An invalid configuration is specified.
!ENDIF 

!IF "$(OS)" == "Windows_NT"
NULL=
!ELSE 
NULL=nul
!ENDIF 
################################################################################
# Begin Project
F90=fl32.exe
RSC=rc.exe

!IF  "$(CFG)" == "Code4 - Win32 Release"

# PROP BASE Use_MFC 0
# PROP BASE Use_Debug_Libraries 0
# PROP Use_MFC 0
# PROP Use_Debug_Libraries 0
OUTDIR=.
INTDIR=.

ALL : "$(OUTDIR)\Code4.exe"

CLEAN : 
	-@erase ".\Code4.exe"
	-@erase ".\Code4.obj"
	-@erase ".\mo1co4.obj"

# ADD BASE F90 /Ox /c /nologo
# ADD F90 /Ox /G5 /c /nologo
F90_PROJ=/Ox /G5 /c /nologo 
# ADD BASE RSC /l 0x409 /d "NDEBUG"
# ADD RSC /l 0x409 /d "NDEBUG"
BSC32=bscmake.exe
# ADD BASE BSC32 /nologo
# ADD BSC32 /nologo
BSC32_FLAGS=/nologo /o"$(OUTDIR)/Code4.bsc" 
BSC32_SBRS=
LINK32=link.exe
# ADD BASE LINK32 kernel32.lib /nologo /subsystem:console /machine:I386
# ADD LINK32 kernel32.lib naglib.lib /subsystem:console /pdb:none /machine:I386
# SUBTRACT LINK32 /nologo /debug
LINK32_FLAGS=kernel32.lib naglib.lib /subsystem:console /pdb:none /machine:I386\
 /out:"$(OUTDIR)/Code4.exe" 
LINK32_OBJS= \
	"$(INTDIR)/Code4.obj" \
	"$(INTDIR)/mo1co4.obj"

"$(OUTDIR)\Code4.exe" : "$(OUTDIR)" $(DEF_FILE) $(LINK32_OBJS)
    $(LINK32) @<<
  $(LINK32_FLAGS) $(LINK32_OBJS)
<<

!ELSEIF  "$(CFG)" == "Code4 - Win32 Debug"

# PROP BASE Use_MFC 0
# PROP BASE Use_Debug_Libraries 1
# PROP Use_MFC 0
# PROP Use_Debug_Libraries 1
OUTDIR=.
INTDIR=.

ALL : "$(OUTDIR)\Code4.exe"

CLEAN : 
	-@erase ".\Code4.exe"
	-@erase ".\Code4.obj"
	-@erase ".\mo1co4.obj"

# ADD BASE F90 /Zi /c /nologo
# ADD F90 /Ox /G5 /Zi /c /nologo
F90_PROJ=/Ox /G5 /Zi /c /nologo /Fd"Code4.pdb" 
# ADD BASE RSC /l 0x409 /d "_DEBUG"
# ADD RSC /l 0x409 /d "_DEBUG"
BSC32=bscmake.exe
# ADD BASE BSC32 /nologo
# ADD BSC32 /nologo
BSC32_FLAGS=/nologo /o"$(OUTDIR)/Code4.bsc" 
BSC32_SBRS=
LINK32=link.exe
# ADD BASE LINK32 kernel32.lib /nologo /subsystem:console /debug /machine:I386
# ADD LINK32 kernel32.lib naglib.lib /subsystem:console /pdb:none /machine:I386
# SUBTRACT LINK32 /nologo /debug
LINK32_FLAGS=kernel32.lib naglib.lib /subsystem:console /pdb:none /machine:I386\
 /out:"$(OUTDIR)/Code4.exe" 
LINK32_OBJS= \
	"$(INTDIR)/Code4.obj" \
	"$(INTDIR)/mo1co4.obj"

"$(OUTDIR)\Code4.exe" : "$(OUTDIR)" $(DEF_FILE) $(LINK32_OBJS)
    $(LINK32) @<<
  $(LINK32_FLAGS) $(LINK32_OBJS)
<<

!ENDIF 

.for.obj:
   $(F90) $(F90_PROJ) $<  

.f.obj:
   $(F90) $(F90_PROJ) $<  

.f90.obj:
   $(F90) $(F90_PROJ) $<  

################################################################################
# Begin Target

# Name "Code4 - Win32 Release"
# Name "Code4 - Win32 Debug"

!IF  "$(CFG)" == "Code4 - Win32 Release"

!ELSEIF  "$(CFG)" == "Code4 - Win32 Debug"

!ENDIF 

################################################################################
# Begin Source File

SOURCE=.\Code4.for
DEP_F90_CODE4=\
	".\mo1co4.mod"\
	

"$(INTDIR)\Code4.obj" : $(SOURCE) $(DEP_F90_CODE4) "$(INTDIR)"


# End Source File
################################################################################
# Begin Source File

SOURCE=.\mo1co4.for

!IF  "$(CFG)" == "Code4 - Win32 Release"

F90_MODOUT=\
	"mo1co4"


"$(INTDIR)\mo1co4.obj" : $(SOURCE) "$(INTDIR)"
   $(F90) $(F90_PROJ) $(SOURCE)


!ELSEIF  "$(CFG)" == "Code4 - Win32 Debug"

F90_MODOUT=\
	"mo1co4"


"$(INTDIR)\mo1co4.obj" : $(SOURCE) "$(INTDIR)"
   $(F90) $(F90_PROJ) $(SOURCE)


!ENDIF 

# End Source File
# End Target
# End Project
################################################################################
