//************************************************************************
// lazbbtlhelp32.pas - Tool help functions for Lazarus
// ported from Mumit Khan <khan@nanotech.wisc.edu> c++ code
// Some parts copyright Microsoft
// Static links only
// by bb - sdtp - december 2026
//************************************************************************

unit lazbbTlHelp32; 

{$mode objfpc}{$H+}

interface

uses windows;

const
  MAX_MODULE_NAME32   = 255; 
  HF32_DEFAULT        = 1;
  HF32_SHARED         = 2;
  LF32_FIXED          = $1;
  LF32_FREE           = $2;
  LF32_MOVEABLE       = $4;
  TH32CS_SNAPHEAPLIST = $1;
  TH32CS_SNAPPROCESS  = $2;
  TH32CS_SNAPTHREAD   = $4;
  TH32CS_SNAPMODULE   = $8;
  TH32CS_SNAPALL      = (TH32CS_SNAPHEAPLIST or TH32CS_SNAPPROCESS or 
                         TH32CS_SNAPTHREAD or TH32CS_SNAPMODULE);
  TH32CS_INHERIT      = $80000000;

type
  PHEAPLIST32 = ^HEAPLIST32;
  tagHEAPLIST32 = record
    dwSize: SIZE_T;
    th32ProcessID: DWORD;   // owning process
    th32HeapID: ULONG_PTR;  // heap (in owning process's context!)
    dwFlags: DWORD;
  end;
  HEAPLIST32 = tagHEAPLIST32;
  LPHEAPLIST32 = ^HEAPLIST32;
  THeapList32 = HEAPLIST32;  

  PHEAPENTRY32 = ^HEAPENTRY32;
  tagHEAPENTRY32 = record
    dwSize: SIZE_T;
    hHandle: HANDLE;       // Handle of this heap block
    dwAddress: ULONG_PTR;  // Linear address of start of block
    dwBlockSize: SIZE_T;   // Size of block in bytes
    dwFlags: DWORD;
    dwLockCount: DWORD;
    dwResvd: DWORD;
    th32ProcessID: DWORD;  // owning process
    th32HeapID: ULONG_PTR; // heap block is in
  end;
  HEAPENTRY32 = tagHEAPENTRY32;
  LPHEAPENTRY32 = ^HEAPENTRY32;
  THeapEntry32 = HEAPENTRY32;      

type
  PPROCESSENTRY32W = ^PROCESSENTRY32W;
  tagPROCESSENTRY32W = record
    dwSize: DWORD;
    cntUsage: DWORD;
    th32ProcessID: DWORD;          // this process
    th32DefaultHeapID: ULONG_PTR;
    th32ModuleID:DWORD;            // associated exe
    cntThreads: DWORD;
    th32ParentProcessID: DWORD;    // this process's parent process
    pcPriClassBase: LONG;          // Base priority of process's threads
    dwFlags: DWORD;
    szExeFile: array [0..MAX_PATH - 1] of WCHAR;   // Path
  end;
  PROCESSENTRY32W = tagPROCESSENTRY32W;
  LPPROCESSENTRY32W = ^PROCESSENTRY32W;
  TProcessEntry32W = PROCESSENTRY32W;        

{$IFDEF UNICODE}
  PROCESSENTRY32 = PROCESSENTRY32W;
  PPROCESSENTRY32 = PPROCESSENTRY32W;
  LPPROCESSENTRY32 = LPPROCESSENTRY32W;
  TProcessEntry32 = TProcessEntry32W;
{$ELSE}   
  PPROCESSENTRY32 = ^PROCESSENTRY32;
  tagPROCESSENTRY32 = record
    dwSize: DWORD;
    cntUsage: DWORD;
    th32ProcessID: DWORD;          // this process
    th32DefaultHeapID: ULONG_PTR;
    th32ModuleID: DWORD;           // associated exe
    cntThreads: DWORD;
    th32ParentProcessID: DWORD;    // this process's parent process
    pcPriClassBase: LONG;          // Base priority of process's threads
    dwFlags: DWORD;
    szExeFile: array [0..MAX_PATH - 1] of Char;    // Path
  end;
  PROCESSENTRY32 = tagPROCESSENTRY32;
  LPPROCESSENTRY32 = ^PROCESSENTRY32; 
  TProcessEntry32 = PROCESSENTRY32;
{$ENDIF UNICODE}      

  PTHREADENTRY32 = ^THREADENTRY32;
  tagTHREADENTRY32 = record
    dwSize: DWORD;
    cntUsage: DWORD;
    th32ThreadID: DWORD;       // this thread
    th32OwnerProcessID: DWORD; // Process this thread is associated with
    tpBasePri: LONG;
    tpDeltaPri: LONG;
    dwFlags: DWORD;
  end;
  THREADENTRY32 = tagTHREADENTRY32;
  LPTHREADENTRY32 = ^THREADENTRY32;
  TThreadEntry32 = THREADENTRY32;      
  
  PMODULEENTRY32W = ^MODULEENTRY32W;
  tagMODULEENTRY32W = record
    dwSize: DWORD;
    th32ModuleID: DWORD;       // This module
    th32ProcessID: DWORD;      // owning process
    GlblcntUsage: DWORD;       // Global usage count on the module
    ProccntUsage: DWORD;       // Module usage count in th32ProcessID's context
    modBaseAddr: LPBYTE;       // Base address of module in th32ProcessID's context
    modBaseSize: DWORD;        // Size in bytes of module starting at modBaseAddr
    hModule: HMODULE;          // The hModule of this module in th32ProcessID's context
    szModule: array [0..MAX_MODULE_NAME32] of WCHAR;
    szExePath: array [0..MAX_PATH - 1] of WCHAR;
  end;
  MODULEENTRY32W = tagMODULEENTRY32W;
  LPMODULEENTRY32W = ^MODULEENTRY32W;
  TModuleEntry32W = MODULEENTRY32W;          
  
{$IFDEF UNICODE}

  MODULEENTRY32 = MODULEENTRY32W;
  PMODULEENTRY32 = PMODULEENTRY32W;
  LPMODULEENTRY32 = LPMODULEENTRY32W;
  TModuleEntry32 = TModuleEntry32W;

{$ELSE}
  PMODULEENTRY32 = ^MODULEENTRY32;
  tagMODULEENTRY32 = record
    dwSize: DWORD;
    th32ModuleID: DWORD;       // This module
    th32ProcessID: DWORD;      // owning process
    GlblcntUsage: DWORD;       // Global usage count on the module
    ProccntUsage: DWORD;       // Module usage count in th32ProcessID's context
    modBaseAddr: LPBYTE;       // Base address of module in th32ProcessID's context
    modBaseSize: DWORD;        // Size in bytes of module starting at modBaseAddr
    hModule: HMODULE;          // The hModule of this module in th32ProcessID's context
    szModule: array [0..MAX_MODULE_NAME32] of Char;
    szExePath: array [0..MAX_PATH - 1] of Char;
  end;
  MODULEENTRY32 = tagMODULEENTRY32;
  LPMODULEENTRY32 = ^MODULEENTRY32;
  TModuleEntry32 = MODULEENTRY32;

{$ENDIF UNICODE}          


function Heap32First(var lphe: HEAPENTRY32; th32ProcessID: DWORD; th32HeapID: ULONG_PTR): BOOL; stdcall;
function Heap32ListFirst(hSnapshot: HANDLE; var lphl: HEAPLIST32): BOOL; stdcall;
function Heap32ListNext(hSnapshot: HANDLE; var lphl: HEAPLIST32): BOOL; stdcall;
function Heap32Next(var lphe: HEAPENTRY32): BOOL; stdcall;
function Module32First(hSnapshot: HANDLE; var lpme: MODULEENTRY32): BOOL; stdcall; //always ANSI!
function Module32FirstW(hSnapshot: HANDLE; var lpme: MODULEENTRY32W): BOOL; stdcall;
function Module32Next(hSnapshot: HANDLE; var lpme: MODULEENTRY32): BOOL; stdcall; //always ANSI!
function Module32NextW(hSnapshot: HANDLE; var lpme: MODULEENTRY32W): BOOL; stdcall;
function Process32First(hSnapshot: HANDLE; var lppe: PROCESSENTRY32): BOOL; stdcall;//always ANSI!
function Process32FirstW(hSnapshot: HANDLE; var lppe: PROCESSENTRY32W): BOOL; stdcall;
function Process32Next(hSnapshot: HANDLE; var lppe: PROCESSENTRY32): BOOL; stdcall; //always ANSI!
function Process32NextW(hSnapshot: HANDLE; var lppe: PROCESSENTRY32W): BOOL; stdcall;
function Thread32First(hSnapshot: HANDLE; var lpte: THREADENTRY32): BOOL; stdcall;
function Thread32Next(hSnapshot: HANDLE; var lpte: THREADENTRY32): BOOL; stdcall;
function Toolhelp32ReadProcessMemory(th32ProcessID: DWORD; lpBaseAddress: LPCVOID;
         lpBuffer: LPVOID; cbRead: DWORD; lpNumberOfBytesRead: LPDWORD): BOOL; stdcall;
function CreateToolhelp32Snapshot(dwFlags, th32ProcessID: DWORD): HANDLE; stdcall;

implementation

const
  kernel32 = 'kernel32.dll';

function Heap32First(var lphe: HEAPENTRY32; th32ProcessID: DWORD; th32HeapID: ULONG_PTR): BOOL; stdcall;
         external kernel32 name 'Heap32First';
function Heap32ListFirst(hSnapshot: HANDLE; var lphl: HEAPLIST32): BOOL; stdcall;
         external kernel32 name 'Heap32ListFirst';
function Heap32ListNext(hSnapshot: HANDLE; var lphl: HEAPLIST32): BOOL; stdcall;
         external kernel32 name 'Heap32ListNext';
function Heap32Next(var lphe: HEAPENTRY32): BOOL; stdcall;
         external kernel32 name 'Heap32Next';
function Module32First(hSnapshot: HANDLE; var lpme: MODULEENTRY32): BOOL; stdcall;
           external kernel32 name 'Module32First'; //ANSI
function Module32FirstW(hSnapshot: HANDLE; var lpme: MODULEENTRY32W): BOOL; stdcall;
           external kernel32 name 'Module32FirstW';
function Process32Next(hSnapshot: HANDLE; var lppe: PROCESSENTRY32): BOOL; stdcall;
           external kernel32 name 'Process32Next';  //ANSI
function Module32NextW(hSnapshot: HANDLE; var lpme: MODULEENTRY32W): BOOL; stdcall;
           external kernel32 name 'Module32NextW';
function Process32First(hSnapshot: HANDLE; var lppe: PROCESSENTRY32): BOOL; stdcall;
           external kernel32 name 'Process32First'; //ANSI
function Process32FirstW(hSnapshot: HANDLE; var lppe: PROCESSENTRY32W): BOOL; stdcall;
           external kernel32 name 'Process32FirstW';
function Module32Next(hSnapshot: HANDLE; var lpme: MODULEENTRY32): BOOL; stdcall;
           external kernel32 name 'Module32Next'; //ANSI
function Process32NextW(hSnapshot: HANDLE; var lppe: PROCESSENTRY32W): BOOL; stdcall;
           external kernel32 name 'Process32NextW';
function Thread32First(hSnapshot: HANDLE; var lpte: THREADENTRY32): BOOL; stdcall;
           external kernel32 name 'Thread32First';
function Thread32Next(hSnapshot: HANDLE; var lpte: THREADENTRY32): BOOL; stdcall;
           external kernel32 name 'Thread32Next';
function Toolhelp32ReadProcessMemory(th32ProcessID: DWORD; lpBaseAddress: LPCVOID;
  lpBuffer: LPVOID; cbRead: DWORD; lpNumberOfBytesRead: LPDWORD): BOOL; stdcall;
           external kernel32 name 'Toolhelp32ReadProcessMemory';
function CreateToolhelp32Snapshot(dwFlags, th32ProcessID: DWORD): HANDLE; stdcall;
         external kernel32 name 'CreateToolhelp32Snapshot';

end.
