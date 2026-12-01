--
-- pcfunc.e (Phix compatible 0.7.0)
--
--  Phix implementations of define_c_func, define_c_proc, define_c_var,
--                          open_dll, call_back, c_func, and c_proc.
--
--  WARNING: Fragile code ahead! Mistakes in this code may completely
--           spanner diagnostics and tracing. You have been warned.
--           (If p -test, p edix, p test\terror, and p test\trace
--            all seem fine, then you can breathe easy once again.)
--
--without debug
--/*
    ?9/0    This file is wholly incompatible with RDS Eu/OpenEuphoria.
--*/
--
--  In Phix, you need not "include dll.e" before using define_c_func, 
--  etc, nor do you actually need to "include pcfunc.e"; the compiler
--  is smart enough to find and load this file for you automagically.
--
--  Moved from dll.e for the benefit of pmach.e
--
--  In Phix and RDS Eu you can (if you want) still code eg:
--      include dll.e as dll
--      i1 = dll:define_c_func(a,s1,s2,i2)
--  (obviously you need an explicit include if you want a namespace)
--    (and "include dll.e" is recommended over "include pcfunc.e")
--
--  a) The Phix version of dll.e contains the line
--      "--/**/ include pcfunc.e	-- (Phix compatible)"
--      Obviously, RDS Eu ignores that line/treats it as a comment,
--      whereas Phix includes this file. Also, unlike RDS Eu, in
--      Phix namespaces apply equally to sub-includes.
--
--  b) RDS Eu will of course run the versions of the routines in
--      dll.e (inside "--/*" "--*/" pairs), whereas Phix will of 
--      course execute the ones below.
--
--  c) In Phix, calls to machine_func(M_DEFINE_C) are not supposed to
--      occur, however if an application includes an old version (say 
--      RDS Eu 2.4) of dll.e, then pmach.e maps it here. Now, if we
--      left this in dll.e, and pmach.e (naively) mapped M_DEFINE_C
--      to dll:define_c_func(), it would result in an infinite loop. 
--      Hence I moved them, but kept it as compatible as possible.
--
--  d) The fixed constants from dll.e have been "moved" to psym.e, to
--      allow them to be used before dll.e has been "auto-included".
--
--
-- NOTE:
-- =====
--  This has been carefully engineered to match RDS Eu, whether that 
--  is for the best or not. For example:
--
--          function f(atom a)
--              ?a
--              return 1
--          end function
--          constant cb_f = call_back(routine_id("f")),
--                   cp_f = define_c_proc({},cb_f,{C_INT})
--          c_proc(cp_f,{-1})
--
--  Displays 4294967295 (=#FFFFFFFF), not -1. Commented out code 
--   exists below to change this behaviour, if needed.              [DEV did I change that?][11/9/16 YES!! - DEV/DOC!]
--  See also test/t42cback.exw for further notes.
--
--
-- WARNING: [DEV add this to the docs]
-- =======
--  Phix allows eg c_func(WriteConsole,{stdout,"hello\n",6,pBytes,0}) 
--  whereas in RDS/OpenEu you must allocate_string/free. However, a  
--  few C functions modify such strings/data directly, eg
--              c_func(ReadFile,{handle,strbuf,...})
--  and in that case */THE REFCOUNT OF STRBUF IS COMPLETELY IGNORED/*.
--
--  Obviously (legacy) code which performs allocate/c_func/peek/free 
--  does exactly what you might expect, but in eg:
--
--      sequence table, a, strbuf
--          table = {0}
--          a = repeat(' ',8192)
--          table[1] = a
--          ...
--          strbuf = table[1]
--          c_func(ReadFile,{handle,strbuf,...})
--
--  then strbuf, a, and table[1] are */ALL/* modified in the one hit.
--    (pfileio.e does that sort of thing quite deliberately, btw)
--
--  There is, in fact, no (sensible) way to change this behaviour, 
--  aside from forcing the use of allocate/free.
--
--DEV I have now dropped support for this (legacy code would have been using allocate_string anyway):
--  Also, wherever you can pass a string you can pass a dword-sequence
--  equivalent ("fred" vs {'f','r','e','d'}). Should you pass such a
--  buffer to ReadFile, then (see argstring below) c_func will quietly 
--  convert it to an 8-bit string, then (let the C code) modify that, 
--  before just completely discarding the modified 8-bit version.
--
--  Naturally this is all a warning for "new style" code and even then 
--  only for a very select few external C functions; to avoid any such
--  effects simply allocate and peek/free after the call, in the same 
--  way that legacy code would/had to.
--

--!/**/without debug
--!/**/with debug

include builtins\VM\pHeap.e     -- :%pStoreFlt etc
include builtins\VM\pStack.e    -- :%opFrame etc
--include builtins\VM\pDiagN.e  -- e02atdb0 (DEV/now in pUnassigned)
--include builtins\VM\pprntfN.e
--include builtins\VM\pUnassigned.e -- :%pRTErn (DEV/togo)
include builtins\VM\pUnassigned.e   -- opCallOnceYeNot etc
--include builtins\VM\pcallfunc.e


--#ilASM{ jmp !opCallOnceYeNot }

local bool bUse_libffi = false
object ffi_path = NULL

global function use_libffi(integer flag, string fullpath="")
    -- flag may be true/false to set it, or -1 to just query
    bool prev = bUse_libffi
    ffi_path = fullpath
    if flag!=-1 then -- query only
        assert(flag=true or flag=false)
        bUse_libffi = flag
    end if
    return prev
end function

local constant e16cbchop    = 16,   -- call_backs cannot have optional parameters
               e72iri       = 72,   -- invalid routine_id
               e73atodmbs   = 73,   -- argument to open_dll must be string
               e74dcfpe     = 74,   -- define_c_func/proc parameter error
               e75cbrpmaba  = 75,   -- call back routine parameters must all be atoms
--             e81ipicfp    = 81,   -- insufficient parameters in call_func/proc()
               e84cbpmbropr = 84,   -- call_back parameter must be routine_id or {'+',routine_id}
               e88atcfpmbas = 88,   -- arguments to c_func/proc must be atoms or strings
--             e89tmpicfp   = 89,   -- too many parameters in call_func/proc()
               e116rrnp     = 116,  -- routine requires %d parameters, not %d
               e117rdnrav   = 117,  -- routine does not return a value
               e118rrav     = 118,  -- routine returns a value
--5/10/21 (safe_mode)
               e124npism    = 124   -- not permitted in safe_mode

local procedure fatalN(integer level, integer errcode, integer ep1=0, integer ep2=0)
-- level is the number of frames to pop to obtain an era (must be >=2).
-- we report errors on (eg) the c_func call, not in c_func below, so
-- obviously c_func itself calls fatalN(2..), whereas if c_func calls
-- toString, that must then call fatalN(3..), and when open_dll calls
-- OpenOneDLL, which calls toString which finally calls this, it must 
-- do so with call fatalN(4..). There are no fatalN(1..) calls since
-- this is local and that would report an error in pcfunc.e itself,
-- which is the very thing the level parameter is supposed to avoid!
    #ilASM{
        [32]
            mov ecx,[level]
            mov eax,[errcode]
            mov edi,[ep1]
            mov esi,[ep2]
          @@:
            mov edx,[ebp+28]    -- era
            mov ebp,[ebp+20]    -- (nb no local vars after this!)
            sub ecx,1
            jg @b
            sub edx,1
            jmp :!iDiag         -- fatal error (see pdiagN.e)
            int3
        [64]
            mov rcx,[level]
            mov rax,[errcode]
            mov rdi,[ep1]
            mov rsi,[ep2]
          @@:
            mov rdx,[rbp+56]    -- era
            mov rbp,[rbp+40]    -- (nb no local vars after this!)
            sub rcx,1
            jg @b
            sub rdx,1
            jmp :!iDiag         -- fatal error (see pdiagN.e)
            int3
        []
          }
    ?9/0
end procedure

local function toString(sequence name, integer errcode, integer level)
    -- Explicitly convert a dword-sequence to an 8-bit string
    -- errcode is one of the constants defined above (e73..e88)
    string res = ""
    for ch in name do
        if not integer(ch) then fatalN(level,errcode) end if
        res &= and_bits(ch,#FF)
    end for
    return res
end function

--5/10/21 (safe_mode)
local integer libaninit = 0
local sequence libaddrs, libnames, libsafe

local function OpenOneDLL(sequence filename)
    atom res
    if not string(filename) then
        --DEV add to test/terror: open_dll({'u','s','e','r',"32.dll"}) -- e73atodmbs
        filename = toString(filename,e73atodmbs,4)
    end if
    #ilASM{
        [PE32]
            mov eax,[filename]
            push ebx    --(=0) (for fild qword)
            shl eax,2
            push eax                            -- lpLibFileName
            call "kernel32.dll","LoadLibraryA"
            push eax
            lea edi,[res]
            fild qword[esp]
            add esp,8
            call :%pStoreFlt                    -- ([edi]:=ST0)
        [ELF32]
            mov eax,[filename]
            push 0x00101        -- flags (RTLD_GLOBAL|RTLD_LAZY)
            shl eax,2           -- ref->raw
            push eax            -- library name
            call "libdl.so.2", "dlopen"
            add esp,8
            lea edi,[res]
            call :%pStoreMint   -- [e/rdi]:=e/rax, as float if rqd
        [64]
            mov rcx,rsp -- put 2 copies of rsp onto the stack...
            push rsp
            push rcx
            or rsp,8    -- [rsp] is now 1st or 2nd copy:
                        -- if on entry rsp was xxx8: both copies remain on the stack
                        -- if on entry rsp was xxx0: or rsp,8 effectively pops one of them (+8)
                        -- obviously rsp is now xxx8, whatever alignment we started with
        [PE64]
            mov rcx,[filename]
            sub rsp,8*5         -- minimum 4 param shadow space, and align
            shl rcx,2                           -- lpLibFileName
            call "kernel32.dll","LoadLibraryA"
        [ELF64]
            mov rdi,[filename]
            sub rsp,8*5         -- minimum 4 param shadow space, and align
            mov rsi,0x00101     -- flags (RTLD_GLOBAL|RTLD_LAZY)
            shl rdi,2           -- ref->raw (library name)
            call "libdl.so.2", "dlopen"
        [64]
            lea rdi,[res]
--          add rsp,8*5
--          pop rsp
            mov rsp,[rsp+8*5]   -- equivalent to the add/pop
            call :%pStoreMint   -- [e/rdi]:=e/rax, as float if rqd
        []
          }
--5/10/21 (safe_mode)
    integer safe
    #ilASM{
        [32]
            lea edi,[safe]
        [64]
            lea rdi,[safe]
        []
        call :%pGetSafe
          }
    if not safe then
        safe = find(filename,{"VCRUNTIME140.DLL"})!=0
--if not safe and not find(filename,{"kernel32","kernel32.dll"}) then
--?{"filename (pcfunc.e line 275)",filename}
--end if
        if libaninit=0 then
            libaninit = 1
            libaddrs = {res}
            libnames = {filename}
            libsafe = {safe}
        elsif not find(res,libaddrs) then
            libaddrs = append(libaddrs,res)
            libnames = append(libnames,filename)
            libsafe = append(libsafe,safe)
        end if
    end if
    return res
end function

global function open_dll(sequence filename, integer bCrash=true)
--?"open_dll"
    -- 1.0.2: now crashes by default, unless filename is "" (which is Linux-only)
    -- (also no longer supports open_dll({'u','s','e','r','3','2','.','d','l','l'}).
    atom res = 0
--  if length(filename)>0 and atom(filename[1]) then
    if string(filename) then
        res = OpenOneDLL(filename)
    else
        -- A list of filenames: try each one in turn
        for idx=1 to length(filename) do
--          sequence fi = filename[idx]
            string fi = filename[idx]
            res = OpenOneDLL(fi)
            if res!=0 then exit end if
        end for
    end if
    if res=0 and bCrash and filename!="" then
        crash("cannot open dll:"&filename,nFrames:=2)
    end if
    return res
end function

global function get_proc_address(atom lib, string name)
--
-- Low-level wrapper of kernel32/GetProcAddress and libdl/dlsym.
-- used by define_c_func/define_c_proc/define_c_var and for
-- runtime interpretation of inline assembly
-- Applications would not normally use this directly.
--
    atom addr
    #ilASM{
        [32]
            mov eax,[lib]
            call :%pLoadMint -- (eax:=(int32)eax [edx:=hi-dword])
            mov edx,[name]
            shl edx,2
        [PE32]
            push edx                            -- lpProcName
            push eax                            -- hModule
            call "kernel32.dll","GetProcAddress"
        [ELF32]
            push edx                            -- symbol
            push eax                            -- handle
            call "libdl.so.2", "dlsym"
            add esp,8
        [32]
--          push ebx    --(=0, for fild qword)
--          push eax
--          lea edi,[addr]
--          fild qword[esp]
--          add esp,8
--          call :%pStoreFlt                    -- ([edi]:=ST0)
--DEV tryme:
            lea edi,[addr]
            call :%pStoreMint
--14/12/20:
--/*
        [PE64]
            mov rcx,rsp -- put 2 copies of rsp onto the stack...
            push rsp
            push rcx
            or rsp,8    -- [rsp] is now 1st or 2nd copy:
                        -- if on entry rsp was xxx8: both copies remain on the stack
                        -- if on entry rsp was xxx0: or rsp,8 effectively pops one of them (+8)
                        -- obviously rsp is now xxx8, whatever alignment we started with

            mov rax,[lib]
--          mov r15,h4
            sub rsp,8*5                         -- minimum 4 param shadow space, and align
            mov rdx,[name]
            call :%pLoadMint -- (rax:=(int64)rax; rdx preserved)
            shl rdx,2                           -- lpProcName
            mov rcx,rax                         -- hModule
            call "kernel32.dll","GetProcAddress"
            lea rdi,[addr]
--          add rsp,8*5
--          pop rsp
            mov rsp,[rsp+8*5]   -- equivalent to the add/pop
            call :%pStoreMint
        [ELF64]
            mov rax,[lib]
            mov rsi,[name]
            call :%pLoadMint -- (rax:=(int64)rax)
            shl rsi,2                           -- symbol
            mov rdi,rax                         -- handle
            call "libdl.so.2", "dlsym"
            lea rdi,[addr]
            call :%pStoreMint
--*/
        [64]
            mov rcx,rsp -- put 2 copies of rsp onto the stack...
            push rsp
            push rcx
            or rsp,8    -- [rsp] is now 1st or 2nd copy:
                        -- if on entry rsp was xxx8: both copies remain on the stack
                        -- if on entry rsp was xxx0: or rsp,8 effectively pops one of them (+8)
                        -- obviously rsp is now xxx8, whatever alignment we started with

            mov rax,[lib]
--          mov r15,h4
            sub rsp,8*5                         -- minimum 4 param shadow space, and align
        [PE64]
            mov rdx,[name]
            call :%pLoadMint -- (rax:=(int64)rax; rdx preserved)
            shl rdx,2                           -- lpProcName
            mov rcx,rax                         -- hModule
            call "kernel32.dll","GetProcAddress"
        [ELF64]
            mov rsi,[name]
            call :%pLoadMint -- (rax:=(int64)rax)
            shl rsi,2                           -- symbol
            mov rdi,rax                         -- handle
            call "libdl.so.2", "dlsym"
        [64]
            lea rdi,[addr]
--          add rsp,8*5
--          pop rsp
            mov rsp,[rsp+8*5]   -- equivalent to the add/pop
            call :%pStoreMint
        []
          }
--/* 23/7/26 moved below.
--5/10/21 (safe_mode)
    integer safe
    #ilASM{
        [32]
            lea edi,[safe]
        [64]
            lea rdi,[safe]
        []
        call :%pGetSafe
          }
    if not safe and libaninit then
        safe = find(lib,libaddrs)
        if safe then safe = libsafe[safe] end if
    end if
lib += length(name) -- avoids xType=0 messages on lib [DEV, linux only]
    return {addr,safe}
--*/
    return addr
end function

local function get_safe(atom lib)
    integer safe
    #ilASM{
        [32]
            lea edi,[safe]
        [64]
            lea rdi,[safe]
        []
        call :%pGetSafe
          }
    if not safe and libaninit then
        safe = find(lib,libaddrs)
        if safe then safe = libsafe[safe] end if
    end if
    return safe
end function

local constant W = platform()=WINDOWS, 
              MW = machine_word(), 
             M32 = machine_bits()==32,
             M64 = machine_bits()==64

local bool m_init = false
local sequence m_type, m_types, c_size, m_funcs

local procedure init_m()
--             1         2          3   4        5  6  7   8
    m_type = {"sint8",  "sint16",   0, "sint32", 0, 0, 0, "sint64",  -- signed ints
              "uint8",  "uint16",   0, "uint32", 0, 0, 0, "uint64",  -- unsigned ints
              "pointer","pointer",  0, "float",  0, 0, 0, "double", -- string/IEE754
              "void"}
    m_types = {C_BYTE,   C_SHORT,   0,  C_INT,   0, 0, 0,  C_INT64,
               C_UCHAR,  C_USHORT,  0,  C_UINT,  0, 0, 0,  C_QWORD,
               C_STRING, C_WSTRING, 0,  C_FLOAT, 0, 0, 0,  C_DOUBLE,
               C_VOID}
    c_size = { 1,        2,         0,  4,       0, 0, 0,  8,
               1,        2,         0,  4,       0, 0, 0,  8,
               MW,       MW,        0,  4,       0, 0, 0,  8,
               0}
    m_funcs = { 0 } -- skip -1, which indicates an error (used with -ve indices)
    m_init = true
end procedure

local type c_type(integer ct)
    if not m_init then init_m() end if
    if ct>=C_BYTE then
        if ct>C_DOUBLE
        or and_bits(ct,#0300000F)!=ct
        -- (will already have failed if not leading #01|2|3)
        or count_bits(ct&&#0F)!=1 then -- (trailing 1|2|4|8)
            return false
        end if
        ct = (floor(ct/#1000000)-1)*8+and_bits(ct,#0F) -- 1..24
        if c_size[ct]=0 then ?9/0 end if -- (Shd be impossible, aka
        -- do NOT replace with return false that never happens, pls)
    end if
    bool ok = ct>=1 and ct<=length(m_type) -- (aka integer cdx)
    return ct*ok -- (0|false or valid index to m_type[], etc.)
end type

global function sizeof(integer ct) -- (ct is a c_type or already udx)
    if not m_init then init_m() end if
    integer udx = c_type(ct),
            res = c_size[udx]
    assert(res!=0)
    return res
end function

procedure check(object o, integer level)
-- (if any more types are added here, ensure c_func copes with the new return type,
--  also see that routine for some possible future types we might one day need.)
--/* not thread safe??
    if not find(o, {C_CHAR,C_UCHAR,
                    C_SHORT,C_USHORT,
                    C_INT,C_UINT,
                -- (C_LONG    = C_INT,
                --  C_ULONG   = C_UINT,
                --  C_PTR = C_ULONG,)
--                  C_FLOAT,C_DOUBLE,
                    C_FLOAT,C_DOUBLE}) then
--                  E_INTEGER,E_ATOM,
--                  E_SEQUENCE,E_OBJECT}) then
--*/
--DEV/SUG we could say {floor(o/#1000000),remainder(0,#1000000)} must {1|2,1|2|4|8} or {3,4|8} [?..]
    if  o!=C_CHAR
    and o!=C_UCHAR
    and o!=C_SHORT
    and o!=C_USHORT
    and o!=C_INT
    and o!=C_UINT
    and o!=C_FLOAT
    and o!=C_DOUBLE then
--DEV
--if o!=#2000008 then
if o!=#1000008
and o!=#2000008 then
        fatalN(level,e74dcfpe)
end if
    end if
end procedure

--  table = append(table,{name,addr,args,return_type,convention})
constant T_name         = 1,  -- (kept for ref/debugging purposes only)
         T_address      = 2,
         T_args         = 3,
         T_return_type  = 4,
         T_convention   = 5,
         T_safe         = 6

--DEV (posted as a challenge)
--if T_name!=1 then ?9/0 end if -- suppress warning (no code is generated)
--if T_name then end if -- same problem

constant STDCALL = 1,
         CDECL   = 2 -- T_convention values

--DEV not thread safe! (critical section should be fine). Also, a cleanup (or delete) routine might be nice...
sequence table      -- all defined c_func/procs {{name,addr,args,return_type,convention}}

sequence previd,    -- table of all previous call_backs created (id)
         prevcb     -- result for each "" (the memory address)

integer tinit
        tinit = 0

integer tcs         -- (added 25/11/16)
--DEV...
integer tmax = 0    -- length(table), but thread-safe.
--(integer fdmax = 0    -- length(fdtbl), but thread-safe.)

--procedure resett()
--  table = {}
--  previd = {}
--  prevcb = {}
--end procedure

procedure c_cleanup()
    enter_cs(tcs)
    if tinit then
        for i=1 to length(prevcb) do
            free(prevcb[i])
        end for
--      resett()
        tinit = 0
    end if
    leave_cs(tcs)
end procedure

procedure Tinit()
--  resett()
    -- Note: this /should/ be thread safe, because pThread.e calls it!
    tinit = 1
    tcs = init_cs()
--  table = {}
    table = repeat(0,0)
    tmax = 0
--  previd = {}
    previd = repeat(0,0)
--  prevcb = {}
    prevcb = repeat(0,0)
--DEV tryme (and get rid of :%SetCCleanup) [erm, will not work because not "final"...]
--  table = delete_routine(table,routine_id("c_cleanup"))
--!/*
    --
    -- We need to invoke c_cleanup() in the MCHK branch of p.exw, 
    --  when interpreting [not compiling] and it is about to call
    --  check_heap(), to prevent the above three tables from being 
    --  reported as memory leaks. MCHK is 0 in all shipped verions.
    --
    #ilASM{
        jmp :setcleanup
        --
        -- These nops are here because we are storing ::CCleanup/4,
        -- so a "shr 2; call" may land up to 3 bytes early(!!)
        --  (and no, an align feature is not in the plan)
        --
        nop
        nop
        nop
    ::CCleanup
      [32]
        mov edx,routine_id(c_cleanup)       -- mov edx,imm32 (sets K_ridt)
        mov ecx,$_Ltot                      -- mov ecx,imm32 (=symtab[c_cleanup][S_Ltot])
        call :%opFrame
--EXCEPT
--X     mov dword[ebp+16],:cleanupret       -- return address
        mov dword[ebp+28],:cleanupret       -- return address
        jmp $_il                            -- jmp code:c_cleanup
      [64]
        mov rdx,routine_id(c_cleanup)       -- mov rdx,imm32 (sets K_ridt)
        mov rcx,$_Ltot                      -- mov rcx,imm32 (=symtab[c_cleanup][S_Ltot])
        call :%opFrame
--EXCEPT
--X     mov qword[rbp+32],:cleanupret       -- return address
        mov qword[rbp+56],:cleanupret       -- return address
        jmp $_il                            -- jmp code:c_cleanup
      []
      ::cleanupret
        ret
        
    ::setcleanup
    [32]
        call :%pGetSymPtr           -- (mov esi,[ds+8])
        mov edx,[esi+21*4]          -- edx:=symtab[T_EBP=22]
        test edx,edx
        jz @f
            -- interpreted
            mov eax,:CCleanup
            shl eax,2
            call :%SetCCleanup      -- see pStack.e
      @@:
    [64]
        call :%pGetSymPtr           -- (mov rsi,[ds+8])
        mov rdx,[rsi+21*8]          -- rdx:=symtab[T_EBP=22]
        test rdx,rdx
        jz @f
            -- interpreted
            mov rax,:CCleanup
            shl rax,2
            call :%SetCCleanup      -- see pStack.e
  @@:
    []
          }
--!*/
end procedure
--if not tinit then Tinit() end if  -- (not necessary)

--global function define_c_func(object lib, fname, args, atom return_type, bool bCrash = true)
function define_c(object lib, fname, args, integer return_type, bool bCrash)
--
-- Define the characteristics of either:
--  * a C function in a dll or .so file, or
--  * a machine-code routine at a given address.
--
--  lib may be an atom, the address of the library containing the function, normally
--      from open_dll(), in which case fname must be a sequence, eg:
--
--          constant kernel32 = open_dll("kernel32"),
--                   xBeep = define_c_func(kernel32,"Beep",{C_INT,C_INT},C_INT)
--          ...
--              if c_func(xBeep,{250,500}) then end if  -- 250Hz for 500ms
--
--  lib may instead be {} or "", in which case fname must be an atom, ie a machine 
--      code routine, either from inline assembly (recommended), or memory from 
--      allocate() that has had x86 binary poked into it (the legacy way), eg:
--
--          -- The recommended way:
--          integer jraddr
--          #ilASM {jmp :fin
--                  ::justret
--                      -- (params at eg [esp+4]/[rsp+8])
--                      ret -- (or ret nn)
--                  ::fin
--                      mov [jraddr],:justret   -- (assumes justret<1GB)
--                 }
--          constant ret1 = define_c_proc({},jraddr,{})
--          ...
--          -- The legacy way:
--          constant mem1 = allocate(1)
--              poke(mem1,#C3)  -- ret
--          constant ret2 = define_c_proc({},mem1,{})
--          ...
--              c_proc(ret1,{})
--              c_proc(ret2,{})
--
--      (of course c_proc/func can be used on both library and machine routines)
--
--  name may be prefixed by '+' to use the CDECL calling convention:
--      CDECL is the default/only calling convention on a Linux system.
--      STDCALL is the default in a Windows system.
--          c_func({},{'+',<atom memory_address>},...)
--      defines a machine code routine to be called using CDECL,
--          c_func(<atom lib>,"+FunctionName",...)
--      or
--          c_func(<atom lib>,{'+',"FunctionName"},...) [NOT RDS Eu compatible]
--      define a dll/.so routine to be called using CDECL.
--
--      The CDECL convention requires the callee to clean up the stack, and is 
--      therefore more suited to variable numbers of arguments, whereas with 
--      STDCALL the routine cleans up the stack before returning.
--
--  args should be a sequence of C_CHAR..E_OBJECT (as per check() above),
--
--  return_type should be one of C_CHAR..E_OBJECT, or 0 for define_c_proc.
--
--  The file test\t42cback.exw is (or should be) the most comprehensive set
--  or examples, but there are many others, such as demo/winwire, or even 
--  just the Beep/DeleteFile in p.exw which may be easier to start with.
--
--  Returns a positive integer (aka routine_id, an index into the tables
--  above), which should be used as the first argument to c_func (or c_proc),
--  or -1 is returned if the routine could not be located.
--
integer nlen
integer safe
atom addr
integer res

    if not sequence(args) then ?9/0 end if
    integer convention = STDCALL,
--          level = 2+(return_type=0)
            level = 2
    if platform()!=WINDOWS then
        convention = CDECL
    end if
    object name = fname
    if sequence(fname) then
        -- check for a '+' prefix:
        nlen = length(fname)
        if nlen=0 then fatalN(level,e74dcfpe) end if
        if fname[1]='+' then
            convention = CDECL
            if nlen<=1 then fatalN(level,e74dcfpe) end if
            if atom(lib) then
                if nlen=2 and sequence(name[2]) then
                    -- eg {'+',"fred"} (RDS Eu incompatible)
                    name = name[2]
                else
                    -- "+fred" format                   
                    name = name[2..-1]
                end if
            else
                -- CDECL m/c must always be {'+',<atom addr>}
                if nlen!=2 then fatalN(level,e74dcfpe) end if
                name = name[2]
                if not atom(name) then fatalN(level,e74dcfpe) end if
            end if
        end if
    end if
--  addr = 0
    if sequence(lib) then
        if length(lib)
        or not atom(name) then
            fatalN(level,e74dcfpe)
        end if
        addr = name
--5/10/21 (safe_mode)
        #ilASM{
            [32]
                lea edi,[safe]
            [64]
                lea rdi,[safe]
            []
            call :%pGetSafe
          }
    else -- atom(lib)
        if not sequence(name) then
            fatalN(level,e74dcfpe)
        elsif not string(name) then
            name = toString(name,e74dcfpe,3) --DEV better messsage
        end if
--5/10/21 (safe_mode)
        addr = get_proc_address(lib,name)
--      {addr,safe} = get_proc_address(lib,name)
        safe = get_safe(lib)
        if addr=NULL then
            if bCrash then
--              crash("cannot link "&name,nFrames:=level+1)
                crash("cannot link "&name,nFrames:=level)
            end if
            return -1
        end if
    end if

    --
    -- Validate the args and return type
    --
    for i=1 to length(args) do
        check(args[i],level)
    end for
    if return_type then
        -- aside: C_VOID would fail this, because it should! ("not bUse_libffi" here)
        check(return_type,2)
    end if

    if not tinit then Tinit() end if
--DEV locking...
    enter_cs(tcs)
--5/10/21 (safe_mode)
--  table = append(table,{name,addr,args,return_type,convention})
    table = append(table,{name,addr,args,return_type,convention,safe})
    tmax = length(table)
    res = tmax
--15/2/18:
    name = 0
    fname = 0
    addr = 0
    args = 0
    return_type = 0
    leave_cs(tcs)
    return res
end function

atom libffi

local function get_ffi_type(integer ct) -- (ct is c_type or udx)
    integer udx = c_type(ct)
    object cti = m_type[udx]
    if string(cti) then
        string ftcti = "ffi_type_"&cti
        cti = define_c_var(libffi,ftcti)
        m_type[udx] = cti
    end if
    atom res = cti
    return res
end function

--DEV these should really be constants, resolved at compile-time... v2.0 maybe...
--/*
-- note first 3 are for 64-bit use only, and next 3 for 32-bit only:
local constant FFI_WIN64 = iff(W?1:3),
               FFI_GNUW64 = iff(W?2:4),
               FFI_UNIX64 = 2,
               FFI_SYSV = 1,
               FFI_STDCALL = iff(W?2:5),
               FFI_MS_CDECL = iff(W?5:8),
               FFI_DEFAULT_ABI = iff(M64?iff(W?FFI_WIN64:FFI_UNIX64)
                                        :iff(W?FFI_MS_CDECL:FFI_SYSV))

--local constant FFI_TRAMPOLINE_SIZE = IFF(m64?32:16)

local constant {ffi_type_size,      -- size_t
                ffi_type_alignment, -- unsigned short
                ffi_type_type,      -- unsigned short
                ffi_type_elements,  -- ffi_type**
                SIZEOF_FFI_TYPE} = iff(M64?{0,8,10,16,24}
                                          :{0,4, 6, 8,12}),
               {cif_abi,        -- ffi_abi
                cif_nargs,      -- unsigned int
                cif_arg_types,  -- ffi_type**
                cif_rtype,      -- ffi_type*
                cif_bytes,      -- unsigned int
                cif_flags,      -- unsigned int
                SIZEOF_FFI_CIF} = iff(M64?{0,4,8,16,24,28,32}
                                         :{0,4,8,12,16,20,24})

-- suppress unused warnings:
if cif_abi or cif_bytes or cif_flags then end if
--*/
integer FFI_WIN64, FFI_GNUW64, FFI_UNIX64, FFI_SYSV, FFI_STDCALL, FFI_MS_CDECL, FFI_DEFAULT_ABI,
        ffi_type_size, ffi_type_alignment, ffi_type_type, ffi_type_elements, SIZEOF_FFI_TYPE,
        cif_abi, cif_nargs, cif_arg_types, cif_rtype, cif_bytes, cif_flags, SIZEOF_FFI_CIF

local constant FFI_OK = 0
--             FFI_BAD_TYPEDEF = 1,
--             FFI_BAD_ABI = 2,
--             FFI_BAD_ARGTYPE = 3,
sequence ffi_errors

integer x_ffi_prep_cif = 0,
        x_ffi_call,
        x_ffi_get_struct_offsets

local procedure lib_ffi_init()

    -- note first 3 are for 64-bit use only, and next 3 for 32-bit only:
    FFI_WIN64 = iff(W?1:3)
    FFI_GNUW64 = iff(W?2:4)
    FFI_UNIX64 = 2
    FFI_SYSV = 1
    FFI_STDCALL = iff(W?2:5)
    FFI_MS_CDECL = iff(W?5:8)
    FFI_DEFAULT_ABI = iff(M64?iff(W?FFI_WIN64:FFI_UNIX64)
                             :iff(W?FFI_MS_CDECL:FFI_SYSV))

    {ffi_type_size,             -- size_t
     ffi_type_alignment,        -- unsigned short
     ffi_type_type,             -- unsigned short
     ffi_type_elements,         -- ffi_type**
     SIZEOF_FFI_TYPE} = iff(M64?{0,8,10,16,24}
                               :{0,4, 6, 8,12})

    {cif_abi,                   -- ffi_abi
     cif_nargs,                 -- unsigned int
     cif_arg_types,             -- ffi_type**
     cif_rtype,                 -- ffi_type*
     cif_bytes,                 -- unsigned int
     cif_flags,                 -- unsigned int
     SIZEOF_FFI_CIF} = iff(M64?{0,4,8,16,24,28,32}
                              :{0,4,8,12,16,20,24})

-- suppress unused warnings:
--if cif_abi or cif_bytes or cif_flags then end if

    ffi_errors = {"FFI_BAD_TYPEDEF",
                  "FFI_BAD_ABI",
                  "FFI_BAD_ARGTYPE"}

    if string(ffi_path) and length(ffi_path) then
        libffi = open_dll(ffi_path)
    else
        string ffi_name = iff(W?sprintf("libffi-8.%d.dll",machine_bits())
                               :        "libffi.so.8"                   )
--ffi_name = "libffi-8.dll"
        libffi = open_dll(ffi_name,false)
        if libffi=NULL then
            -- try to load from \builtins
            string bp = include_path()
            libffi = open_dll(join_path({bp,ffi_name}),false)
        end if
    end if
    if libffi=NULL then ?9/0 end if
    x_ffi_prep_cif = define_c_func(libffi,"+ffi_prep_cif",{C_PTR,C_INT,C_UINT,C_PTR,C_PTR},C_INT)
    x_ffi_call = define_c_proc(libffi,"+ffi_call",{C_PTR,C_PTR,C_PTR,C_PTR})
    x_ffi_get_struct_offsets = define_c_func(libffi,"+ffi_get_struct_offsets",{C_INT,C_PTR,C_PTR},C_INT)
    bUse_libffi = true
end procedure

--****
-- === C Type Identifiers
-- These values are returned by [[:type_id]] to identify the simple type of the
-- parameter type constants listed above or created using [[:define_c_type]].
--
-- See Also:
--   [[:define_c_type]], [[:type_id]]

local constant
    FFI_TYPE_VOID       =  0,
    FFI_TYPE_INT        =  1,
    FFI_TYPE_FLOAT      =  2,
    FFI_TYPE_DOUBLE     =  3,
    FFI_TYPE_LONGDOUBLE =  4,
    FFI_TYPE_UINT8      =  5,
    FFI_TYPE_SINT8      =  6,
    FFI_TYPE_UINT16     =  7,
    FFI_TYPE_SINT16     =  8,
    FFI_TYPE_UINT32     =  9,
    FFI_TYPE_SINT32     = 10,
    FFI_TYPE_UINT64     = 11,
    FFI_TYPE_SINT64     = 12,
    FFI_TYPE_STRUCT     = 13,
    FFI_TYPE_POINTER    = 14
--  FFI_TYPE_COMPLEX    = 15

--**
-- Create a C structure definition comprised of one or more sequential C types.
--
--global function define_c_struct(sequence members, integer abi=FFI_DEFAULT_ABI)
global function define_c_struct(sequence members, integer abi=-1)
    if x_ffi_prep_cif=0 then lib_ffi_init() end if
    if abi=-1 then abi=FFI_DEFAULT_ABI end if

    for i,m in members do
        if sequence(m) then
            members[i] = define_c_struct(repeat(m[1],m[2]))
        end if
    end for

    atom pstruct = allocate(SIZEOF_FFI_TYPE)

    integer n_members = length(members)
    atom pmembers = allocate(machine_word()*(n_members+1))

    poken(pmembers,apply(members,get_ffi_type))
    poken(pmembers+machine_word()*n_members,NULL)

    poken(pstruct+ffi_type_size,0)
    poke2(pstruct+ffi_type_alignment,0)
    poke2(pstruct+ffi_type_type,FFI_TYPE_STRUCT)
    poken(pstruct+ffi_type_elements,pmembers)

    integer status = c_func(x_ffi_get_struct_offsets,{abi,pstruct,NULL})

    if status!=FFI_OK then
        crash("ffi_get_struct_offsets() returned %s (%d)",{ffi_errors[status],status})
    end if
    m_type &= pstruct
    m_types &= {members}
    c_size &= peeknu(pstruct+ffi_type_size)

    return length(m_type) -- a udx
end function

--**
-- Get the type ID of the specified data type.
--
-- Parameters:
-- # ##c_type## A C data type constant
--
-- Returns:
--   The type ID of the specified data type.
--
local function type_id(c_type ct)
    atom pstruct = get_ffi_type(ct)
    return peek2u(pstruct+ffi_type_type)
end function

--**
-- Get a sequence of the types comprising a structure.
--
local function get_struct_members(c_type ct)
    sequence result = {}
    atom pstruct = get_ffi_type(ct),
         members = peeknu(pstruct+ffi_type_elements)
    if members!=NULL then
        atom member = peeknu(members)
        while member do
            result &= member
            members += machine_word()
            member = peeknu(members)
        end while
    end if
    return result
end function

--**
-- Get a sequence of the member offsets (in bytes) of a structure.
--
local function get_struct_offsets(c_type ct, integer count=0)

    if count=0 then
        sequence members = get_struct_members(ct)
        count = length(members)
    end if

    sequence result = repeat(0,count)

    if type_id(ct)=FFI_TYPE_STRUCT then

        atom buffer = allocate(machine_word()*count),
             pstruct = get_ffi_type(ct)

        integer status = c_func(x_ffi_get_struct_offsets,{FFI_DEFAULT_ABI,pstruct,buffer})
        if status!=FFI_OK then
            crash("ffi_get_struct_offsets() returned %s (%d)",{ffi_errors[status],status})
        end if

        for i=1 to count do
            result[i] = peeknu(buffer+machine_word()*(i-1))
        end for

        free(buffer)
    end if

    return result
end function


--**
-- Read a value of the specified type from memory.
--
--forward local function peek_struct(atom ptr, c_type ct)
forward local function peek_struct(atom ptr, integer ct)
local function peek_type(atom ptr, c_type ct)

    integer id = type_id(ct)

    switch id do
        case FFI_TYPE_VOID:         return NULL                             -- 0 (undefined?)
        case FFI_TYPE_INT:          return peek4s(ptr)                      -- 1 (deprecated?)
        case FFI_TYPE_FLOAT:        return float32_to_atom(peek({ptr,4}))   -- 2
        case FFI_TYPE_DOUBLE:       return float64_to_atom(peek({ptr,8}))   -- 3
        case FFI_TYPE_LONGDOUBLE:   return float80_to_atom(peek({ptr,10}))  -- 4
        case FFI_TYPE_UINT8:        return peek1u(ptr)                      -- 5
        case FFI_TYPE_SINT8:        return peek1s(ptr)                      -- 6
        case FFI_TYPE_UINT16:       return peek2u(ptr)                      -- 7
        case FFI_TYPE_SINT16:       return peek2s(ptr)                      -- 8
        case FFI_TYPE_UINT32:       return peek4u(ptr)                      -- 9
        case FFI_TYPE_SINT32:       return peek4s(ptr)                      -- 10
        case FFI_TYPE_UINT64:       return peek8u(ptr)                      -- 11
        case FFI_TYPE_SINT64:       return peek8s(ptr)                      -- 12
--      case FFI_TYPE_STRUCT:       return peek_struct(ptr,c_type)          -- 13
        case FFI_TYPE_STRUCT:       return peek_struct(ptr,ct)              -- 13
        case FFI_TYPE_POINTER:      return peeknu(ptr)                      -- 14
    end switch

    crash("Unknown type ID %d",{id})

end function

--**
-- Read the values of a structure from memory.
--
--local function peek_struct(atom ptr, c_type ct)
local function peek_struct(atom ptr, integer ct)

--  sequence members = get_struct_members(ct),
    integer udx = c_type(ct)
 -- sequence members = get_struct_members(udx),
    sequence members = m_types[udx],
             offsets = get_struct_offsets(ct,length(members)),
             result = repeat(NULL,length(members))

    for i=1 to length(members) do
        result[i] = peek_type(ptr+offsets[i],members[i])
    end for

    return result
end function

--**
-- Write a value of the specified type into memory.
--
--forward local procedure poke_struct(atom ptr, c_type ct, object vals)
forward local procedure poke_struct(atom ptr, integer ct, object vals)
local procedure poke_type(atom ptr, c_type ct, object v)

    integer id = type_id(ct)

    if id!=FFI_TYPE_VOID then                                           -- 0 (undefined?)
        switch id do
            case FFI_TYPE_FLOAT:        poke(ptr,atom_to_float32(v))    -- 2
            case FFI_TYPE_DOUBLE:       poke(ptr,atom_to_float64(v))    -- 3
            case FFI_TYPE_LONGDOUBLE:   poke(ptr,atom_to_float80(v))    -- 4
            case FFI_TYPE_UINT8,                                        -- 5
                 FFI_TYPE_SINT8:        poke(ptr,v)                     -- 6
            case FFI_TYPE_UINT16,                                       -- 7
                 FFI_TYPE_SINT16:       poke2(ptr,v)                    -- 8
            case FFI_TYPE_INT,                                          -- 1 (deprecated?)
                 FFI_TYPE_UINT32,                                       -- 9
                 FFI_TYPE_SINT32:       poke4(ptr,v)                    -- 10
            case FFI_TYPE_UINT64,                                       -- 11
                 FFI_TYPE_SINT64:       poke8(ptr,v)                    -- 12
            case FFI_TYPE_STRUCT:       poke_struct(ptr,ct,v)           -- 13
            case FFI_TYPE_POINTER:      poken(ptr,v)                    -- 14
            else crash("unknown type id %d",{id})
        end switch
    end if
end procedure

--**
-- Write the values of a structure into memory.
--
local procedure poke_struct(atom ptr, integer ct, object vals)

    integer udx = c_type(ct)
--  sequence members = get_struct_members(udx),
    sequence members = m_types[udx],
             offsets = get_struct_offsets(ct,length(members))

    if atom(vals) then
        vals = {vals}
    end if

    if length(vals)<length(members) then
        vals &= repeat(NULL,length(members)-length(vals))
    end if

    for i,mi in members do
        poke_type(ptr+offsets[i],mi,vals[i])
    end for

end procedure

----**
---- Allocate space for a structure and, optionally, fill it with values.
---- [also invoked from cffi.e's allocate_struct() when appropriate, for compatibility,
----    ie in phix allocate_struct() is officially part of cffi.e and expects id,cleanup,
----    but that name got reused in the original Eu std\ffi.e, and the official name of 
----    *this* function in phix is allocate_c_struct(), but cffi.e "shimmies over" when
----    cleanup is sequence vals where it expected its own bool cleanup to be specified.]
----
--local function allocate_c_struct(c_type ct, sequence vals={}, bool bCleanup=true)
--local function allocate_struct(c_type ct, sequence vals={}, bool bCleanup=true)
--  assert(x_ffi_prep_cif!=0)
--  integer udx = c_type(ct),
--         size = c_size[udx]
--  atom ptr = allocate(size,bCleanup)
--  if ptr then
--      mem_set(ptr,NULL,size)
--      if length(vals) then
--          poke_struct(ptr,ct,vals)
--      end if
--  end if
--  return ptr
--end function


global function define_c_func(object lib, fname, args, integer return_type, bCrash=true, bUseLibFFI=bUse_libffi, nFrames=2)
    if return_type<=1 then ?9/0 end if
    if not bUseLibFFI then
        return define_c(lib, fname, args, return_type, bCrash)
    end if

    integer abi = iff(W and M32?FFI_STDCALL:FFI_DEFAULT_ABI)

    if fname[1]='+' then
        if W then abi = iff(M32?FFI_MS_CDECL:FFI_GNUW64) end if
        if length(fname)=2 and string(fname[2]) then
            -- eg {'+',"fred"} (RDS Eu incompatible)
            fname = fname[2]
        else
            -- "+fred" format                   
            fname = fname[2..$]
        end if
--      fname = fname[2..$]
    end if

    atom fn = get_proc_address(lib,fname)
    if fn=NULL then
        if not bCrash then return -1 end if
        crash("cannot link "&fname,nFrames:=nFrames)
    end if

    atom parg_types = NULL
    integer nargs = length(args)

    if nargs then
        parg_types = allocate(machine_word()*nargs)
        sequence arg_types = {}
        for ai in args do
            arg_types &= get_ffi_type(ai)
        end for
        poken(parg_types,arg_types)
    end if

    atom cif = allocate(SIZEOF_FFI_CIF),
         rtype = get_ffi_type(return_type)
    integer status = c_func(x_ffi_prep_cif,{cif,abi,nargs,rtype,parg_types})

    if status!=FFI_OK then
        crash("ffi_prep_cif() returned %s (%d)\n",{ffi_errors[status],status})
    end if

    m_funcs = append(m_funcs,{fn,cif,fname,args,return_type})

    -- N.B. we return a negative integer to differentiate between routines defined
    -- with dll:define_c_func/proc (positive) and ffi:define_c_func/proc (negative)

    return -length(m_funcs)

end function

global function define_c_proc(object lib, object name, sequence args, bool bCrash=true, bUseLibFFI=bUse_libffi)
--
-- Define the characteristics of either:
--  * a C function with a VOID return type / ignored return value, or
--  * a machine-code routine at a given address.
--
--  if bCrash>1 then ?9/0 end if
    assert(bCrash=false or bCrash=true," define_c_proc: bCrash is #%x",{bCrash})
    if not bUseLibFFI then
        return define_c(lib, name, args, 0, bCrash)
    end if
    return define_c_func(lib,name,args,C_VOID,bCrash,bUseLibFFI,3)
end function

global function c_name(integer rid)
    string name
    if rid<0 then
        rid = -rid
        name = m_funcs[rid][3]
    else    
        name = table[rid][1]
    end if
    return name
end function

global function define_c_var(atom lib, sequence name)
--
-- Get the address of a public C variable defined in a dll or .so file.
--
    if not string(name) then
        name = toString(name,e74dcfpe,3)
    end if
--5/10/21 (safe_mode)
    atom addr = get_proc_address(lib,name)
--  atom {addr} = get_proc_address(lib,name)
-- we may want this?:
--  if addr=0 then return -1 end if
    return addr
end function

-- keep these matching pglobals.e!
constant S_NTyp     = 2,
         S_sig      = 7,    -- routine signature, eg {'F',T_integer} (nb S_sig must be = S_vtype)
--       S_Parm1    = 8,    -- first parameter. (idx to symtab, then follow S_Slink)
         S_ParmN    = 9,    -- min no of parameters. (max is length(S_sig)-1))
--       S_Ltot     = 10,   -- total no of parameters + locals (for stack frame allocation)
--       S_il       = 11,   -- intermediate code (also backpatch list)
--       S_Tidx     = 9,
         S_Type     = 6,
         S_Func     = 7,
--       S_Proc     = 8,
         T_atom     = 3,
         T_object   = 15,
         T_const1   = 26,
         DEBUG      = 0

include builtins\VM\cbhand.e    -- (now separate so that :%cb_ret can be in the optable)

global function call_back(object id)
--
-- Get a (32-bit) machine address for calling a routine
--
-- id should be a result from routine_id, or on Windows the same as part
--  of a {'+',id} pair, if the routine uses CDECL calling convention.
--
-- Note that all parameters must be declared as atoms, and will receive an      --DEV check/test this...
--  unsigned 32-bit value. Use "integer" instead of "atom" at your own risk;
--  eg -1, might, at best, appear as 4,294,967,295 (#FFFFFFFF), at worst it 
--  could be (especially if typechecking/debug is turned off) a raw address
--  or bit-shifted Phix reference, which will undoubtedly trigger a machine
--  exception. If you find any kind of bug when using integer parameters on 
--  a call_back, the "fix" will be "use atom".
--
-- Repeated invocations of this routine do not "leak" memory
--  (unlike the RDS Eu version of this routine).
--
-- Technical point:
--  You should always "call" a call_back, rather than "jmp" to one, since
--  the code below expects a return address at the top of the stack, before 
--  any parameters. That may sound obvious, and is mentioned only in order
--  to specifically say that you cannot optimise "push push call ret" to
--  to "push push jmp", although "popx push push pushx jmp" might be ok.
--
integer siNTyp, sigi, noofparams
object symtab, sig
object si
atom r
integer convention

    integer k = 0
    if not tinit then
        Tinit()
    else
        k = find(id,previd)
    end if
    if k!=0 then
        r = prevcb[k]
    else
        convention = STDCALL
        if platform()!=WINDOWS then
            convention = CDECL
        end if
        if sequence(id) then
            if length(id)!=2
            or id[1]!='+'
            or sequence(id[2]) then
                fatalN(2,e84cbpmbropr) -- call_back parameter must be routine_id or {'+',routine_id}
            end if
            convention = CDECL
            id = id[2]
        end if
--      si = 1  -- callstack not rqd

        enter_cs()
        #ilASM{
            [32]
                lea edi,[symtab]
                call :%opGetST  -- [edi]:=symtab (see pStack.e)
            [64]
                lea rdi,[symtab]
                call :%opGetST  -- [rdi]:=symtab (see pStack.e)
            []
              }
        if not integer(id)
        or id<=T_const1             -- (no real routines that far down there mate!)
        or id>length(symtab) then   -- (nor any "" "" after the end of the symtab!)
            si = 0
        else
            si = symtab[id]
            if sequence(si)
            and length(si)>=S_sig then
                sig = si[S_sig]
            else
                sig = 0
            end if
        end if
        leave_cs()

        if atom(si)
        or not sequence(sig) then
            fatalN(2,e72iri,id)
        end if
        siNTyp = si[S_NTyp]
        if siNTyp!=S_Func
        and siNTyp!=S_Type then
            fatalN(2,e72iri,id)
        end if
--DEV possibly not thread safe... - now moved up above, into the cs.
--      sig = si[S_sig]
--/DEV
        for i=2 to length(sig) do
            sigi = sig[i]
            if sigi>T_atom then
                while sigi>T_object do
                    -- follow the type chain to get the builtin type, eg
                    --  type hour(integer h) return h>=0 and h<=23 end type
                    --  type evening(hour h) return h>=18 and h<=23 end type
                    -- then this loop does evening->hour->integer.
                    if DEBUG then
                        if symtab[sigi][S_NTyp]!=S_Type then ?9/0 end if
                    end if
                    sigi = symtab[sigi][S_sig][2]
                end while
--30/04/2011 (for iup)
--              if sigi>T_atom then
                if and_bits(sigi,T_atom)=0 then
                    fatalN(2,e75cbrpmaba) -- call back routine parameters must all be atoms
                end if
            end if
        end for
        -- length(sig)-1 is the max, ParmN the min. Verify max==min.
        -- In theory this could be a warning, with call_back assuming 
        --  the max, but safer as an error. Besides, it is not exactly 
        --  difficult to make fixed-var thin wrapper(s), ie/eg:
        --      function varfunc(a=1,b=2)... end function
        --      --constant cb = call_back(routine_id("varfunc")) -- error!
        --      function fixed0() return varfunc() end function
        --      function fixed1(a) return varfunc(a) end function
        --      function fixed2(a,b) return varfunc(a,b) end function
        --      constant cb0 = call_back(routine_id("fixed0"))
        --      constant cb1 = call_back(routine_id("fixed1"))
        --      constant cb2 = call_back(routine_id("fixed2"))
        -- (Though normally there would be only one callback required.)
        noofparams = si[S_ParmN]
        if noofparams!=length(sig)-1 then
            fatalN(2,e16cbchop) -- call_backs cannot have optional parameters
        end if
--SUG: should we check the return type for non-atom as well? (warning)
--DEV.. (as per cbhand.e, couple of fix suggestions in there, before the push r9)
--DEV 1/2/22: LINUX commented out to force trigger on Windows... [6/5/22 triggered on demo/pGUI/matrix.exw...]
if platform()=LINUX then
    if noofparams>6 then ?9/0 end if
end if

        enter_cs()
        sig = 0
        si = 0
        symtab = 0
        leave_cs()

--DEV Needs DEP handling. [test]
        r = allocate(16)    -- STDCALL needs 13 bytes, CDECL 11 (round up to 4 dwords):
                            --  push 0x05060708     ; 68 08070605 (routine number)
                            --  call #030000000     ; E8 03000000
                            --  ret 0x9090          ; C2 9090   (or C3 nop nop for CDECL)
                            --                      (total of 13 (or 11) bytes)
        #ilASM{
            [32]
                mov eax,[r]
                call :%pLoadMint
                mov edi,eax
--                      push 84281096     ;#00458B4D: 150 08070605  -- push routine no
--                      call #00458C1D    ;#00458B52: 350 C6000000  -- call :%cbhandler
--                      ret 1234          ;#00458B57: 302 D204      -- ret [imm32]
                mov eax,:%cbhandler
                mov ecx,[id]
                sub eax,10
                mov byte[edi],0o150     -- push (#68)
                mov [edi+1],ecx         --      imm32 (routine no)
                sub eax,edi
                mov byte[edi+5],0o350   -- call (#E8)
                mov [edi+6],eax         --      off32 (:%cbhandler)
                mov ecx,[noofparams]
                cmp [convention],STDCALL
                -- sug: setcc -> C2/C3? (and always store cx anyway)
                jne :cdecl
                    shl ecx,2
                    mov byte[edi+10],0o302  -- ret (#C2)
                    mov word[edi+11],cx
                    jmp @f
              ::cdecl
                    mov byte[edi+10],0o303  -- ret (#C3)
              @@:
            [64]
                mov rax,[r]
                call :%pLoadMint
                mov rdi,rax
            [PE64]
                -- Grant execute access (DEV would be better to allocate a single large block)
                --                       (perhaps something like arwen/Quick_Allocations.ew)
                mov rcx,rsp -- put 2 copies of rsp onto the stack...
                push rsp
                push rcx
                or rsp,8    -- [rsp] is now 1st or 2nd copy:
                            -- if on entry rsp was xxx8: both copies remain on the stack
                            -- if on entry rsp was xxx0: or rsp,8 effectively pops one of them (+8)
                            -- obviously rsp is now xxx8, whatever alignment we started with
                sub rsp,8*5         -- minimum 4 param shadow space, flOldProtect, and align
                lea r9,[rsp+32]                     -- lpflOldProtect
                mov r8,#40                          -- flNewProtect (PAGE_EXECUTE_READWRITE)
                mov rdx,16                          -- dwSize
                mov rcx,rdi                         -- lpAddress
                call "kernel32.dll","VirtualProtect"    -- (preserves rdi,rsi)
--              add rsp,8*5
--              pop rsp
                mov rsp,[rsp+8*5]   -- equivalent to the add/pop
            [64]
--                      mov eax,84281096  ;#0063390A: 270 08070605               uv 01 00  1 184      
--                      call #00633915    ;#0063390F: 350 01000000               v  00 00  1 184      
--                      ret               ;#00633914: 303                        np 00 00  2 185      
                mov rax,:%cbhandler
                mov rcx,[id]
                sub rax,10
                mov byte[rdi],0o270     -- mov eax, (#B8)
                mov dword[rdi+1],ecx    --          imm32 (routine no)
                sub rax,rdi
                mov byte[rdi+5],0o350   -- call (#E8)
--DEV... (we might want to mov rcx,imm64; mov eax,id; call rcx; ret, and/or try jmp rcx...)
--       (maybe: mov ecx,:%cbhandler; mov eax,id; call ecx - but that might not work for dlls)
--              mov dword[rdi+11],rax   --      off32 (:%cbhandler)
--              mov dword[rdi+11],eax   --      off32 (:%cbhandler)
                mov dword[rdi+6],eax    --      off32 (:%cbhandler)
--              mov byte[rdi+5],0o303   -- ret (#C3)
                mov byte[rdi+10],0o303  -- ret (#C3)
--          [ELF64]
--              pop al  -- for certain, the above "mov [rsp+16+64],rcx" etc is wrong... (as marked) [DEV]
            []
        }
--DEV locking (added 25/11/16)
        enter_cs(tcs)
        previd = append(previd,id)
        prevcb = append(prevcb,r)
        leave_cs(tcs)
    end if
    return r
end function

global function is_call_back(atom r)
    return tinit and find(r,prevcb)!=0
end function

global procedure call(atom addr)
integer prev_ebp4 -- (stored /4)
    #ilASM{
                e_all                                       -- set "all side-effects"
--5/10/21 (safe_mode)
                mov cl,1
                call :%pSafechk
            [32]
                -- first, save ebp in case of a callback:
                mov edx,ebp
                call :%pSetSaveEBP          -- (eax<-pTCB.SaveEBP<-edx, all regs trashed)
                shr eax,2
                mov [prev_ebp4],eax
--DEV (pTrace.e)
--              call %opClrDbg                              -- clear debug screen if needed
                mov eax,[addr]
                call :%pLoadMint
                call eax
                xor ebx,ebx
                mov edx,[prev_ebp4]
                shl edx,2
                call :%pSetSaveEBP          -- (eax<-pTCB.SaveEBP<-edx, all regs trashed)

            [64]
                mov rdx,rbp
                call :%pSetSaveEBP          -- (rax<-pTCB.SaveEBP<-rdx, all regs trashed)
                shr rax,2
                mov [prev_ebp4],rax
--DEV (pTrace.e)
--              call :%opClrDbg                             -- clear debug screen if needed
                mov rax,[addr]
                call :%pLoadMint
                mov rcx,rsp -- put 2 copies of rsp onto the stack...
                push rsp
                push rcx
                or rsp,8    -- [rsp] is now 1st or 2nd copy:
                            -- if on entry rsp was xxx8: both copies remain on the stack
                            -- if on entry rsp was xxx0: or rsp,8 effectively pops one of them (+8)
                            -- obviously rsp is now xxx8, whatever alignment we started with
                sub rsp,8*5
                call rax
                xor rbx,rbx
--              add rsp,8*5
--              pop rsp
                mov rsp,[rsp+8*5]   -- equivalent to the add/pop
                mov rdx,[prev_ebp4]
                shl rdx,2
                call :%pSetSaveEBP          -- (rax<-pTCB.SaveEBP<-rdx, all regs trashed)

            []
        }
end procedure


constant FUNC = 1, PROC = 0

-- Obviously these must all be kept in step with pglobals.e:
constant
--  S_Name  = 1,    -- const/var/rtn name (now a ttidx number or -1)
--  S_NTyp  = 2,    -- Const/GVar/TVar/Nspc/Type/Func/Proc
    S_FPno  = 3     -- File and Path number
--  S_State = 4,    -- state flag. S_fwd/S_used/S_set etc
--  S_Nlink = 5,    -- name chain (see below)
--  S_Slink = 6,    -- scope/secondary chain (see below)
--  S_sig   = 7     -- routine signature, eg {'F',T_integer} (nb S_sig must be = S_vtype)

--constant
--  S_Const = 1,    -- a constant
--  S_GVar2 = 2,    -- global or static variable
--  S_TVar  = 3,    -- temp or threadstack (local) variable/parameter
--  S_Nspc  = 4,    -- namespace
--  S_Rsvd  = 5,    -- Reserved word (with S_State=K_fun modifier)
--  S_Type  = 6,    -- Type of thermal yellow portable encryptor
--  S_Func  = 7,    -- Function of finding unusual nonsense comments
--  S_Proc  = 8,    -- Procedure for private rotating obstacle counter
--  S_Types = {"const","gvar","tvar","namespace","reserved","type","func","proc"}

constant
    T_pathset   = 16,
    T_fileset   = 17


function c_common(integer rid, sequence args, integer flag)
-- common code for c_func and c_proc (validate and process args)
--  flag is FUNC or PROC accordingly.
object argdefs
integer argdefi
integer convention, safe
integer la, lad
object argi
integer return_type
object name -- for debugging only
object tr -- table[rid], ie {name,addr,args,return_type,convention}
atom addr
--DEV/temp:
--/*
string memory_corruption = "pcfunc.e: memory corruption at #"
string pGtcb4eq = ", pGtcb*4=#"
string diffis = ", diff="
--*/
integer esp4

    #ilASM{ e_all               -- set "all side-effects"
--DEV
--          call %opClrDbg      -- clear debug screen if needed
        [32]
            mov eax,esp
            shr eax,2
            mov [esp4],eax
        [64]
            mov rax,rsp
            shr rax,2
            mov [esp4],rax
--      [ARM]
--          int3
          }

--/*
--DEV (temp, getting e36loaaind on lnx, presumably "table" has been clobbered)
    #ilASM{
        [ELF32]
            mov eax,[table]
            cmp byte[ebx+eax*4-1],#80
            je @f
                lea esi,[ebx+eax*4-4]
                push esi
                mov edi,[memory_corruption] -- "pcfunc.e:memory corruption at #"
                call :%puts1
                mov edx,[esp]
                push 0                      -- no cr
                call :%puthex32
                mov edi,[pGtcb4eq]          -- ", pGtcb*4=#"
                call :%puts1
                call :%pGetpGtcb
                mov edx,eax
                shl edx,2
                push edx
                push 0
                call :%puthex32
                mov edi,[diffis]            -- ", diff="
                call :%puts1
                pop ecx
                mov edx,[esp]
                push 1
                sub edx,ecx
                call :%puthex32
--              pop esi
--DEV/SUG (in VM\puts1.e)
--              jmp :%terminate
                int3
          @@:
        []
          }
--*/
--  if tinit=0 or rid<1 or rid>length(table) then
    if tinit=0 or rid<1 or rid>tmax then
        fatalN(3,e72iri,rid)
    end if
--DEV locking?? (maybe something like pfileio?) [untried, refcounts anyway...]
    enter_cs(tcs)
    tr = table[rid]
--  #ilASM{
--      [32]
--          mov edx,[rid]
--          shl edx,2
--        @@:
--          mov edi,[table]
--          mov esi,[edi*4+edx-4]       -- esi:=table[rid]
--          cmp edi,[table]
--          jne @b
--          add dword[ebx+esi*4-8],1    -- incref
--          mov [tr],esi
--      [64]
--          mov rdx,[rid]
--          shl rdx,3
--        @@:
--          mov rdi,[table]
--          mov rsi,[rdi*4+rdx-8]       -- rsi:=table[rid]
--          cmp rdi,[table]
--          jne @b
--          add qword[rbx+rsi*4-16],1   -- incref
--          mov [tr],rsi
--        }
    name = tr[T_name]
--DEV 12/2/18: typecheck failure, addr is 1079399234.0 here???:
    addr = tr[T_address]
    argdefs = tr[T_args]
    return_type = tr[T_return_type]
    convention = tr[T_convention]
--5/10/21 (safe_mode)
    safe = tr[T_safe]
    tr = 0
    leave_cs(tcs)
--5/10/21 (safe_mode)
    if not safe then
        -- get symtab, hop down call stack...
        sequence symtab
        #ilASM{ 
                [32]
                    lea edi,[symtab]
                [64]
                    lea rdi,[symtab]
                []
                    call :%opGetST      -- [e/rdi]=symtab
              }
        integer rtnid
        integer fno, pathno
        for level=1 to 2 do
            #ilASM{
                [32]
                    mov ecx,[level]
                    mov esi,ebp
                  @@:
                    mov esi,[esi+20]    -- prev_ebp
                    sub ecx,1
                    jg @b
                    mov eax,[esi+8]     -- calling routine no
                    mov [rtnid],eax
                [64]
                    mov rcx,[level]
                    mov rsi,rbp
                  @@:
                    mov rsi,[rsi+40]    -- prev_ebp
                    sub rcx,1
                    jg @b
                    mov rax,[rsi+16]    -- calling routine no
                    mov [rtnid],rax
                []
                  }
            sequence si = symtab[rtnid]
            fno = si[S_FPno]
            pathno = symtab[T_fileset][fno][1]
--          ?{"level",level,"rtnid",rtnid,"fno",fno,"pathno",pathno,"si",si}
        end for
        string filename = symtab[T_fileset][fno][2]
--  string path = symtab[T_pathset][symtab[T_fileset][fno][1]]
        if pathno>2 
        or not find(filename,{"pcmdlnN.e"}) then
--if pathno=2 then
--  ?{"pathno=2, (pcfunc.e line 1254) file is",file}
--end if
            string path = symtab[T_pathset][pathno],
                   bpath = symtab[T_pathset][1],
                   spath = substitute(path,`demo\pGUI`,`builtins`)
            if spath!=bpath
            or not find(filename,{"pgetpath.e","pdir.e","penv.e",
                                  "pcurrdir.e","mpfr.e","pGUI.e"}) then
--?{"path (pcfunc.e line 1262 [FATAL!])",path,"spath",spath,"bpath",bpath,"file",file}
                fatalN(3,e124npism,rid)
--else
--?{"ok[1] (pcfunc.e line 1265)",path,"spath",spath,"bpath",bpath,"file",file}
            end if
--else
--?{"ok[2] (pcfunc.e line 1268)",pathno,"file",file}
        end if
    end if

    integer pre_pad_la = length(args),
            pre_pad_lad = length(argdefs)

    --20/8/15: (ensure shadow space and align)
--DEV and platform()=WINDOWS??
    if machine_bits()=64 then
        --DEV actually, this should be more like pHeap.e/pGetMem... (nah, this shd be fine...)
        la = length(args)
--added 9/6/21: (mpfr.e opening dlls under with js)
        args = deep_copy(args)
        argdefs = deep_copy(argdefs)
        if platform()=WINDOWS then
            if la<5 then
                args &= repeat(0,5-la)
                argdefs &= repeat(#01000004,5-la)
                la = 5
            end if
        else -- LINUX
--          if la<6 then
            if la<7 then
                args &= repeat(0,7-la)
                argdefs &= repeat(#01000004,7-la)
                la = 7
            end if
        end if
        if remainder(la,2)!=1 then
            args &= 0
            argdefs &= #01000004    -- (C_INT)
        end if
        #ilASM{
--14/12/20
--          [PE64]
            [64]
                mov rcx,rsp -- put 2 copies of rsp onto the stack...
                push rsp
                push rcx
                or rsp,8    -- [rsp] is now 1st or 2nd copy:
                            -- if on entry rsp was xxx8: both copies remain on the stack
                            -- if on entry rsp was xxx0: or rsp,8 effectively pops one of them (+8)
                            -- obviously rsp is now xxx8, whatever alignment we started with
--          sub rsp,8*5                             -- minimum 4 param shadow space, and align/somewhere to save rax
--          mov [rsp+32],rax                        -- save rax (required length)
--          call "kernel32.dll","GetProcessHeap"
--          mov r8,[rsp+32]                         -- dwBytes (p3)
--          mov rdx,rbx                             -- dwFlags (p2,0)
--          mov rcx,rax                             -- hHeap (p1)
--          call "kernel32.dll","HeapAlloc"
--          add rsp,8*5
--          pop rsp
--          mov rsp,[rsp+8*5]   -- equivalent to the add/pop

--          [ELF64]
--              pop al
            []              
              }
    end if

    la = length(args)
    lad = length(argdefs)
    if la!=lad then
        -- e116rrnp: routine requires %d parameters, not %d
--      fatalN(3,e116rrnp,lad,la)
        fatalN(3,e116rrnp,pre_pad_lad,pre_pad_la)
    end if
    if flag=FUNC then
        if return_type=0 then fatalN(3,e117rdnrav) end if
    else -- flag=PROC
        if return_type!=0 then fatalN(3,e118rrav) end if
    end if

--22/12/20:
    sequence xmmi = tagset(la)  -- (used as-is under windows, and irrelevant on 32bit)
    if platform()=LINUX and machine_bits()=64 then
        -- allocate registers for floating-point args on lnx
        -- (on windows64, eg 3rd arg always ends up in xmm2)
        integer xmmr = 0
        xmmi = repeat(0,la)
        for i=1 to la do
            if find(argdefs[i],{#03000008,#03000004}) then    -- C_DOUBLE,C_FLOAT
                xmmr += 1
                xmmi[i] = xmmr
            end if
        end for
    end if

    for i=la to 1 by -1 do
        argi = args[i]
        argdefi = argdefs[i]
        integer xi = xmmi[i]
--DEV 20/6/23...
bool bAtom = atom(argi)
        if integer(argi) then
--DEV inline this
--          if find(argdefi,{
--                           #01000001,     -- C_CHAR
--                           #02000001,     -- C_UCHAR
--                           #01000002,     -- C_SHORT (a 16 bit signed integer)
--                           #02000002,     -- C_USHORT (a 16 bit signed integer)
--                           #01000004,     -- C_INT
--                           #02000004      -- C_UINT == C_ULONG, C_POINTER, C_PTR
----DEV:
----,#2000008
--,#1000008
--                          }) then
            if argdefi=#01000001    -- C_CHAR
            or argdefi=#02000001    -- C_UCHAR
            or argdefi=#01000002    -- C_SHORT (a 16 bit signed integer)
            or argdefi=#02000002    -- C_USHORT (a 16 bit signed integer)
            or argdefi=#01000004    -- C_INT
            or argdefi=#02000004    -- C_UINT == C_ULONG, C_POINTER, C_PTR
            or argdefi=#01000008
            or argdefi=#02000008 then
                #ilASM{
                        [32]
                            mov edx,[argi]
                            push edx
                        [64]
--                          mov rdx,[argi]  --DEV everywhere
--                          push rdx
                            push [argi]
                        []
                    }
--DEV todo...
--          elsif argdefi=#03000008                                 -- C_DOUBLE
--             or (argdefi=#03000004 and machine_bits()=64) then    -- C_FLOAT
            elsif argdefi=#03000008 then                            -- C_DOUBLE
                #ilASM{
                        [32]
                            sub esp,8
                            fild dword[argi]
                            fstp qword[esp]
                        [64]
                            sub rsp,8
                            fild qword[argi]
                            fstp qword[rsp]
                        []
                    }
                -- (technically this should probably be done just before the "call rax" in c_func/proc,
                --  but as we won't damage them (ie xmm0..xmm3/7) before that, this should be fine.)
                if machine_bits()=64 then
                    if xi<=4 then
                        if xi=1 then
                            #ilASM{
                                    [64]
                                        movsd xmm0,qword[rsp]
                                    []
                                  }
                        elsif xi=2 then
                            #ilASM{
                                    [64]
                                        movsd xmm1,qword[rsp]
                                    []
                                  }
                        elsif xi=3 then
                            #ilASM{
                                    [64]
                                        movsd xmm2,qword[rsp]
                                    []
                                  }
                        elsif xi=4 then
                            #ilASM{
                                    [64]
                                        movsd xmm3,qword[rsp]
                                    []
                                  }
                        else
                            ?9/0
                        end if
-- removed 11/12/16 (opengl)
--                      #ilASM{
--                              [64]
--                                  add rsp,8
--                              []
--                            }
                    elsif platform()=LINUX and xi<=8 then
                        if xi=5 then
                            #ilASM{
                                    [64]
                                        movsd xmm4,qword[rsp]
                                    []
                                }
                        elsif xi=6 then
                            #ilASM{
                                    [64]
                                        movsd xmm5,qword[rsp]
                                    []
                                }
                        elsif xi=7 then
                            #ilASM{
                                    [64]
                                        movsd xmm6,qword[rsp]
                                    []
                                }
                        elsif xi=8 then
                            #ilASM{
                                    [64]
                                        movsd xmm7,qword[rsp]
                                    []
                                }
                        else
                            ?9/0
                        end if
-- removed 11/12/16 (opengl)
--                      #ilASM{
--                              [64]
--                                  add rsp,8
--                              []
--                            }
--                  elsif argdefi=#03000004 then
--                      #ilASM{
--                              [64]
--                                  fld qword[rsp]
---- removed 25/11/16:
----                                    add rsp,4
--                                  fstp dword[rsp]
--                              []
--                            }
                    end if
                end if
            elsif argdefi=#03000004 then -- (and machine_bits()=32) -- C_FLOAT
--DEV todo:
if machine_bits()=32 then
                #ilASM{
                        [32]
                            sub esp,4
                            fild dword[argi]
                            fstp dword[esp]
--                      [64]
--                          sub rsp,4
--                          fild qword[argi]
--                          fstp dword[rsp]
                        []
                    }
--DEV todo:
--!/*
else
                #ilASM{
                        [64]
                            sub rsp,8
                            fild qword[argi]
                            fstp dword[rsp]
                        []
                    }
                -- (technically this should probably be done just before the "call rax" in c_func/proc,
                --  but as we won't damage them (ie xmm0..xmm3/7) before that, this should be fine.)
                if xi<=4 then
                    if xi=1 then
                        #ilASM{
                                [64]
                                    movd xmm0,dword[rsp]
                                []
                              }
                    elsif xi=2 then
                        #ilASM{
                                [64]
                                    movd xmm1,dword[rsp]
                                []
                              }
                    elsif xi=3 then
                        #ilASM{
                                [64]
                                    movd xmm2,dword[rsp]
                                []
                              }
                    elsif xi=4 then
                        #ilASM{
                                [64]
                                    movd xmm3,dword[rsp]
                                []
                              }
                    else
                        ?9/0
                    end if
-- removed 11/12/16 (opengl)
--                  #ilASM{
--                          [64]
--                              add rsp,8
--                          []
--                        }
                elsif platform()=LINUX and xi<=8 then
                    if xi=5 then
                        #ilASM{
                                [64]
                                    movd xmm4,dword[rsp]
                                []
                            }
                    elsif xi=6 then
                        #ilASM{
                                [64]
                                    movd xmm5,dword[rsp]
                                []
                            }
                    elsif xi=7 then
                        #ilASM{
                                [64]
                                    movd xmm6,dword[rsp]
                                []
                            }
                    elsif xi=8 then
                        #ilASM{
                                [64]
                                    movd xmm7,dword[rsp]
                                []
                            }
                    else
                        ?9/0
                    end if
-- removed 11/12/16 (opengl)
--                  #ilASM{
--                          [64]
--                              add rsp,8
--                          []
--                        }
                end if
end if
--!*/
            else
                ?9/0
            end if
--20/6/23 spurious ple....
--      elsif atom(argi) then
        elsif bAtom then
--DEV inline this
--          if find(argdefi,{
--                           #01000004,     -- C_INT
--                           #02000004      -- C_UINT == C_ULONG, C_POINTER, C_PTR
----,#02000008
--,#01000008
--                          }) then
            if argdefi=#01000001            -- C_CHAR
            or argdefi=#02000001            -- C_UCHAR
            or argdefi=#01000002            -- C_SHORT
            or argdefi=#02000002            -- C_USHORT
            or argdefi=#01000004            -- C_INT
            or argdefi=#02000004            -- C_UINT == C_ULONG, C_POINTER, C_PTR
            or argdefi=#01000008
            or argdefi=#02000008 then
                #ilASM{
                        [32]
--                          mov edx,[argi]      --DEV :%pLoadMint
--                          sub esp,8
--                          fld qword[ebx+edx*4]
--                          fistp qword[esp]
--                          pop edx
--                          add esp,4
--                          push edx
                            mov eax,[argi]
                            call :%pLoadMint
                            push eax
                        [64]
--                          mov rdx,[argi]
--                          sub rsp,8
--                          fld tbyte[rbx+rdx*4]
--                          fistp qword[rsp]
                            mov rax,[argi]
                            call :%pLoadMint
                            push rax
                        []
                    }
--DEV as above
--          elsif argdefi=#03000008     -- C_DOUBLE
--             or (argdefi=#03000004 and machine_bits()=64) then
            elsif argdefi=#03000008 then    -- C_DOUBLE
                #ilASM{
                        [32]
                            mov edx,[argi]
                            sub esp,8
                            fld qword[ebx+edx*4]
                            fstp qword[esp]
                        [64]
                            mov rdx,[argi]
                            sub rsp,8
                            fld tbyte[rbx+rdx*4]
                            fstp qword[rsp]
                        []
                    }
                if machine_bits()=64 then
                    if xi<=4 then
                        if xi=1 then
                            #ilASM{
                                    [64]
                                        movsd xmm0,qword[rsp]
                                    []
                                }
                        elsif xi=2 then
                            #ilASM{
                                    [64]
                                        movsd xmm1,qword[rsp]
                                    []
                                }
                        elsif xi=3 then
                            #ilASM{
                                    [64]
                                        movsd xmm2,qword[rsp]
                                    []
                                }
                        elsif xi=4 then
                            #ilASM{
                                    [64]
                                        movsd xmm3,qword[rsp]
                                    []
                                }
                        else
                            ?9/0
                        end if
-- removed 11/12/16 (opengl)
--                      #ilASM{
--                              [64]
--                                  add rsp,8
--                              []
--                            }
                    elsif platform()=LINUX and xi<=8 then
                        if xi=5 then
                            #ilASM{
                                    [64]
                                        movsd xmm4,qword[rsp]
                                    []
                                }
                        elsif xi=6 then
                            #ilASM{
                                    [64]
                                        movsd xmm5,qword[rsp]
                                    []
                                }
                        elsif xi=7 then
                            #ilASM{
                                    [64]
                                        movsd xmm6,qword[rsp]
                                    []
                                }
                        elsif xi=8 then
                            #ilASM{
                                    [64]
                                        movsd xmm7,qword[rsp]
                                    []
                                }
                        else
                            ?9/0
                        end if
-- removed 11/12/16 (opengl)
--                      #ilASM{
--                              [64]
--                                  add rsp,8
--                              []
--                            }
--                  elsif argdefi=#03000004 then
--                      #ilASM{
--                              [64]
--                                  fld qword[rsp]
---- removed 25/11/16:
----                                    add rsp,4
--                                  fstp dword[rsp]
--                              []
--                            }
                    end if
                end if -- machine_bits()=64
            elsif argdefi=#03000004 then -- (and machine_bits()=32) -- C_FLOAT
if machine_bits()=32 then
                #ilASM{
                        [32]
                            mov edx,[argi]
                            sub esp,4
                            fld qword[ebx+edx*4]
                            fstp dword[esp]
--                          [64]
--                              mov rdx,[argi]
--                              sub rsp,8
--                              fld tbyte[rbx+rdx*4]
--                              fstp qword[rsp]
                        []
                    }
else
                #ilASM{
                        [64]
                            mov rdx,[argi]
                            sub rsp,8
                            fld tbyte[rbx+rdx*4]
                            fstp dword[rsp]
                        []
                    }
                if xi<=4 then
                    if xi=1 then
                        #ilASM{
                                [64]
                                    movd xmm0,dword[rsp]
                                []
                            }
                    elsif xi=2 then
                        #ilASM{
                                [64]
                                    movd xmm1,dword[rsp]
                                []
                            }
                    elsif xi=3 then
                        #ilASM{
                                [64]
                                    movd xmm2,dword[rsp]
                                []
                              }
                    elsif xi=4 then
                        #ilASM{
                                [64]
                                    movd xmm3,dword[rsp]
                                []
                              }
                    else
                        ?9/0
                    end if
-- removed 11/12/16 (opengl)
--                  #ilASM{
--                          [64]
--                              add rsp,8
--                          []
--                        }
                elsif platform()=LINUX and xi<=8 then
                    if xi=5 then
                        #ilASM{
                                [64]
                                    movd xmm4,dword[rsp]
                                []
                              }
                    elsif xi=6 then
                        #ilASM{
                                [64]
                                    movd xmm5,dword[rsp]
                                []
                              }
                    elsif xi=7 then
                        #ilASM{
                                [64]
                                    movd xmm6,dword[rsp]
                                []
                              }
                    elsif xi=8 then
                        #ilASM{
                                [64]
                                    movd xmm7,dword[rsp]
                                []
                              }
                    else
                        ?9/0
                    end if
-- removed 11/12/16 (opengl)
--                  #ilASM{
--                          [64]
--                              add rsp,8
--                          []
--                        }

                end if
end if
            else
                ?9/0
            end if
        elsif string(argi) then
--      elsif string(argi) and argdefi!=C_WIDEPTR then
            if DEBUG then
--DEV inline, proper error
--              if not find(argdefi,{
--                                   #02000004      -- C_UINT == C_ULONG, C_POINTER, C_PTR
--                                  }) then ?9/0 end if
                if argdefi!=#02000004          -- C_UINT == C_ULONG, C_POINTER, C_PTR
                and argdefi!=#02000008 then    -- C_UINT == C_ULONG, C_POINTER, C_PTR
                    ?9/0
                end if
            end if
            -- NB recount-agnostic; see WARNING above.
            #ilASM{
                    [32]
                        mov edx,[argi]
                        shl edx,2       -- (convert to raw address)
                        push edx
                    [64]
                        mov rdx,[argi]
                        shl rdx,2       -- (convert to raw address)
                        push rdx
                    []
                }
        else
            if DEBUG then
--DEV inline, proper error
--              if not find(argdefi,{
--                                   #02000004      -- C_UINT == C_ULONG, C_POINTER, C_PTR
----                                     #12000004      -- C_WIDEPTR [DEV]
--                                  }) then ?9/0 end if
                if argdefi!=#02000004          -- C_UINT == C_ULONG, C_POINTER, C_PTR
                and argdefi!=#02000008 then    -- C_UINT == C_ULONG, C_POINTER, C_PTR
                    ?9/0
                end if
            end if
            fatalN(3,e88atcfpmbas,flag)
        end if
    end for
--DEV/SUG??
--15/2/18:
    atom addr2  -- (avoid shared refcounts!)
    #ilASM{ 
        [32]
            lea esi,[addr]
            call :%pLoadFlt     -- st0:=[esi]
            lea edi,[addr2]
            call :%pStoreFlt    -- [edi]:=st0, as integer if possible
        [64]
            lea rsi,[addr]
            call :%pLoadFlt     -- st0:=[rsi]
            lea rdi,[addr2]
            call :%pStoreFlt    -- [rdi]:=st0, as integer if possible
        []
          }
    enter_cs(tcs)
    name = 0
    addr = 0
    argdefs = 0
    leave_cs(tcs)
    return {return_type,addr2,esp4}
end function

--DEV clutching at straws... (not thread safe) [did not help]
--integer static_ebp4 = 0

global function c_func(integer rid, sequence args={})

    if rid<0 then
        rid = -rid
        if rid>length(m_funcs) or atom(m_funcs[rid]) then
            crash("c_proc/c_func: bad routine number (%d)",{rid})
        end if

        {atom fn, atom cif, string name, sequence c_types, integer rtype} = m_funcs[rid]

        integer nargs = peek4u(cif+cif_nargs)
        atom parg_types = peeknu(cif+cif_arg_types),
             return_type = peeknu(cif+cif_rtype)

        if length(args)!=nargs then
            crash("C routine %s() needs %d argument(s), not %d",{name,nargs,length(args)})
        end if

        atom pargs = NULL
        sequence pfree = {}

        if nargs then
            sequence arg_types = peeknu({parg_types,nargs})

            pargs = allocate(machine_word()*nargs)
            pfree &= pargs

            for i,ai in args do
                atom ati = arg_types[i]
                integer cti = c_types[i]
                if sequence(ai) then
                    if cti=C_STRING then
                        ai = allocate_string(ai)
                    elsif cti=C_WSTRING then
                        ai = allocate_wstring(ai)
                    end if
                end if

                integer mdx = find(ati,m_type),
                        size = c_size[mdx]
                atom parg = allocate(size)
                poke_type(parg,mdx,ai)

                poken(pargs+machine_word()*(i-1),parg)
                pfree &= parg
            end for

        end if

        atom p_ret_value = NULL
        if rtype!=C_VOID then
            -- return value should always be at least size of pointer
            integer return_type_size = max(sizeof(rtype),machine_word())
            p_ret_value = allocate(return_type_size)
            pfree &= p_ret_value
        end if

        c_proc(x_ffi_call,{cif,fn,p_ret_value,pargs})

        object ret_value = NULL

        if rtype!=C_VOID then

            ret_value = peek_type(p_ret_value,rtype)

            if ret_value!=NULL then
                if return_type=C_STRING then
                    ret_value = peek_string(ret_value)
                elsif return_type=C_WSTRING then
                    ret_value = peek_wstring(ret_value)
                end if
            end if

        end if
    
        free(pfree)

        return ret_value
    end if

    integer return_type
    atom addr
    object res
    integer esp4        -- Note: esp4 has fairly obvious use: save/restore value of e/rsp,
                        --       easier&safer than "add e/rsp,length(args)*machine_word()",
    integer prev_ebp4   --       whereas this is subtler: maintain the e/rbp for call_backs
                        --       and in fact has nothing to do with save/restore of e/rbp,
                        --       at least not in any direct sense.

--DEV (temp, bug in pltype.e???)
if platform()=LINUX then
    if "abc"="def" then
        args = {1,1.2,"str",{}}
    end if
end if
    {return_type,addr,esp4} = c_common(rid,args,FUNC)

    --
    -- Call the routine and convert result (in eax/ST0) to a Phix ref:
    --
    #ilASM{
            [32]
                mov edx,ebp
                call :%pSetSaveEBP      -- (eax<-pTCB.SaveEBP<-edx, all regs trashed)
                shr eax,2
                mov [prev_ebp4],eax

                mov eax,[addr]
                call :%pLoadMint

                call eax

                mov ecx,[esp4]
                shl ecx,2
                mov edx,[return_type]
                mov esp,ecx

                cmp edx,0x01000004  -- (C_INT [== C_LONG], signed)
                jne @f
                    cmp eax,h4
                    jb :intres          -- (0..#3FFFFFFF)
                    cmp eax,#C0000000
                    jae :intres         -- (#C0000000..#FFFFFFFF)
                        push eax
                        fild dword[esp]
                        pop eax -- (discard)
                        jmp :cstore
            @@:
                cmp edx,0x02000004  -- (C_UINT [== C_ULONG, C_POINTER, C_PTR], unsigned)
                jne @f
                    cmp eax,h4
                    jb :intres          -- (0..#3FFFFFFF)
--                  cmp eax,#C0000000
--                  jae :intres         -- (#C0000000..#FFFFFFFF)
                    push ebx            -- (0)
                    push eax
                    fild qword[esp]
                    add esp,8
                    jmp :cstore
            @@:
                cmp edx,0x03000004  -- (C_FLOAT)
                je :cstore
                cmp edx,0x03000008  -- (C_DOUBLE)
                jne @f
            ::cstore
                    lea edi,[res]
                    call :%pStoreFlt                    -- ([edi]:=ST0)
                    jmp :done
            @@:
                cmp edx,0x01000002  -- (C_SHORT, signed)
                jne @f
                    cwde                                    -- (ax->eax) [in range -32768..32767]
                    jmp :intres
            @@:
                cmp edx,0x02000001  -- (C_UCHAR, unsigned)
                jne @f
                    and eax,0xFF
                    jmp :intres
            @@:
                cmp edx,0x02000002  -- (C_USHORT, unsigned)
                jne @f
                    and eax,0x0000FFFF
                    jmp :intres
            @@:
--              cmp edx,0x01000001  -- (C_CHAR, signed)
--              jne @f
--                  cbw                                     -- (al->ax)
--                  cwde                                    -- (ax->eax) [in range -128..127]
--                  jmp :intres
--          @@:
                int3
                call :%e02atdb0
--DEV e15 instead

            ::intres                                        -- intres:
                mov [res],eax
            ::done                                          -- done:
                mov edx,[prev_ebp4]
                shl edx,2
                call :%pSetSaveEBP      -- (eax<-pTCB.SaveEBP<-edx, all regs trashed)

            [64]
                mov rdx,rbp
                call :%pSetSaveEBP      -- (rax<-pTCB.SaveEBP<-rdx, all regs trashed)
                shr rax,2
                mov [prev_ebp4],rax

                mov rax,[addr]
                call :%pLoadMint
            [PE64]  
                -- (xmm0..3 are set in c_common; one or more of
                --  these may actually be garbage, but no matter.)
                -- first 4 parameters are passed in rcx/rdx/r8/r9 (or xmm0..3),
                mov rcx,[rsp]
                mov rdx,[rsp+8]
                mov r8,[rsp+16]
                mov r9,[rsp+24]
            [ELF64]
                -- first 6 parameters are passed in rdi/rsi/rdx/rcx(or r10 for system calls)/r8/r9 (or xmm0..7).
                mov rdi,[rsp]
                mov rsi,[rsp+8]
                mov rdx,[rsp+16]
                mov rcx,[rsp+24]
                mov r8,[rsp+32]
                mov r9,[rsp+40]
                sub rsp,48
            [64]

                call rax

                mov rcx,[esp4]
                shl rcx,2
                mov rdx,[return_type]
                mov rsp,rcx
--10/9/22: (no help...) 4/10/23: helps a bit with gMenu.exw (undone, for now, as C_LONG got used instead...)
--              mov r15,h4
--              xor rbx,rbx

--DEV this is and isn't quite right... (definition of C_INT suspect for starter, inability to really mean DWORD for desert)
-- (probably wants cdqe (eax -> rax))
                cmp rdx,0x01000004  -- (C_INT [== C_LONG], signed)
                jne @f

--DEV tryme: (did just that 20/6/19, worked a charm! [fixed mpz_sign()])
                    cdqe            -- (eax->rax)
                    jmp :intres
--/*
--                  cmp rax,h4
                    mov r15,h4
                    cmp rax,r15
                    jb :intres          -- (0..#3FFFFFFFFFFFFFFF)
--                  mov r14,#C000000000000000
                    mov r14,#C0000000 --0000 0000
                    shl r14,32
                    cmp rax,r14
                    jae :intres         -- (#C0000000..#FFFFFFFF)
                        push rax
                        fild qword[rsp]
                        pop rax -- (discard)
                        jmp :cstore
--*/
            @@:
                cmp rdx,0x02000004  -- (C_UINT [== C_ULONG, C_POINTER, C_PTR], unsigned)
                jne @f

--DEV tryme:
--                  and eax,#FFFFFFFF
--                  jmp :intres

--                  cmp rax,h4
--                  mov r15,h4
                    cmp rax,r15
                    jb :intres          -- (0..#3FFFFFFFFFFFFFFF)
--                  cmp eax,#C000000000000000
--                  jae :intres         -- (#C0000000..#FFFFFFFF)
--                  push rax
--                  fild qword[rsp]
--                  add rsp,8
                    -- to load unsigned, right shift rax by 1, save odd bit in rcx, then *2+[0|1]
                    mov rcx,rbx
                    shr rax,1
                    rcl rcx,1           -- rotate through carry left
                    push rax
                    push rcx
                    fild qword[rsp]
                    fild qword[rsp+8]
                    add rsp,16
                    fadd st0,st0
                    faddp
                    jmp :cstore
--added 25/12/16:
            @@:
                cmp rdx,#01000008   -- (C_LONG, C_INT64 etc [signed 64 bit])
                jne @f
                    cmp rax,r15
                    jb :intres          -- (0..#3FFFFFFFFFFFFFFF)
                    mov r14,#C0000000
                    shl r14,32
                    cmp rax,r14
                    jae :intres         -- (#C0000000..#FFFFFFFF)
                        push rax
                        fild qword[rsp]
                        pop rax -- (discard)
                        jmp :cstore
--(this should be made invalid)
            @@:
                cmp rdx,#02000008   -- (C_ULONG, C_QWORD, C_PTR, C_HANDLE etc [unsigned 64 bit])
                jne @f
--                  cmp rax,h4
--                  mov r15,h4
                    cmp rax,r15
                    jb :intres          -- (0..#3FFFFFFFFFFFFFFF)
--                  cmp eax,#C000000000000000
--                  jae :intres         -- (#C0000000..#FFFFFFFF)
--                  push rax
--                  fild qword[rsp]
--                  add rsp,8
                    -- to load unsigned, right shift rax by 1, save odd bit in rcx, then *2+[0|1]
                    mov rcx,rbx
--mov r10,rax
                    shr rax,1
                    rcl rcx,1           -- rotate through carry left
                    push rax
                    push rcx
                    fild qword[rsp]
                    fild qword[rsp+8]
                    add rsp,16
                    fadd st0,st0
                    faddp
--DEV :%pLoadMint..??
--fld st0
--call :%down64
--fistp qword[rsp]
--call :%near64
--mov r11,[rsp]
--add rsp,16
--cmp r10,r11
--je :cstore
--10/9/22:
--hmm:
--r10:#0000000000000000
--r11:#0000000000000246
--which is mirrored in FEH, but if I take this out, FEH goes:
--r10: FFFFFFFFDF30068F
--r11: 8000000000000000
--r15: 4000000000000000
-- I think what I [may] need to do is "if x>#7FFF then x -= #10000 end if", then fistp should work....
--push rsi
--  mov rdi,[r10is] -- "r10:#"
--  call :%puts1
--  mov rdx,r10
--  push 1                      -- cr
--  call :%puthex64
--  mov rdi,[r11is] -- "r11:#"
--  call :%puts1
--  mov rdx,r11
--  push 1
--  call :%puthex64
--pop rsi
--int3
                    jmp :cstore
            @@:
                cmp rdx,0x03000004  -- (C_FLOAT)
                jne @f
                    sub rsp,8
                    movss dword[rsp],xmm0
                    fld dword[rsp]
                    jmp :cstorest0
            @@:
                cmp rdx,0x03000008  -- (C_DOUBLE)
                jne @f
                    sub rsp,8
                    movsd qword[rsp],xmm0
                    fld qword[rsp]
            ::cstorest0
                    add rsp,8
            ::cstore
                    lea rdi,[res]
                    call :%pStoreFlt                    -- ([rdi]:=ST0)
                    jmp :done
            @@:
                cmp rdx,0x01000002  -- (C_SHORT, signed)
                jne @f
                    cwde                                    -- (ax->eax) [in range -32768..32767]
--                  and rax,0xFFFF
                    cdqe                                    -- (nb does not list right in FDBG)
                    jmp :intres                             -- ( - but it seems fine in x64dbg)
            @@:
                cmp rdx,0x02000001  -- (C_UCHAR, unsigned)
                jne @f
                    and rax,0x00FF
                    jmp :intres
            @@:
                cmp rdx,0x02000002  -- (C_USHORT, unsigned)
                jne @f
                    and rax,0x0000FFFF
                    jmp :intres
            @@:
--              cmp rdx,0x01000001  -- (C_CHAR, signed)
--              jne @f
--                  cbw                                     -- (al->ax)
--                  cwde                                    -- (ax->eax) [in range -128..127]
--                  cdqe                                    -- (eax->rax)
--                  jmp :intres
--          @@:
                call :%e02atdb0
--DEV e15 instead

            ::intres                                        -- intres:
                mov [res],rax
            ::done                                          -- done:
                mov rdx,[prev_ebp4]
                shl rdx,2
                call :%pSetSaveEBP      -- (rax<-pTCB.SaveEBP<-rdx, all regs trashed)

            []
        }
--DEV overkill??
--  enter_cs(tcs)
--  addr = 0
--  leave_cs(tcs)
    return res
end function

global procedure c_proc(integer rid, sequence args={})
    if rid<0 then
        {} = c_func(rid,args)
        return
    end if

    integer return_type
    atom addr
    integer esp4        -- Note: esp4 has fairly obvious use: save/restore value of e/rsp,
                        --       easier&safer than "add e/rsp,length(args)*machine_word()",
    integer prev_ebp4   --       whereas this is subtler: maintain the e/rbp for call_backs
                        --       and in fact has nothing to do with save/restore of e/rbp,
                        --       at least not in any direct sense.

    {return_type,addr,esp4} = c_common(rid,args,PROC)

    -- (return_type has already been tested for 0 in c_common)

    #ilASM{
        [32]
            mov edx,ebp
            call :%pSetSaveEBP      -- (eax<-pTCB.SaveEBP<-edx, all regs trashed)
            shr eax,2
            mov [prev_ebp4],eax

            mov eax,[addr]
            call :%pLoadMint

            call eax

            mov ecx,[esp4]
            xor ebx,ebx     -- (Phix likes it zero!)
            shl ecx,2
            mov edx,[prev_ebp4]
            mov esp,ecx
            shl edx,2
            call :%pSetSaveEBP      -- (eax<-pTCB.SaveEBP<-edx, all regs trashed)

        [64]
            mov rdx,rbp
            call :%pSetSaveEBP      -- (rax<-pTCB.SaveEBP<-rdx, all regs trashed)
            shr rax,2
            mov [prev_ebp4],rax

            mov rax,[addr]
            call :%pLoadMint
--push rbp
        [PE64]
            -- (xmm0..3 are set in c_common; one or more of
            --  these may actually be garbage, but no matter.)
            mov rcx,[rsp]
            mov rdx,[rsp+8]
            mov r8,[rsp+16]
            mov r9,[rsp+24]
        [ELF64]
            -- first 6 parameters are passed in rdi/rsi/rdx/rcx(or r10 for system calls)/r8/r9 (or xmm0..7).
            mov rdi,[rsp]
            mov rsi,[rsp+8]
            mov rdx,[rsp+16]
            mov rcx,[rsp+24]
            mov r8,[rsp+32]
            mov r9,[rsp+40]
            sub rsp,48
        [64]

            call rax
--pop rbp
            mov rcx,[esp4]
            xor rbx,rbx     -- (Phix likes it zero!)
            shl rcx,2
            mov rdx,[prev_ebp4]
            mov rsp,rcx
            shl rdx,2
            call :%pSetSaveEBP      -- (rax<-pTCB.SaveEBP<-rdx, all regs trashed)

        []
          }
--DEV overkill??
--  enter_cs(tcs)
--  addr = 0
--  leave_cs(tcs)
end procedure


