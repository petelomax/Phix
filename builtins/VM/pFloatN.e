--
--  pFloatN.e
--  =========
--
--  implements: atom_to_float32/64/80() and float32/64/80_to_atom() 
--
local function atom_to_floatNN(atom a, integer size)
    string res = repeat(' ',size)
    #ilASM{
        [32]
            mov eax,[a]
            mov edi,[res]
            mov ecx,[size]
            cmp eax,h4
            jl :loadint
                -- aside: we've already proved byte[ebx+eax*4-1] is 0x12
                fld qword[ebx+eax*4]
                jmp :loaded
          ::loadint
            fild dword[a]
          ::loaded
            cmp cl,4
            jne @f
                -- aside: byte[ebx+edi*4-1] is 0x82, and required length
                fstp dword[ebx+edi*4]
                jmp :stored
          @@:
            cmp cl,8
            jne @f
                fstp qword[ebx+edi*4]
                jmp :stored
          @@:
            -- cl=10
                fstp tbyte[ebx+edi*4]
          ::stored
        [64]
            mov rax,[a]
            mov r15,h4
            mov rdi,[res]
            mov rcx,[size]
            cmp rax,r15
            jl :loadint
                -- aside: we've already proved byte[rbx+rax*4-1] is 0x12
                fld tbyte[rbx+rax*4]
                jmp :loaded
          ::loadint
            fild qword[a]
          ::loaded
            cmp cl,4
            jne @f
                -- aside: byte[rbx+rdi*4-1] is 0x82, and required length
                fstp dword[rbx+rdi*4]
                jmp :stored
          @@:
            cmp cl,8
            jne @f
                fstp qword[rbx+rdi*4]
                jmp :stored
          @@:
            -- cl=10
                fstp tbyte[rbx+rdi*4]
          ::stored
--      [ARM]
--          int3
         }
    return res
end function

global function atom_to_float32(atom a) return atom_to_floatNN(a,4) end function
global function atom_to_float64(atom a) return atom_to_floatNN(a,8) end function
global function atom_to_float80(atom a) return atom_to_floatNN(a,10) end function

local function floatNN_to_atom(sequence s, integer len)
    if length(s)!=len then crash("floatNN_to_atom:incorrect length",nFrames:=2) end if
    if not string(s) then
        -- (should rarely be needed, qword sequence ==> binary string)
        string str = repeat(' ',len)
        for i,ch in s do
            str[i] = and_bits(ch,#FF)
        end for
        s = str
    end if
    atom res
    #ilASM{
        [32]
            mov esi,[s]
            mov ecx,[len]
            lea edi,[res]
            cmp cl,4
            jne @f
                -- aside: byte[ebx+esi*4-1] is 0x82
                fld dword[ebx+esi*4]
                jmp :loaded
          @@:
            cmp cl,8
            jne @f
                fld qword[ebx+esi*4]
                jmp :loaded
          @@:
            -- cl must be 10 then
                fld tbyte[ebx+esi*4]
          ::loaded
            call :%pStoreFlt
        [64]
            mov rsi,[s]
            mov rcx,[len]
            lea rdi,[res]
            cmp cl,4
            jne @f
                -- aside: byte[rbx+rdi*4-1] is 0x82
                fld dword[rbx+rsi*4]
                jmp :loaded
          @@:
            cmp cl,8
            jne @f
                fld qword[rbx+rsi*4]
                jmp :loaded
          @@:
            -- cl must be 10 then
                fld tbyte[rbx+rsi*4]
          ::loaded
            call :%pStoreFlt
--      [ARM]
--          int3
           }
    return res
end function

global function float32_to_atom(sequence s) return floatNN_to_atom(s,4) end function
global function float64_to_atom(sequence s) return floatNN_to_atom(s,8) end function
global function float80_to_atom(sequence s) return floatNN_to_atom(s,10) end function

