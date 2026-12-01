--
-- builtins\trig.e
-- ===============
--
--  (replaces VM\pTrig.e) implements :%opCos, :%opSin, :%opTan, :%opArcTan, :%opLog, :%opSqrt,
--  implements cos, sin, tan, arctan, log, sqrt, arccos, arcsin, atan2.
--
local enum COS, SIN, TAN, ATAN, LOG, SQRT

local function recurse(sequence s, integer fn)
    assert(not string(s))
    sequence res = repeat(0,length(s))
    for i,si in s do
        res[i] = fn(si)
    end for
    return res
end function

local function trig(object a, integer fn, rfn)
    if sequence(a) then return recurse(a,rfn) end if
    atom res
    if fn=LOG then
        #ilASM{ fld1 }      -- load 1
    elsif fn=SQRT and a<0 then
        crash("attempt to get the square root of a nagative number")
    end if
    #ilASM{
        [32]
            lea esi,[a]
        [64]
            lea rsi,[a]
        []
        call :%pLoadFlt     -- st0:=[e/rsi]
    }       
    switch fn do
        case COS:   #ilASM{ fcos }
        case SIN:   #ilASM{ fsin }
        case TAN:   #ilASM{ fptan           -- st0=tan(st0); push 1.0
                            fstp st0 }      -- get rid of the 1.0!
        case ATAN:  #ilASM{ fld1            -- st0=tan(st0); push 1.0
                            fpatan }        -- st1=arctan(st1/st0)
        case LOG:   #ilASM{ fyl2x           -- st0=1*log2(f)
                            fldl2e          -- load log2(e)
                            fdivp st1,st0 } -- gives ln(f)
        case SQRT:  #ilASM{ fsqrt }         -- st0=sqrt(st0)
        else: ?9/0
    end switch
    #ilASM{
        [32]
            lea edi,[res]
        [64]
            lea rdi,[res]
        []
        call :%pStoreFlt    -- [e/rdi]:=st0, as integer if possible
    }       

    return res
end function

global function cos(object a) return trig(a,COS,cos) end function
global function sin(object a)  return trig(a,SIN,sin) end function
global function tan(object a)   return trig(a,TAN,tan) end function
global function arctan(object a) return trig(a,ATAN,arctan) end function
global function log(object a)   return trig(a,LOG,log) end function
global function sqrt(object a) return trig(a,SQRT,sqrt) end function
 
local type trig_range(object x)
    --  values passed to arccos and arcsin must be [-1,+1]
    if sequence(x) then
        assert(not string(x))
        for xi in x do
            if not trig_range(xi) then return false end if
        end for
        return true
    end if
    return x>=-1 and x<=1
end type

global function arccos(trig_range x)
    --  returns angle in radians
    if sequence(x) then return recurse(x,arccos) end if
    return PI/2-2*arctan(x/(1+sqrt(1-x*x)))
end function

global function arcsin(trig_range x)
    --  returns angle in radians
    if sequence(x) then return recurse(x,arcsin) end if
    return 2*arctan(x/(1+sqrt(1-x*x)))
end function

global function atan2(atom y, x)
    atom res = 0
    if x>0 then
        res = arctan(y/x)
    elsif x<0 then
        if y<0 then
            res = arctan(y/x) - PI
        else
            res = arctan(y/x) + PI
        end if
    elsif y>0 then
        res = PI/2
    elsif y<0 then
        res = -(PI/2)
    end if
    return res
end function

