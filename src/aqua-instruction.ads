package Aqua.Instruction is

   type Control_Class is
     (Undefined, Trap, ALU, Load_Store, Flow, Conditional_Set,
      YZ_Immediate, Misc, FPU);

   type Op_Size is (Size_8, Size_16, Size_32);

   type ALU_Operation is
     (Op_Add, Op_Sub, Op_Mul, Op_Div,
      Op_Neg, Op_And, Op_Or, Op_Xor,
      Op_Nand, Op_Nor,
      Op_Cmp, Op_Sl, Op_Sr);

   --  Double-precision (IEEE binary64) floating point.  Each operand that is
   --  a float lives in the register pair (R, R + 1) for any R -- there is no
   --  even-alignment rule, see Aqua.CPU -- and the lower-numbered register
   --  holds the high 32 bits, matching the big-endian memory image.
   --  FLotI/FLotUI are the immediate forms of FLot/FLotU (Immediate_Z set).
   --  FIx/FIxU convert a double (pair at Z) to a 32-bit integer word at X,
   --  rounding to nearest and saturating on overflow; NaN converts to 0.
   type FPU_Operation is
     (Op_FAdd, Op_FSub, Op_FMul, Op_FDiv, Op_FRem,
      Op_FSqrt, Op_FInt, Op_FIx, Op_FIxU, Op_FCmp, Op_FEql,
      Op_FLot, Op_FLotU);

   type Condition_Type is
     (Cond_Negative, Cond_Zero, Cond_Positive, Cond_Odd);

   type YZ_Immediate_Operation is
     (Op_Set, Op_Inc, Op_And, Op_Or);

   type Miscellaneous_Instruction is
     (Get, Pop, Put, Resume);

   type Control_Record is
      record
         Bad_Instruction : Boolean := False;
         Immediate_Z     : Boolean := False;
         Z_Is_Source     : Boolean := False;
         Immediate_YZ    : Boolean := False;
         Y_Is_Source     : Boolean := False;
         X_Is_Source     : Boolean := False;
         X_Is_Dest       : Boolean := False;
         Relative_Addr   : Boolean := False;
         Backwards       : Boolean := False;
         Memory          : Boolean := False;
         Unsigned        : Boolean := False;
         Floating_Point  : Boolean := False;
         Conditional     : Boolean := False;
         Zero_Or_Set     : Boolean := False;
         Negated         : Boolean := False;
         Load            : Boolean := False;
         Push            : Boolean := False;
         Pop             : Boolean := False;
         Size            : Op_Size := Size_32;
         Class           : Control_Class := Undefined;
         ALU_Op          : ALU_Operation := Op_Add;
         FPU_Op          : FPU_Operation := Op_FAdd;
         YZ_Op           : YZ_Immediate_Operation := Op_Set;
         YZ_High         : Boolean := False;
         Condition       : Condition_Type := Cond_Zero;
         Misc_Op         : Miscellaneous_Instruction := Get;
      end record;

   function Get_Control (Op : Word_8) return Control_Record;

   function Get_Control_Ref
     (Op : Word_8)
      return not null access constant Control_Record;
   --  Like Get_Control but returns a pointer into the shared decode table,
   --  avoiding a per-call record copy. For the interpreter hot path.

   function Show (Control : Control_Record) return String;

end Aqua.Instruction;
