with Langkit_Support.Text; use Langkit_Support.Text;

package body Libfoolang.Implementation.Extensions is

   -------------------------
   -- Foo_Node_P_Get_Sloc --
   -------------------------

   function Foo_Node_P_Get_Sloc
     (Node : Bare_Foo_Node; Line : Integer; Col : Integer)
      return Source_Location is
   begin
      return Source_Location'(Line_Number (Line), Column_Number (Col));
   end Foo_Node_P_Get_Sloc;

   -----------------------------------
   -- Foo_Node_P_Get_Line_From_Sloc --
   -----------------------------------

   function Foo_Node_P_Get_Line_From_Sloc
     (Node : Bare_Foo_Node; Sloc : Source_Location) return Integer is
   begin
      return Integer (Sloc.Line);
   end Foo_Node_P_Get_Line_From_Sloc;

   ----------------------------------
   -- Foo_Node_P_Get_Col_From_Sloc --
   ----------------------------------

   function Foo_Node_P_Get_Col_From_Sloc
     (Node : Bare_Foo_Node; Sloc : Source_Location) return Integer is
   begin
      return Integer (Sloc.Column);
   end Foo_Node_P_Get_Col_From_Sloc;

end Libfoolang.Implementation.Extensions;
