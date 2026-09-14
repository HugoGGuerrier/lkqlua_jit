package Libfoolang.Implementation.Extensions is

   function Foo_Node_P_Get_Sloc
     (Node : Bare_Foo_Node; Line : Integer; Col : Integer)
      return Source_Location;

   function Foo_Node_P_Get_Line_From_Sloc
     (Node : Bare_Foo_Node; Sloc : Source_Location) return Integer;

   function Foo_Node_P_Get_Col_From_Sloc
     (Node : Bare_Foo_Node; Sloc : Source_Location) return Integer;

end Libfoolang.Implementation.Extensions;
