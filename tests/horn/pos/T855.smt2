(var $k3 (int))
(constraint
 (forall ((a2 int) ((true)))
  (and
   ($k3 a2)
   (forall ((a3 int) ($k3 a3))
     (tag ((= a3 a2)) "0")))))
