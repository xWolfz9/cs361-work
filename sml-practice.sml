(* WORK FROM SMLExercises.pptx, wasn't sure where to include *)
(* 1. What are the types in SML?
	Basic Types: int, real,bool, string, char, unit
	Tuples: Several values of possibly different types (int * real)
	Lists: Values that have the same type (int list)
	Functions: Written input -> output 
	Type Variables: 'a stands for any type, while ''a stands for any type that can be compared with =
	Datatypes: types you define yourself *)

(* 2. Give expressions or functions of the following types: *)
	(* int * real *)
		(3, 4.5);
	(* (int * real) -> int *)
		fun g(x:int, y:real) = x + floor(y);
			g(3, 4.5);
	(* bool list *)
		[true, false, true];
	(* bool list list*)
		[[true, false], [true], []];

(* 3. What is the type of fun f(x,y) = if x = 3 then 3.0 else y ?
	int * real -> real 
	x = 3 means x is an int, the then branch is 3.0 which is a real, so the branches return real*)
	fun f(x,y) = if x = 3 then 3.0 else y;

	(*This also properly returns int * real -> real; on sosml.org*)
	
(* 4. Write the function fib using pattern matching *)
	fun fib 0 = 0
		| fib 1 = 1
		| fib n = fib(n-1) + fib(n-2);

(* 5. Write a function that adds 5 to all elements of a list without map and with map *)
	(* Without map *)
	fun add5 [] = []
	  | add5 (x::xs) = (x + 5) :: add5 xs;
	  
	(* With map *)
	fun add5map L = map (fn x => x + 5) L;
	
(*The actual SML code work*)

3;
3+2;
Math.sqrt(2.0);
not(true);
true andalso false;

val three = 3;
three;
val five = 3+2;
three + five;

fun double(x) = 2*x;
double(222);

fun max(x:int,y:int,z:int) =
  if ((x>y) andalso (x>z)) then x
  else (if (y>z) then y else z);
max(3,2,2);

fun factorial(x) = if x=0 then 1
  else x*factorial(x-1);
factorial(5);
factorial(10);

fun fib(n) =
  if n=0 orelse n = 1
  then n
  else fib(n-1) + fib(n-2);

fib(24);

fun sum(n) =
  if n = 0 then 0
  else n + sum(n-1);

sum(46340);

fun gcd(m,n):int = if m=n then n
  else if m>n then gcd(m-n,n)
  else gcd(m,n-m);

gcd(12,30);
gcd(1,20);
gcd(126,2357);
gcd(125,56345);

val t1 = (1,2,3);
val t2 = (4,(5.0,6));
val t3 = (7,8.0,"nine");

#1(t1);
#1(t2);
#2(t2);
#2(#2(t2));
#3(t3);

[1,2,3];
[true, false, true];
[[1,2,3],[4,5],[6]];

[];
nil;

hd[1,2,3];
hd[[1,2],[3]];
tl[1,2,3];
tl[[1,2],[3]];
hd;
tl;

5::[];
1::[2,3];
[1,2]::[[3],[4,5,6,7]];

[1,2,3]=[1,2,3];
[1,2]=[2,1];
tl[1] = [];

[1,2,3]=1::[2,3];

fun concat(x,y) = if x=[] then y
  else hd(x)::concat(tl(x),y);

concat([1,2],[3]);
concat([1,2],[3,4,5]);
concat([],[1,2]);
concat([1,2],[]);

concat([],[]);

fun concat([],L) = L
  | concat(h::t,L) = h::concat(t,L);

concat([1,2],[3,4,5]);
concat([],[1,2]);
concat([1,2],[]);

(*new*)

fun length(L) =
  if (L=nil) then 0
  else 1+length(tl(L));
 
length[1,2,3];
length[[5],[4],[3],[2,1]];
length[];
 
fun doubleall(L) =
  if L=[] then []
  else (2*hd(L))::doubleall(tl(L));
 
doubleall[1,3,5,7];
 
fun reverse(L) =
  if L = nil then nil
  else reverse(tl(L)) @ [hd(L)];
 
reverse [1,2,3];
reverse nil;
 
(1,2) = (2,3);
[1, 2] = [1, 2, 3];
[1, 2] <> [1, 2, 3];
 
fun reverse(nil) = nil
  | reverse(x::xs) = reverse(xs) @ [x];
 
reverse [1,2,3];
 
fun fact(0) = 1
  | fact(n) = n*fact(n-1);
 
fact(5);
 
fun reverse(L) =
  if L = nil then nil
  else reverse(tl(L)) @ [hd(L)];
 
fun reverse1(nil) = nil
  | reverse1(x::L) = reverse1(L) @ [x];
 
reverse1 [1.0,2.0,3.0];
 
fun apply(f,L) =
  if (L=[]) then []
  else f(hd(L))::(apply(f,tl(L)));
 
fun square(x) = (x:int)*x;
 
apply(square,[2,3,4]);
 
apply(double,[1,3,5,7]);
 
map;
 
fun f(x) = if x = 0 then 1 else 5;
 
map f [1, 2, 4];

(*New Work*)

fun exp(x,0) = 1
  | exp(x,y) = x * exp(x,y-1);

exp(2,10);

fun exp1 x 0 = 1
  | exp1 x y = x * exp1 x (y-1);

exp1 2 10;

exp1 3;
exp1 10;

val powersOf3 = exp1 3;
powersOf3 4;

val powersOf10 = exp1 10;
powersOf10 3;

datatype Nat = Zero | Suc of Nat;

fun plus n Zero = n
  | plus n (Suc(p)) = Suc(plus n p);

plus (Suc(Zero)) (Suc(Zero));

fun times n Zero = Zero
  | times n (Suc(p)) = plus (times n p) n;

times (Suc(Zero)) (Suc(Zero));

fun natint Zero = 0
  | natint (Suc(n)) = natint(n) + 1;

natint(Suc(Suc(Suc(Zero))));

fun intnat 0 = Zero
  | intnat n = Suc(intnat(n-1));

intnat(3);

datatype 'a BinaryTree = btempty
  | bt of 'a * 'a BinaryTree * 'a BinaryTree;

val Tree = bt(2,btempty,
             bt(3,btempty,
                bt(7,bt(6,bt(5,btempty,btempty),
                          btempty),
                     bt(8,btempty,btempty))
             )
           );

fun lookup(btempty,_) = false
  | lookup(bt(root:int,left,right),x:int) =
      if (x = root) then true
      else (if (x <= root) then lookup(left,x)
            else lookup(right,x));

lookup(Tree,6);
lookup(Tree,1);
lookup(Tree,9);
lookup(Tree,8);
lookup(btempty,6);

fun inorder(btempty) = []
  | inorder(bt(root:'a,left,right)) =
      inorder(left) @ (root :: inorder(right));

fun preorder(btempty) = []
  | preorder(bt(root:'a,left,right)) =
      root :: (preorder(left) @ preorder(right));

fun postorder(btempty) = []
  | postorder(bt(root:'a,left,right)) =
      (postorder(left) @ postorder(right)) @ (root :: []);

val Expression =
  bt("+",
     bt("*",
        bt("+",
           bt("2",btempty,btempty),
           bt("5",btempty,btempty) ),
        bt("*",
           bt("3",btempty,btempty),
           bt("4",btempty,btempty) ) ),
     bt("*",
        bt("1",btempty,btempty),
        bt("6",btempty,btempty) ) );

inorder(Expression);
preorder(Expression);
postorder(Expression);

fun left_subtree btempty = btempty
  | left_subtree(bt(_,left,_)) = left;

fun right_subtree btempty = btempty
  | right_subtree(bt(_,_,right)) = right;

exception label_has_nil_argument;

fun label btempty = raise label_has_nil_argument
  | label(bt(value,_,_)) = value;

val Tree1 = bt(3,btempty,btempty);
val Tree2 = bt(5,bt(1,btempty,btempty),btempty);
val Tree3 = bt(7,bt(4,btempty,btempty),
               bt(12,btempty,btempty));
val Tree4 = bt("*",
               bt("/",
                  bt("-",bt("7",btempty,btempty),
                         bt("a",btempty,btempty) ),
                  bt("5",btempty,btempty) ),
               bt("exp",
                  bt("+",bt("a",btempty,btempty),
                         bt("b",btempty,btempty) ),
                  bt("3",btempty,btempty) ));

label(Tree);
left_subtree(Tree2);
right_subtree(Tree3);

inorder(Tree);
preorder(Tree);
postorder(Tree);

inorder(Tree4);