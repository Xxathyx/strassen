type matrix = int array array;;

(*Question 1*)

let mult (m1:matrix) (m2:matrix) =
  
  let n = Array.length m1 in
  let resultat = Array.make_matrix n n 0 in
  
  for i = 0 to n-1 do
    for j = 0 to n-1 do
      let sum = ref 0 in
      for k = 0 to n-1 do
        sum := !sum + m1.(i).(k)*m2.(k).(j);
      done;
      resultat.(i).(j)<-(!sum);
    done;
  done;
  (resultat:matrix)
;;  

(*Question 2 : Soit (M1,M2) deux matrices carrées de taille n, l'analyse du programme et de ses
  trois boucles imbriquées donne une complexité quadratique en O(n^3). Ce qui n'est pas bon.*)

(*Question 3 : en partant dans l'autre sens de la forme p1 + p2 - p4 + p6, en developpant on trouve :
  
p1 + p2 - p4 + p6 = (b - d)(g + h) + (a + d)(e + h) - (a + b)h + d(g - e)
p1 + p2 - p4 + p6 = bg + bh - dg -dh + ae + ah + de + dh - ah -bh + dg -de
p1 + p2 - p4 + p6 = bg + ae
    
On retrouve bien le résultat classique du premier coefficient de la matrice.
  
  a) Pour deux matrices 2x2 :
    
    p1 + p2 - p4 + p6 : 12 multiplications
    p4 + p5 : 4 multiplications
    p6 + p7 : 4 multiplications
    p2 - p3 + p5 + p7 : 12 multiplications
    
    Ainsi un total de 30 multiplications.
  
  b) Avec la méthode naïve pour une matrice 2x2 on trouve 8 multiplications, soit presque 4 fois moins,
ce qui est cohérent car la matrice est petite : n = 2.*)

(*Question 4 :
  
  a) On pose C(n) la complexité en multiplication de la méthode de Strassen :
  
     - Décomposer la matrice en 4 blocs de même taille : O(4n^2), donc en O(n^2) en raison de la double boucle,
     - Calculer les 7 matrices blocs p1,...,p7 en faisant des appels récursifs : 7C(n/4),
     - Les recombiner pour obtenir la matrice résultat : O(4n^2), donc en O(n^2) en raison de la double boucle,
       
     Ainsi la relation cherchée est : C(n) = 7C(n/4) + O(n^2), on peut borner cette complexité : elle est plus qu'en
     O(n^2) mais moins qu'en O(n^3). On pose n=2^k et on passe en log.
    
  b)*)

(*i. Addition de matrices :*)

let sum (a:matrix) (b:matrix) =
  
  let n = Array.length a in
  let resultat = Array.make_matrix n n 0 in
  
  for i = 0 to n-1 do
    for j = 0 to n-1 do
      resultat.(i).(j) <- a.(i).(j) + b.(i).(j);
    done;
  done;
  (resultat:matrix)
;;

(*ii. Soustraction de matrices :*) 

let minus (a:matrix) (b:matrix) =
  
  let n = Array.length a in
  let resultat = Array.make_matrix n n 0 in
  
  for i = 0 to n-1 do
    for j = 0 to n-1 do
      resultat.(i).(j) <- a.(i).(j) - b.(i).(j);
    done;
  done;
  (resultat:matrix)
;;

(*iii. Décompose une matrice de taille nxn avec n = 2^k pour k>=2 en 4 matrices blocs de mêmes tailles.
  
  Principe : on créer 4 matrices carrées de taille chacune n/2 : m1,m2,m3,m4, puis on créer m : un tableau
  de matrice contenant les 4 matrices précédentes, ainsi on peut facilement accéder à chacune des 4 matrices
  en incrémentant à chaque fois k : 0=<k=<3, cela permet d'éviter d'avoir 4 boucles séparées. Puis on joue
  sur le quadrillage en quatre de la matrice avec k qui multiplie np(=n/2) pour passer au prochain quadrillage,
  l'initialisation des indices (i,j) en kx(np-1) permet de ne pas compter les cases précédentes lors du
  remplissement de sous-matrice différentes.*)

let decoupe (a:matrix) =
  
  let n = Array.length a in 
  let np = (n/2) in
  
  let m1 = Array.make_matrix np np 0 and m2 = Array.make_matrix np np 0 and
    m3 = Array.make_matrix np np 0 and m4 = Array.make_matrix np np 0 in
  
  (*let m = [|m1;m2;m3;m4|] in *)
    
  for i = 0 to np-1 do
    for j = 0 to np-1 do
      m1.(i).(j) <- a.(i).(j);
    done;
  done; 
  for i = np to (2*np)-1 do
    for j = 0 to np-1 do
      m2.(i-np).(j) <- a.(i).(j);
    done;
  done; 
  for i = 0 to np-1 do
    for j = np to (2*np)-1 do
      m3.(i).(j-np) <- a.(i).(j);
    done;
  done; 
  for i = np to (2*np)-1 do
    for j = np to (2*np)-1 do
      m4.(i-np).(j-np) <- a.(i).(j);
    done;
  done;
  
  (*for k = 0 to 3 do
     for i = k*(np-1) to (k+1)*(np)-1 do
       for j = k*(np-1) to (k+1)*(np)-1 do
         m.(k).(i-(k*(np-1))).(j-(k*(np-1))) <- a.(i).(j); (*Si l'on ne retire pas la quantité (k*(np-1)) aux indices (i,j) à m.(k).(i).(j), on aura (i,j) trop grand pour m1,m2,m3,m4, or on veut rester dans l'intervalle [0,np].*)
       done;
     done;
   done;*)
  (m1:matrix), (m2:matrix), (m3:matrix), (m4:matrix)
;;

(*iv. Assemble une matrice à partir de plus petites matrices chacune de taille np, la taille de la matrice assemblée est n=4np.
  
  Principe : on inverse le principe précédent.*)

let assemble ((a:matrix), (b:matrix), (c:matrix), (d:matrix)) =
  
  let np = Array.length a in
  let n = 2*np in
  
  (*let m = [|a;b;c;d|] in *)
  
  let assemblee = Array.make_matrix n n 0 in
  
  for i = 0 to np-1 do
    for j = 0 to np-1 do
      assemblee.(i).(j) <- a.(i).(j);
    done;
  done; 
  for i = np to (2*np)-1 do
    for j = 0 to np-1 do
      assemblee.(i).(j) <- b.(i-np).(j);
    done;
  done; 
  for i = 0 to np-1 do
    for j = np to (2*np)-1 do
      assemblee.(i).(j) <- c.(i).(j-np);
    done;
  done; 
  for i = np to (2*np)-1 do
    for j = np to (2*np)-1 do
      assemblee.(i).(j) <- d.(i-np).(j-np);
    done;
  done;
  
  (*
    for k = 0 to 3 do
      for i = k*(np-1) to (k+1)*(np-1) do
        for j = k*(np-1) to (k+1)*(np-1) do
          assemblee.(i).(j) <- m.(k).(i-(k*(np-1))).(j-(k*(np-1))); (*Idem, voir que la remarque précédente.*)
        done;
      done;
    done;*)
  (assemblee:matrix)
;; 

(*v. Multiplie deux matrices de mêmes tailles nxn avec n=2^k pour k>=2 selon le procédé de Strassen.
  
  Principe : Dans le cas avec k<=2 i.e n<=4, il vaut mieux pendre la fonction de multiplication naïve bien plus avantageuse que la méthode
  de Strassen, voir la question 3) ou encore la remarque donnée. En revanche si k>2 i.e n>4, on utilise la méthode récursive de Strassen :
  on peut toujours se ramener au cas où a,b,c,d,e,f,g,h sont des matrices de matrices, on va alors split indéfiniment ces dernières jusqu'à
  arriver au cas ou k<=2. Finalement on assemble toutes les autres petites matrices pour former la plus grande.*)

let rec prod m1 m2 =
  
  let n = Array.length m1 in 
  
  if n<=4 then mult m1 m2 else (
    
    let (a,b,c,d) = decoupe m1 in
    let (e,f,g,h) = decoupe m2 in
    
    let p1 = prod (minus b d) (sum g h) and p2 = prod (sum a d) (sum e h) and p3 = prod (minus a c) (sum e f) and
      p4 = prod (sum a b) h and p5 = prod a (minus f h) and p6 = prod d (minus g e) and p7 = prod (sum c d) e in
    
    let a11 = minus (sum (sum p1 p2) p6) p4 and a12 = sum p4 p5 and a21 = sum p6 p7 and a22 = minus (sum (sum p2 p3) p7) p3 in 
    assemble (a11, a12, a21, a22))
;;

(*Permet de tester de découpage/recoupage d'une matrice*)

let dec = decoupe [|[|0;1;2;3;4;5;6;7|];
                    [|8;9;10;11;12;13;14;15|];
                    [|16;17;18;19;20;21;22;23|];
                    [|24;25;26;27;28;29;30;31|];
                    [|32;33;34;35;36;37;38;39|];
                    [|40;41;42;43;44;45;46;47|];
                    [|48;49;50;51;52;53;54;55|];
                    [|56;57;58;59;60;61;62;63|]|] in assemble dec;; 

(*Permet de tester le produit pour une petite matrice*)

let m = [|[|0;1;2;3|]; [|4; 5; 6; 7|]; [|8; 9; 10; 11|]; [|12; 13; 14; 15|]|] in prod m m;;

(*Permet de tester le produit pour une grande matrice*) 

let grande = [|[|0;1;2;3;4;5;6;7|];
               [|8;9;10;11;12;13;14;15|];
               [|16;17;18;19;20;21;22;23|];
               [|24;25;26;27;28;29;30;31|];
               [|32;33;34;35;36;37;38;39|];
               [|40;41;42;43;44;45;46;47|];
               [|48;49;50;51;52;53;54;55|];
               [|56;57;58;59;60;61;62;63|]|] in prod grande grande;; 