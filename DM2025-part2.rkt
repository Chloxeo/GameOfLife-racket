#lang racket

;; Bonjour, voici la 2e partie de votre DM Racket 2025 qui vous conduit sur une écriture purement
;; fonctionnelle du Jeu de la Vie (Conway 1970, cf. https://fr.wikipedia.org/wiki/Jeu_de_la_vie ),
;; en calculant des grilles représentant l'univers fini.
;;
;; NB: modifiez ce fichier source Racket en écrivant directement vos définitions dedans...
;; Normalement, au fur et à mesure que vous écrivez les définitions, les tests unitaires présents
;; dans le fichier se débloquent pour tester ce que vous avez écrit...
;; Commencez tout de suite par cliquer sur le menu 'Check Syntax' en haut à droite, puis promenez
;; votre souris sur les symbôles... De manière régulière, lancez 'Run' (F5) aussi pour exécuter
;; les tests unitaires...
;;
;; NB2: les commentaires Racket démarrent par un point virgule et se terminent à la fin de la ligne.
;; En écrivant deux point-virgules au lieu d'un, cela permet d'être sûr que lorsqu'on décommente
;; toute une suite de lignes mélangeant lignes de code et lignes de commentaires, les commentaires
;; resteront bien précédés d'un point-virgule...

;; Important : N'UTILISEZ PAS la commande "Comment out with a Box" de DrRacket, elle ferait basculer
;; votre fichier dans un format différent.
;;
;; NB3: toutes mes excuses si vous trouvez que le devoir est trop dirigé... Cela permet d'avoir des
;; tests unitaires déjà écrits pour chacune des fonctions élémentaires. Et cela prolonge le cours en
;; me permettant de vous présenter quelques fonctions intéressantes des bibliothèques Racket, et en
;; vous incitant à tester différents styles de programmation...
;;
;;*************************************************************************************************
;;
;; L'univers est donc représenté ici par une grille carrée que l'on va traiter comme une espèce de tore,
;; la première et la dernière colonne seront considérées comme voisines, ainsi que la première et la
;; dernière ligne...
;; Une structure de données de type tableau existe dans la bibliothèque mathématique (math/array), et
;; il y a aussi une structure de type matrice (math/matrix) avec des fonctions déjà écrites pour toute
;; l'algèbre linéaire, mais nous allons ici utiliser une structure de données plus élémentaire: les
;; vecteurs (vector, cf. Racket Reference §4.12).
;; L'univers NxN sera alors ici un vecteur de N vecteurs, eux-mêmes des vecteurs de N booléens,
;; true indiquant une cellule vivante, false indiquant l'absence de cellule.


;; 1. Définir une fonction size qui renvoie la taille (N) d'un univers NxN. Faîtes en sorte que
;; size soit simplement un synonyme d'une fonction existante qui donne la longueur d'un vecteur,
;; pas une nouvelle fonction qui appelle la fonction existant en bibliothèque...

(define size vector-length) ; pas sure que ce soit ça qu'il faille faire ...

;; Les lignes qui suivent sont des tests unitaires pour vérifier votre fonction.

(require rackunit)
(when size  ; ;; Les tests ci-dessous ne sont effectués que si size n'est plus défini comme la valeur #f.
  (check-true   (procedure? size))
  (check-equal? (procedure-arity size) 1)
  (check-equal? (size (vector 1 2 3)) 3)
  (check-equal? (size (vector-immutable 4 5 6)) 3)
  (check-equal? (size (make-vector 10)) 10)
  (check-equal? (size (make-vector 10 (make-vector 20))) 10) ; attention, c'est un vecteur de 10 fois le même vecteur de 20
  (check-equal? (size (build-vector 10 identity)) 10)
  (check-equal? (size (build-vector 6 make-vector)) 6) ; tiens, un triangle
  (check-equal? size vector-length) ; oups, divulgâchage
)

;; 2. Définir une fonction alive? qui prend en paramètre un univers, un indice x et un indice y
;; (alive? univ x y). La fonction doit simplement renvoyer la valeur booléenne présente dans
;; l'univers, aux indices spécifiés.
;; NB.: par pitié, n'écrivez pas une expression (if bool true false)...

(define (alive? universe x y)
  (vector-ref (vector-ref universe y) x)) ; vector-ref est une fonction qui renvoie la valeur d'un vecteur à un indice donné

(when alive?
  (define univ  (vector (vector false true) (vector false false)))
  (check-true   (procedure? alive?))
  (check-equal? (procedure-arity alive?) 3)
  (check-true   (alive? univ 1 0))
  (check-false  (alive? univ 0 1))) 

;; 3. Définir une fonction (make-universe N list-coords) qui renvoie un univers de taille NxN,
;; vide de cellules, sauf aux coordonnées données par la liste donnée en 2e paramètre.
;; Par exemple, (make-universe 100 '((1 0)(2 1)(2 2)(1 2)(0 2))) doit créer un univers de
;; taille 100x100 avec seulement 5 cellules vivantes dedans (un voyageur).
;; Indication:
;; * une définition de fonction peut elle-même contenir d'autres définitions, par exemple
;; une fonction qui renvoie true si les coordonnées (x y) font partie d'une liste de coordonnées.
;; (attention, member ne renvoie pas true mais une liste, testez si le résultat n'est pas false)
;; * utilisez la fonction build-vector de Racket, il y a deux petits exemples dans les tests de
;; la question 1
;; * si vous n'utilisez pas de lambda, pensez à écrire des fermetures (closures), c'est pratique...

(define (make-universe N list-coords)

  ; fonction qui renvoie true si les coordonnées (x y) font partie de la liste
  (define (is-alive? x y)
    (not (false? (member (list x y) list-coords))))

  ; On construit un vecteur de N éléments, chacun étant un vecteur de N éléments (NxN)
  (build-vector N ; colonnes
    (lambda (y)
      (build-vector N ; lignes
        (lambda (x)
          (is-alive? x y))))))

(when make-universe
  (define univ  (vector (vector false true) (vector false true)))
  (check-true   (procedure? make-universe))
  (check-equal? (procedure-arity make-universe) 2)
  (check-equal? (make-universe 2 '((1 0)(1 1))) univ))


;; 4. Il va maintenant falloir définir une fonction neighbours-count qui compte le nombre
;; de cellules voisines vivantes autour d'une position donnée. Les 3 paramètres sont dans
;; l'ordre un univers de cellules, et les indices x et y : (neigbours-count univ x y)
;; Indications:
;; * Une définition de fonction peut elle-même contenir d'autres définitions;
;;   puisque l'univers est "torique", profitez en pour définir un modulo-add qui calcule
;;   l'addition de deux entiers modulo la taille (size) de l'univers.
;;   NB: la fonction modulo est un vrai modulo mathématique en Racket, contrairement à C.
;; * Essayez plusieurs écritures et ne gardez que celle que vous trouvez la plus lisible :
;; 4.1: spaghetti de récursivités
;; 4.2: composition un peu cryptique de fonctions d'ordre supérieur
;; 4.3: boucle (multiple) de compréhension
;; 4.4: pas trouvé la boucle de compréhension ultime ? fabriquez la votre (define-syntax)

(define (neighbours-count universe x y)
  
  (define N (size universe)) ; taille de l'univers
  
  (define (modulo-add a b) ; addition modulo N
    (modulo (+ a b) N)) ; un vrai modulo finalement
  
  ; on reprend la liste des coords des voisins d'une cellule en (x,y)
  (  define deltas '((0 1) (1 1) (1 0) (1 -1) (0 -1) (-1 -1) (-1 0) (-1 1))  )
  
  ; Compte les cellules vivantes parmi les voisines
  (define (count-living)
    (foldl
      (lambda (delta acc)

        (define dx (car delta)) ; selectionne le premier élément du "tuple"
        (define dy (cadr delta)) ; deuxième élément 

        ; si la cellule en position (x+dx, y+dy) est vivante
        (if (alive? universe (modulo-add x dx) (modulo-add y dy))
            (+ acc 1) ; on ajoute 1 à l'accumulateur
            acc)) ; sinon non
    0
    deltas))

  (count-living))


(when neighbours-count
  (define (live? char)          (equal? char #\O))
  (define (string->vect s)      (list->vector (map live? (string->list s))))
  (define (make-univ . strings) (vector-map string->vect (apply vector strings)))
  (define univ  (make-univ ".OO."
                           "O.OO"
                           "O..O"
                           "OOOO"))
  (check-true   (procedure? neighbours-count))
  (check-equal? (procedure-arity neighbours-count) 3)
  (check-equal? (neighbours-count univ 1 1) 5)
  (check-equal? (neighbours-count univ 1 2) 6)
  (check-equal? (neighbours-count univ 2 1) 4)
  (check-equal? (neighbours-count univ 2 2) 6)
  (check-equal? (neighbours-count univ 3 1) 5)
  (check-equal? (neighbours-count univ 3 2) 7)
  (check-equal? (neighbours-count univ 3 3) 5)
  (check-equal? (neighbours-count univ 0 0) 6)
  (check-equal? (neighbours-count univ 0 1) 4)
)

;; 5. Il ne reste plus qu'à écrire une fonction next-gen qui calcule un nouvel
;; univers à partir d'un univers fourni en paramètre, en respectant les
;; règles du Jeu de la Vie :
;; - une cellule vivante ne reste que si elle a deux ou trois voisines
;; - une nouvelle cellule naît à un emplacement vide entouré de 3 cellules
;; vivantes.
;; Là encore, privilégiez les boucles de compréhension pour écrire la
;; fonction le plus simplement possible...
  
(define (next-gen universe)

  (define N (vector-length universe)) ; toujours la taille de l'univers

  (build-vector N ; colonnes
    (lambda (y)
      (build-vector N ; lignes
        (lambda (x)

          (let* (
                (is-alive (alive? universe x y)) ; is alive sera une variable (bool) locale
                (n (neighbours-count universe x y)) ; pareil pour n (int)
                )

            (cond
              ; si la cellule est vivante et a 2 ou 3 voisins
              ((and is-alive (or (= n 2) (= n 3))) 
                #t) ; elle survit

              ; si elle est DCD et qu'elle a 3 voisinous
              ((and (not is-alive) (= n 3)) 
                #t) ; elle nait

              (else #f))) ; sinon elle meurt ou reste morte :(
        )))))                       


(when next-gen
  (define (live? char)          (equal? char #\O))
  (define (string->vect s)      (list->vector (map live? (string->list s))))
  (define (make-univ . strings) (vector-map string->vect (apply vector strings)))
  (define gen0  (make-univ "....."
                           "O.O.."
                           "O.O.."
                           "OOO.."
                           "....."))   
  (define gen1  (make-univ "....."
                           "....."
                           "O.OOO"
                           "O.O.."
                           ".O..."))   
  (define gen2  (make-univ "....."
                           "...OO"
                           "O.OOO"
                           "O.O.."
                           ".O..."))   
  (check-true   (procedure? next-gen))
  (check-equal? (procedure-arity next-gen) 1)
  (check-equal? (next-gen gen0) gen1)
  (check-equal? (next-gen gen1) gen2))

;; 6. Écrire une petite fonction ^ qui compose une fonction (à un argument) avec elle-même,
;; n fois, vous pourrez ensuite l'utiliser en notation préfixée : (^ f n),
;; ou en notation infixée : (f . ^ . n)
;; Si n vaut zéro, le résultat est la fonction identité.

(define (^ f n)
  (if (= n 0)
      identity ; si n=0, renvoie la fonction identité
      (lambda (x) (f ((^ f (- n 1)) x))))) ; sinon, renvoie la fonction f appliquée à la fonction f n-1

(when ^
  (check-true   (procedure? ^))
  (check-equal? (procedure-arity ^) 2)
  (check-equal? (^ add1 0) identity)
  (check-equal? ((^ add1 1) 42) 43)
  (check-equal? ((^ add1 10) 42) 52))

;; C'est déjà fini !
;; si dessous une utilisation des color-fields de plot pour afficher les univers
(require plot) ; une bibliothèque Racket pour afficher des graphiques

(define (draw-universe universe)
  (define (get-color x y) (if (alive? universe x y) "black" "white"))
  (plot (color-field get-color
                     -0.5 (- (size universe) 0.5)
                     -0.5 (- (size universe) 0.5)
                     #:samples (size universe))))

(when (and size alive? make-universe neighbours-count next-gen ^)
  (define universe (make-universe 60 '((29 29)(31 29)(29 30)(31 30)(29 31)(30 31)(31 31))))
  (display "Generation 110 of U:")
  (draw-universe ((next-gen . ^ . 110) universe)))

;; Optionnel: si à la question 4 vous avez utilisé un for*/sum pour compter les voisins,
;; pourquoi ne pas améliorer la lisibilité en définissant votre propre syntaxe for*/count ?
;; Il suffit de remplacer un (for*/count (for-clause ...) body-or-break ... boolean-expression)
;; par un for*/sum... Essayez, vous verrez, Racket c'est chouette !
