#lang racket

;; Bonjour, voici la 1e partie de votre DM Racket 2025 qui vous conduit sur une écriture purement
;; fonctionnelle du Jeu de la Vie (Conway 1970, cf. https://fr.wikipedia.org/wiki/Jeu_de_la_vie ),
;; en utilisant des ensembles.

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
;; Un univers sera donc ici l'ensemble des coordonnées des cellules vivantes.
;; Pour les coordonnées, le plus propre consisterait à utiliser une structure avec deux champs x et y.
;; Les structures sont très simples à utiliser en Racket, mais on va encore simplifier ici
;; en utilisant des listes de deux éléments : (x y).
;; En effet, la liste est une structure de données omni-présente en Racket,
;; et de nombreuses fonctions existantes travaillent sur les listes.

;; 1. Par exemple, on peut facilement additionner les éléments de deux listes deux à deux,
;; ce qui permettrait de calculer les coordonnées d'une cellule voisine en sommant avec une liste (dx dy).
;; Ecrire une petite fonction add qui renvoie la liste des deux coordonnées obtenues en sommant les deux listes
;; données en argument deux à deux... I.e (add (list 1 1) (list -1 1)) doit renvoyer '(0 2)
;; Indication: utilisez de préférence une fonction d'ordre supérieur...

(define (add l1 l2)
  (map + l1 l2))

;; Les lignes qui suivent sont des tests unitaires pour vérifier votre fonction.

(require rackunit)
(when add ;; les tests ci-dessous ne sont effectués que si add est défini autrement que par la valeur false.
  (check-true   (procedure? add))
  (check-equal? (procedure-arity add) 2)
  (check-equal? (add '(1 1) '(-1 1))  '(0 2)))

;; 2. On pourra utiliser (set (list 0 0) (list -1 0) (list 1 0)) pour définir un
;; univers ne contenant que 3 cellules adjacentes.
;; Ou par exemple (list->set '((0 0)(-1 0)(1 0))) qui fabrique le même ensemble à partir d'une liste

;; Définir une fonction alive? qui teste si une cellule (définie par sa liste de deux coordonnées)
;; est présente dans un ensemble de cellules. (alive? universe cell) doit renvoyer la valeur de vérité
;; indiquant si la cellule est présente dans l'ensemble. Ne cherchez pas à écrire la fonction,
;; il y a déjà une fonction set-member? dans la bibliothèque, cf §4.19 du manuel de référence Racket.
;; Il suffit alors de définir alive? comme étant la fonction existante set-member?
;; Définissez alive? comme si c'était une valeur fonctionnelle, sans mentionner les paramètres (qui
;; seront les mêmes que ceux de set-member).

(define alive? set-member?)

(when alive?  ;; Les tests ci-dessous ne sont effectués que si alive? n'est plus défini comme la valeur #f.
  (check-true   (procedure? alive?))
  (check-equal? alive? set-member?) ; divulgâchage...
  )

;; fonctionnement de set-member? :
;; (set-member? (set '(1 2) '(3 4)) '(1 2)) ; renvoie #t
;; (set-member? (set '(1 2) '(3 4)) '(2 1)) ; renvoie #f

;; 3. Pour chercher les coordonnées des cellules situées dans la zone carrée de 9 cellules centrées sur une
;; position donnée, on pourra utiliser la liste des déplacements suivants:
(define deltas   '((0 0)(0 1)(1 1)(1 0)(1 -1)(0 -1)(-1 -1)(-1 0)(-1 1)))

;; Écrire une fonction qui renvoie la liste des coordonnées des 9 cellules centrées sur la position fournie
;; en paramètre. (area pos) doit donc renvoyer une liste de 9 listes...
;; Essayez d'éviter les récursions, pourquoi ne pas chercher une fonction existante de compréhension de liste ?

(define (area pos)
  (map (curryr add pos) deltas))

(when area
  (check-true   (procedure? area))
  (check-equal? (procedure-arity area) 1)
  (check-equal? (area '(2 5))  '((2 5)(2 6)(3 6)(3 5)(3 4)(2 4)(1 4)(1 5)(1 6))))

;; 4. Écrire une fonction (nb-neighbours pos universe) qui compte le nombre de cellules voisines *vivantes*
;; d'une position donnée (le résultat sera donc toujours compris entre 0 et 8).
;; Indication: écrivez une nouvelle version de la fonction alive? à l'intérieur de la fonction nb-neighbours en
;; lui fournissant seulement le paramètre position => une fermeture est faite sur la valeur englobante de
;; universe. C'est une technique souvent utilisée pour fabriquer des prédicats à un paramètre, très pratiques à
;; fournir aux fonctions d'ordre supérieur... et une fonction de comptage générique, ça doit sûrement exister...
;; NB: exploitez le fait que la liste des voisins potentiels ne peut comporter le premier élément renvoyé par area.

(define (nb-neighbours pos universe)

  (define (loop lst acc) ; boucle recursive
    (cond

      [(empty? lst) acc] ; si la liste est vide on renvoie le compteur

      ; si la cellule n'est pas en position centrale et qu'elle est vivante
      [(and    (not (equal? (first lst) pos))   (alive? universe (first lst))) 

        (loop (rest lst) (+ acc 1))] ; on incremente le compteur

      [else (loop (rest lst) acc)] ; sinon on incremente pas le compteur
       
    ))

  (loop (area pos) 0)) ; appel de la fonction loop avec la liste des voisins (obtenus avec area) et le compteur initialisé à 0

(when nb-neighbours
  (check-true   (procedure? nb-neighbours))
  (check-equal? (procedure-arity nb-neighbours) 2)
  (define univ  (list->set '((1 0)(1 1)(0 1)(1 2)(2 2))))
  (check-equal? (nb-neighbours '(0 0) univ) 3)
  (check-equal? (nb-neighbours '(1 0) univ) 2)
  (check-equal? (nb-neighbours '(1 1) univ) 4)
  (check-equal? (nb-neighbours '(2 1) univ) 4))

;; 5. Écrire une fonction (expansed-area universe) qui renvoie un univers "expansé" à partir de l'univers fourni.
;; Cet ensemble est l'union de toutes les petites aires (area) entourant les cellules vivantes de l'univers initial.
;;
;; Indication: vous aurez sans doute à passer temporairement par des listes, vu que set-map renvoie une liste...

(define (expansed-area universe)

  ; definition d'une sous fonction qui renvoie l'ensemble des positions (avec doublons)
  (define total_area
    (foldr append '() ; fusionne les listes obtenues par set-map
      (set-map universe area) ; on applique area à chaque cellule de l'univers et on les met dans une liste
    )) 

  (list->set total_area)) ; on renvoie un ensemble à partir de la liste obtenue (enlève les doublons)

(when expansed-area
  (check-true   (procedure? expansed-area))
  (check-equal? (procedure-arity expansed-area) 1)
  (define univ0 (set (list 1 1)(list 3 1)))
  (define univ1 (for*/set ([i 5][j 3]) (list i j)))
  (check-equal? (expansed-area univ0) univ1))

;; 6. Écrire une fonction (will-exist? pos universe) qui renvoie un booléen indiquant si la position spécifiée
;; contiendra une cellule vivante à la génération suivante de l'univers. Il faut donc appliquer les règles
;; du Jeu de la Vie : une cellule vivante précédemment ne survivra que si elle a 2 ou 3 voisines, tandis qu'un
;; emplacement vide accueillera la naissance d'une nouvelle cellule si l'emplacement avait 3 cellules vivantes voisines
;;
;; Indication: à nouveau, intégrez des versions remaniées de définitions précédentes pour exploiter le fait
;; qu'à l'intérieur de cette fonction will-exist?, la position et l'univers sont constants :
;; nb-neighbours peut devenir une valeur plutôt qu'une fonction.

(define (will-exist? pos universe)
  
  (define n ; la variable n contiendra le nombre de voisins vivants
    (length
     (filter ; garde que les cellules vivantes
      (lambda (d) (alive? universe (add pos d))) 
      '((0 1) (1 1) (1 0) (1 -1) (0 -1) (-1 -1) (-1 0) (-1 1))))) ; les 8 voisins (sans le centre)

  ; application des règles du Jeu de la Vie
  (cond
    ; si la cellule est vivante et a 2 ou 3 voisins vivants
    [(alive? universe pos) (or (= n 2) (= n 3))]

    ; si la cellule est morte et a 3 voisins vivants
    [else (= n 3)]))


(when will-exist?
  (check-true   (procedure? will-exist?))
  (check-equal? (procedure-arity will-exist?) 2)
  (define univ  (list->set '((1 0)(1 1)(0 1)(1 2)(2 2))))
  (check-true   (will-exist? '(0 0) univ))
  (check-true   (will-exist? '(1 0) univ))
  (check-false  (will-exist? '(1 1) univ))
  (check-false  (will-exist? '(2 1) univ)))
  
;; 7. Écrire enfin la fonction (evolve universe) qui renvoie la nouvelle génération de l'univers fourni en paramètre.
;; 
;; Indication: bien-sûr, les cellules vivantes dans la nouvelle génération ne peuvent se trouver que dans l'univers
;; expansé, et vous pouvez intégrer une version à un argument de votre prédicat précédent pour l'utiliser dans evolve

(define (evolve universe)
  
  (define (will-survive? pos) ; reecriture de will-exist? pour ne pas avoir à passer l'univers 
    (will-exist? pos universe))

  (define expanded (expansed-area universe)) ; l'univers expansé est stocké dans expanded

  (define survivors
    (filter will-survive? (set->list expanded))) ; on filtre les cellules vivantes de l'univers expansé

  (list->set survivors)) ; on convertit la liste résultante en ensemble

(when evolve
  (check-true   (procedure? evolve))
  (check-equal? (procedure-arity evolve) 1)
  (define univ0 (list->set '((1 0)(1 1)(0 1)(1 2)(2 2))))
  (define univ1 (set '(0 0) '(0 2) '(1 2) '(2 2) '(0 1) '(1 0)))
  (check-equal? (evolve univ0) univ1))


;; 8. Écrire une petite fonction ^ qui compose une fonction (à un argument) avec elle-même,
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


;; c'est fini pour la partie 1, les lignes suivantes affichent la 150e evolution
;; du pentomino F, on voit trois voyageurs qui partent pour l'infini et au delà...
(define pentomino-f (set '(1 0) '(2 0) '(0 1) '(1 1) '(1 2)))
(require plot)

(when (and evolve ^)
  (plot (points ((evolve . ^ . 150) pentomino-f))))

