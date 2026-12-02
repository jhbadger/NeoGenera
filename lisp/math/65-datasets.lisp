;;;; 65-datasets.lisp -- classic small datasets, built into the world for examples, teaching and testing.
;;;;
;;;; (load-dataset "iris") returns a fresh data frame each time, so changing one never changes the next.  The data are
;;;; kept as CSV text and parsed by READ-CSV's own reader, so missing values ("NA") become NIL just as in a file.
;;;; The values are those of R's `datasets` package; they were checked against R's published summaries (group means
;;;; and standard deviations, correlations and regression coefficients) -- see the dataset tests.

(in-package :cl)

(defvar *datasets* nil
  "The built-in datasets: a list of plists (:name :title :source :description :columns :text), in the order defined.")

(defmacro define-dataset (name title &key source description columns text)
  "Define the built-in dataset NAME (a string).  COLUMNS is a list of (column-name description); TEXT is CSV with a header line."
  `(progn
     (setq *datasets* (append (remove ,name *datasets* :key (lambda (d) (getf d :name)) :test #'string-equal)
                              (list (list :name ,name :title ,title :source ,source :description ,description
                                          :columns ',columns :text ,text))))
     ,name))

(defun %find-dataset (name)
  (let ((key (if (stringp name) name (string-downcase (string name)))))
    (or (find key *datasets* :key (lambda (d) (getf d :name)) :test #'string-equal)
        (error "No dataset named ~A; the datasets are ~{~A~^, ~}" key (list-datasets)))))

(defun list-datasets ()
  "The names of the built-in datasets (see LOAD-DATASET and DESCRIBE-DATASET)."
  (mapcar (lambda (d) (getf d :name)) *datasets*))

(defun load-dataset (name)
  "A fresh data frame holding the built-in dataset NAME (a string or symbol: \"iris\", 'mtcars, :airquality ...).
LIST-DATASETS names them all and DESCRIBE-DATASET tells what the columns mean."
  (let ((d (%find-dataset name)))
    (dframe-from-records (parse-delimited (getf d :text) #\,))))

(defun describe-dataset (name &optional (stream *standard-output*))
  "Print the title, size, source and column descriptions of the built-in dataset NAME."
  (let* ((d (%find-dataset name)) (df (load-dataset name)))
    (format stream "~&~A -- ~A~%~D rows x ~D columns~%~%" (getf d :name) (getf d :title) (df-nrow df) (df-ncol df))
    (when (getf d :description) (format stream "~A~%~%" (getf d :description)))
    (let ((w (reduce #'max (mapcar (lambda (c) (length (first c))) (getf d :columns)) :initial-value 6)))
      (dolist (c (getf d :columns)) (format stream "  ~vA  ~A~%" w (first c) (second c))))
    (when (getf d :source) (format stream "~%Source: ~A~%" (getf d :source))))
  (values))

(defun show-datasets (&optional (stream *standard-output*))
  "Print a table of the built-in datasets: name, size and title."
  (dolist (d *datasets*)
    (let ((df (load-dataset (getf d :name))))
      (format stream "~&  ~12A ~4D x ~2D  ~A~%" (getf d :name) (df-nrow df) (df-ncol df) (getf d :title))))
  (values))

(define-command (show-datasets :documentation "List the built-in datasets (load one with (load-dataset \"name\"))") ()
  (show-datasets))

(define-command (describe-dataset :documentation "Describe a built-in dataset: its columns and source") ((name word :prompt "Dataset"))
  (describe-dataset name))

;;; ---- the data ----------------------------------------------------------------------------------------------------------

(define-dataset "iris" "Edgar Anderson's iris data (Fisher 1936)"
  :source "R. A. Fisher (1936), The use of multiple measurements in taxonomic problems, Annals of Eugenics 7:179-188; measurements by E. Anderson (1935). Values as in R's datasets::iris."
  :description "Sepal and petal length and width, in centimetres, of 50 flowers from each of three species of iris."
  :columns (("Sepal.Length" "sepal length (cm)") ("Sepal.Width" "sepal width (cm)") ("Petal.Length" "petal length (cm)") ("Petal.Width" "petal width (cm)") ("Species" "setosa, versicolor or virginica"))
  :text
"Sepal.Length,Sepal.Width,Petal.Length,Petal.Width,Species
5.1,3.5,1.4,0.2,setosa
4.9,3.0,1.4,0.2,setosa
4.7,3.2,1.3,0.2,setosa
4.6,3.1,1.5,0.2,setosa
5.0,3.6,1.4,0.2,setosa
5.4,3.9,1.7,0.4,setosa
4.6,3.4,1.4,0.3,setosa
5.0,3.4,1.5,0.2,setosa
4.4,2.9,1.4,0.2,setosa
4.9,3.1,1.5,0.1,setosa
5.4,3.7,1.5,0.2,setosa
4.8,3.4,1.6,0.2,setosa
4.8,3.0,1.4,0.1,setosa
4.3,3.0,1.1,0.1,setosa
5.8,4.0,1.2,0.2,setosa
5.7,4.4,1.5,0.4,setosa
5.4,3.9,1.3,0.4,setosa
5.1,3.5,1.4,0.3,setosa
5.7,3.8,1.7,0.3,setosa
5.1,3.8,1.5,0.3,setosa
5.4,3.4,1.7,0.2,setosa
5.1,3.7,1.5,0.4,setosa
4.6,3.6,1.0,0.2,setosa
5.1,3.3,1.7,0.5,setosa
4.8,3.4,1.9,0.2,setosa
5.0,3.0,1.6,0.2,setosa
5.0,3.4,1.6,0.4,setosa
5.2,3.5,1.5,0.2,setosa
5.2,3.4,1.4,0.2,setosa
4.7,3.2,1.6,0.2,setosa
4.8,3.1,1.6,0.2,setosa
5.4,3.4,1.5,0.4,setosa
5.2,4.1,1.5,0.1,setosa
5.5,4.2,1.4,0.2,setosa
4.9,3.1,1.5,0.2,setosa
5.0,3.2,1.2,0.2,setosa
5.5,3.5,1.3,0.2,setosa
4.9,3.6,1.4,0.1,setosa
4.4,3.0,1.3,0.2,setosa
5.1,3.4,1.5,0.2,setosa
5.0,3.5,1.3,0.3,setosa
4.5,2.3,1.3,0.3,setosa
4.4,3.2,1.3,0.2,setosa
5.0,3.5,1.6,0.6,setosa
5.1,3.8,1.9,0.4,setosa
4.8,3.0,1.4,0.3,setosa
5.1,3.8,1.6,0.2,setosa
4.6,3.2,1.4,0.2,setosa
5.3,3.7,1.5,0.2,setosa
5.0,3.3,1.4,0.2,setosa
7.0,3.2,4.7,1.4,versicolor
6.4,3.2,4.5,1.5,versicolor
6.9,3.1,4.9,1.5,versicolor
5.5,2.3,4.0,1.3,versicolor
6.5,2.8,4.6,1.5,versicolor
5.7,2.8,4.5,1.3,versicolor
6.3,3.3,4.7,1.6,versicolor
4.9,2.4,3.3,1.0,versicolor
6.6,2.9,4.6,1.3,versicolor
5.2,2.7,3.9,1.4,versicolor
5.0,2.0,3.5,1.0,versicolor
5.9,3.0,4.2,1.5,versicolor
6.0,2.2,4.0,1.0,versicolor
6.1,2.9,4.7,1.4,versicolor
5.6,2.9,3.6,1.3,versicolor
6.7,3.1,4.4,1.4,versicolor
5.6,3.0,4.5,1.5,versicolor
5.8,2.7,4.1,1.0,versicolor
6.2,2.2,4.5,1.5,versicolor
5.6,2.5,3.9,1.1,versicolor
5.9,3.2,4.8,1.8,versicolor
6.1,2.8,4.0,1.3,versicolor
6.3,2.5,4.9,1.5,versicolor
6.1,2.8,4.7,1.2,versicolor
6.4,2.9,4.3,1.3,versicolor
6.6,3.0,4.4,1.4,versicolor
6.8,2.8,4.8,1.4,versicolor
6.7,3.0,5.0,1.7,versicolor
6.0,2.9,4.5,1.5,versicolor
5.7,2.6,3.5,1.0,versicolor
5.5,2.4,3.8,1.1,versicolor
5.5,2.4,3.7,1.0,versicolor
5.8,2.7,3.9,1.2,versicolor
6.0,2.7,5.1,1.6,versicolor
5.4,3.0,4.5,1.5,versicolor
6.0,3.4,4.5,1.6,versicolor
6.7,3.1,4.7,1.5,versicolor
6.3,2.3,4.4,1.3,versicolor
5.6,3.0,4.1,1.3,versicolor
5.5,2.5,4.0,1.3,versicolor
5.5,2.6,4.4,1.2,versicolor
6.1,3.0,4.6,1.4,versicolor
5.8,2.6,4.0,1.2,versicolor
5.0,2.3,3.3,1.0,versicolor
5.6,2.7,4.2,1.3,versicolor
5.7,3.0,4.2,1.2,versicolor
5.7,2.9,4.2,1.3,versicolor
6.2,2.9,4.3,1.3,versicolor
5.1,2.5,3.0,1.1,versicolor
5.7,2.8,4.1,1.3,versicolor
6.3,3.3,6.0,2.5,virginica
5.8,2.7,5.1,1.9,virginica
7.1,3.0,5.9,2.1,virginica
6.3,2.9,5.6,1.8,virginica
6.5,3.0,5.8,2.2,virginica
7.6,3.0,6.6,2.1,virginica
4.9,2.5,4.5,1.7,virginica
7.3,2.9,6.3,1.8,virginica
6.7,2.5,5.8,1.8,virginica
7.2,3.6,6.1,2.5,virginica
6.5,3.2,5.1,2.0,virginica
6.4,2.7,5.3,1.9,virginica
6.8,3.0,5.5,2.1,virginica
5.7,2.5,5.0,2.0,virginica
5.8,2.8,5.1,2.4,virginica
6.4,3.2,5.3,2.3,virginica
6.5,3.0,5.5,1.8,virginica
7.7,3.8,6.7,2.2,virginica
7.7,2.6,6.9,2.3,virginica
6.0,2.2,5.0,1.5,virginica
6.9,3.2,5.7,2.3,virginica
5.6,2.8,4.9,2.0,virginica
7.7,2.8,6.7,2.0,virginica
6.3,2.7,4.9,1.8,virginica
6.7,3.3,5.7,2.1,virginica
7.2,3.2,6.0,1.8,virginica
6.2,2.8,4.8,1.8,virginica
6.1,3.0,4.9,1.8,virginica
6.4,2.8,5.6,2.1,virginica
7.2,3.0,5.8,1.6,virginica
7.4,2.8,6.1,1.9,virginica
7.9,3.8,6.4,2.0,virginica
6.4,2.8,5.6,2.2,virginica
6.3,2.8,5.1,1.5,virginica
6.1,2.6,5.6,1.4,virginica
7.7,3.0,6.1,2.3,virginica
6.3,3.4,5.6,2.4,virginica
6.4,3.1,5.5,1.8,virginica
6.0,3.0,4.8,1.8,virginica
6.9,3.1,5.4,2.1,virginica
6.7,3.1,5.6,2.4,virginica
6.9,3.1,5.1,2.3,virginica
5.8,2.7,5.1,1.9,virginica
6.8,3.2,5.9,2.3,virginica
6.7,3.3,5.7,2.5,virginica
6.7,3.0,5.2,2.3,virginica
6.3,2.5,5.0,1.9,virginica
6.5,3.0,5.2,2.0,virginica
6.2,3.4,5.4,2.3,virginica
5.9,3.0,5.1,1.8,virginica
")

(define-dataset "mtcars" "Motor Trend car road tests (1974)"
  :source "Henderson and Velleman (1981), Building multiple regression models interactively, Biometrics 37:391-411; data from Motor Trend US magazine, 1974. Values as in R's datasets::mtcars."
  :description "Fuel consumption and ten aspects of design and performance for 32 automobiles (1973-74 models)."
  :columns (("model" "make and model") ("mpg" "miles per US gallon") ("cyl" "number of cylinders") ("disp" "displacement (cubic inches)") ("hp" "gross horsepower") ("drat" "rear axle ratio") ("wt" "weight (1000 lb)") ("qsec" "quarter-mile time (s)") ("vs" "engine: 0 = V-shaped, 1 = straight") ("am" "transmission: 0 = automatic, 1 = manual") ("gear" "number of forward gears") ("carb" "number of carburettors"))
  :text
"model,mpg,cyl,disp,hp,drat,wt,qsec,vs,am,gear,carb
Mazda RX4,21.0,6,160.0,110,3.90,2.620,16.46,0,1,4,4
Mazda RX4 Wag,21.0,6,160.0,110,3.90,2.875,17.02,0,1,4,4
Datsun 710,22.8,4,108.0,93,3.85,2.320,18.61,1,1,4,1
Hornet 4 Drive,21.4,6,258.0,110,3.08,3.215,19.44,1,0,3,1
Hornet Sportabout,18.7,8,360.0,175,3.15,3.440,17.02,0,0,3,2
Valiant,18.1,6,225.0,105,2.76,3.460,20.22,1,0,3,1
Duster 360,14.3,8,360.0,245,3.21,3.570,15.84,0,0,3,4
Merc 240D,24.4,4,146.7,62,3.69,3.190,20.00,1,0,4,2
Merc 230,22.8,4,140.8,95,3.92,3.150,22.90,1,0,4,2
Merc 280,19.2,6,167.6,123,3.92,3.440,18.30,1,0,4,4
Merc 280C,17.8,6,167.6,123,3.92,3.440,18.90,1,0,4,4
Merc 450SE,16.4,8,275.8,180,3.07,4.070,17.40,0,0,3,3
Merc 450SL,17.3,8,275.8,180,3.07,3.730,17.60,0,0,3,3
Merc 450SLC,15.2,8,275.8,180,3.07,3.780,18.00,0,0,3,3
Cadillac Fleetwood,10.4,8,472.0,205,2.93,5.250,17.98,0,0,3,4
Lincoln Continental,10.4,8,460.0,215,3.00,5.424,17.82,0,0,3,4
Chrysler Imperial,14.7,8,440.0,230,3.23,5.345,17.42,0,0,3,4
Fiat 128,32.4,4,78.7,66,4.08,2.200,19.47,1,1,4,1
Honda Civic,30.4,4,75.7,52,4.93,1.615,18.52,1,1,4,2
Toyota Corolla,33.9,4,71.1,65,4.22,1.835,19.90,1,1,4,1
Toyota Corona,21.5,4,120.1,97,3.70,2.465,20.01,1,0,3,1
Dodge Challenger,15.5,8,318.0,150,2.76,3.520,16.87,0,0,3,2
AMC Javelin,15.2,8,304.0,150,3.15,3.435,17.30,0,0,3,2
Camaro Z28,13.3,8,350.0,245,3.73,3.840,15.41,0,0,3,4
Pontiac Firebird,19.2,8,400.0,175,3.08,3.845,17.05,0,0,3,2
Fiat X1-9,27.3,4,79.0,66,4.08,1.935,18.90,1,1,4,1
Porsche 914-2,26.0,4,120.3,91,4.43,2.140,16.70,0,1,5,2
Lotus Europa,30.4,4,95.1,113,3.77,1.513,16.90,1,1,5,2
Ford Pantera L,15.8,8,351.0,264,4.22,3.170,14.50,0,1,5,4
Ferrari Dino,19.7,6,145.0,175,3.62,2.770,15.50,0,1,5,6
Maserati Bora,15.0,8,301.0,335,3.54,3.570,14.60,0,1,5,8
Volvo 142E,21.4,4,121.0,109,4.11,2.780,18.60,1,1,4,2
")

(define-dataset "airquality" "New York air quality measurements (1973)"
  :source "New York State Department of Conservation (ozone) and the National Weather Service (meteorology); Chambers, Cleveland, Kleiner and Tukey (1983), Graphical Methods for Data Analysis. Values as in R's datasets::airquality."
  :description "Daily air quality in New York, May to September 1973. Ozone and Solar.R have missing values (NIL): 37 and 7 of 153."
  :columns (("Ozone" "mean ozone 13:00-15:00 at Roosevelt Island (ppb)") ("Solar.R" "solar radiation 08:00-12:00 at Central Park (langleys)") ("Wind" "mean wind speed 07:00 and 10:00 at LaGuardia (mph)") ("Temp" "maximum daily temperature at LaGuardia (degrees F)") ("Month" "month (5 = May ... 9 = September)") ("Day" "day of the month"))
  :text
"Ozone,Solar.R,Wind,Temp,Month,Day
41,190,7.4,67,5,1
36,118,8.0,72,5,2
12,149,12.6,74,5,3
18,313,11.5,62,5,4
NA,NA,14.3,56,5,5
28,NA,14.9,66,5,6
23,299,8.6,65,5,7
19,99,13.8,59,5,8
8,19,20.1,61,5,9
NA,194,8.6,69,5,10
7,NA,6.9,74,5,11
16,256,9.7,69,5,12
11,290,9.2,66,5,13
14,274,10.9,68,5,14
18,65,13.2,58,5,15
14,334,11.5,64,5,16
34,307,12.0,66,5,17
6,78,18.4,57,5,18
30,322,11.5,68,5,19
11,44,9.7,62,5,20
1,8,9.7,59,5,21
11,320,16.6,73,5,22
4,25,9.7,61,5,23
32,92,12.0,61,5,24
NA,66,16.6,57,5,25
NA,266,14.9,58,5,26
NA,NA,8.0,57,5,27
23,13,12.0,67,5,28
45,252,14.9,81,5,29
115,223,5.7,79,5,30
37,279,7.4,76,5,31
NA,286,8.6,78,6,1
NA,287,9.7,74,6,2
NA,242,16.1,67,6,3
NA,186,9.2,84,6,4
NA,220,8.6,85,6,5
NA,264,14.3,79,6,6
29,127,9.7,82,6,7
NA,273,6.9,87,6,8
71,291,13.8,90,6,9
39,323,11.5,87,6,10
NA,259,10.9,93,6,11
NA,250,9.2,92,6,12
23,148,8.0,82,6,13
NA,332,13.8,80,6,14
NA,322,11.5,79,6,15
21,191,14.9,77,6,16
37,284,20.7,72,6,17
20,37,9.2,65,6,18
12,120,11.5,73,6,19
13,137,10.3,76,6,20
NA,150,6.3,77,6,21
NA,59,1.7,76,6,22
NA,91,4.6,76,6,23
NA,250,6.3,76,6,24
NA,135,8.0,75,6,25
NA,127,8.0,78,6,26
NA,47,10.3,73,6,27
NA,98,11.5,80,6,28
NA,31,14.9,77,6,29
NA,138,8.0,83,6,30
135,269,4.1,84,7,1
49,248,9.2,85,7,2
32,236,9.2,81,7,3
NA,101,10.9,84,7,4
64,175,4.6,83,7,5
40,314,10.9,83,7,6
77,276,5.1,88,7,7
97,267,6.3,92,7,8
97,272,5.7,92,7,9
85,175,7.4,89,7,10
NA,139,8.6,82,7,11
10,264,14.3,73,7,12
27,175,14.9,81,7,13
NA,291,14.9,91,7,14
7,48,14.3,80,7,15
48,260,6.9,81,7,16
35,274,10.3,82,7,17
61,285,6.3,84,7,18
79,187,5.1,87,7,19
63,220,11.5,85,7,20
16,7,6.9,74,7,21
NA,258,9.7,81,7,22
NA,295,11.5,82,7,23
80,294,8.6,86,7,24
108,223,8.0,85,7,25
20,81,8.6,82,7,26
52,82,12.0,86,7,27
82,213,7.4,88,7,28
50,275,7.4,86,7,29
64,253,7.4,83,7,30
59,254,9.2,81,7,31
39,83,6.9,81,8,1
9,24,13.8,81,8,2
16,77,7.4,82,8,3
78,NA,6.9,86,8,4
35,NA,7.4,85,8,5
66,NA,4.6,87,8,6
122,255,4.0,89,8,7
89,229,10.3,90,8,8
110,207,8.0,90,8,9
NA,222,8.6,92,8,10
NA,137,11.5,86,8,11
44,192,11.5,86,8,12
28,273,11.5,82,8,13
65,157,9.7,80,8,14
NA,64,11.5,79,8,15
22,71,10.3,77,8,16
59,51,6.3,79,8,17
23,115,7.4,76,8,18
31,244,10.9,78,8,19
44,190,10.3,78,8,20
21,259,15.5,77,8,21
9,36,14.3,72,8,22
NA,255,12.6,75,8,23
45,212,9.7,79,8,24
168,238,3.4,81,8,25
73,215,8.0,86,8,26
NA,153,5.7,88,8,27
76,203,9.7,97,8,28
118,225,2.3,94,8,29
84,237,6.3,96,8,30
85,188,6.3,94,8,31
96,167,6.9,91,9,1
78,197,5.1,92,9,2
73,183,2.8,93,9,3
91,189,4.6,93,9,4
47,95,7.4,87,9,5
32,92,15.5,84,9,6
20,252,10.9,80,9,7
23,220,10.3,78,9,8
21,230,10.9,75,9,9
24,259,9.7,73,9,10
44,236,14.9,81,9,11
21,259,15.5,76,9,12
28,238,6.3,77,9,13
9,24,10.9,71,9,14
13,112,11.5,71,9,15
46,237,6.9,78,9,16
18,224,13.8,67,9,17
13,27,10.3,76,9,18
24,238,10.3,68,9,19
16,201,8.0,82,9,20
13,238,12.6,64,9,21
23,14,9.2,71,9,22
36,139,10.3,81,9,23
7,49,10.3,69,9,24
14,20,16.6,63,9,25
30,193,6.9,70,9,26
NA,145,13.2,77,9,27
14,191,14.3,75,9,28
18,131,8.0,76,9,29
20,223,11.5,68,9,30
")

(define-dataset "toothgrowth" "Vitamin C and tooth growth in guinea pigs"
  :source "C. I. Bliss (1952), The Statistics of Bioassay, Academic Press; from Crampton (1947), Journal of Nutrition 33:491-504. Values as in R's datasets::ToothGrowth."
  :description "Length of odontoblasts in 60 guinea pigs, each given one of three doses of vitamin C by one of two delivery methods (10 animals per combination)."
  :columns (("len" "odontoblast length") ("supp" "supplement: VC = ascorbic acid, OJ = orange juice") ("dose" "dose (mg/day): 0.5, 1 or 2"))
  :text
"len,supp,dose
4.2,VC,0.5
11.5,VC,0.5
7.3,VC,0.5
5.8,VC,0.5
6.4,VC,0.5
10,VC,0.5
11.2,VC,0.5
11.2,VC,0.5
5.2,VC,0.5
7,VC,0.5
16.5,VC,1
16.5,VC,1
15.2,VC,1
17.3,VC,1
22.5,VC,1
17.3,VC,1
13.6,VC,1
14.5,VC,1
18.8,VC,1
15.5,VC,1
23.6,VC,2
18.5,VC,2
33.9,VC,2
25.5,VC,2
26.4,VC,2
32.5,VC,2
26.7,VC,2
21.5,VC,2
23.3,VC,2
29.5,VC,2
15.2,OJ,0.5
21.5,OJ,0.5
17.6,OJ,0.5
9.7,OJ,0.5
14.5,OJ,0.5
10,OJ,0.5
8.2,OJ,0.5
9.4,OJ,0.5
16.5,OJ,0.5
9.7,OJ,0.5
19.7,OJ,1
23.3,OJ,1
23.6,OJ,1
26.4,OJ,1
20,OJ,1
25.2,OJ,1
25.8,OJ,1
21.2,OJ,1
14.5,OJ,1
27.3,OJ,1
25.5,OJ,2
26.4,OJ,2
22.4,OJ,2
24.5,OJ,2
24.8,OJ,2
30.9,OJ,2
26.4,OJ,2
27.3,OJ,2
29.4,OJ,2
23,OJ,2
")
