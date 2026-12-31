% rule for fixed location predicate as a location too
location(Point, X, Y) :- fixed_location(Point, X, Y).

% defines translation() implicitly
location(Target, Xt, Yt) :-
    translation(Target, Dx, Dy, Source),
    location(Source, Xs, Ys),
    Xt is Xs + Dx,
    Yt is Ys + Dy.

% defines between() implicitly
location(Target, Xt, Yt) :-
    between(Target, S1, S2),
    location(S1, X1, Y1),
    location(S2, X2, Y2),
    Xt is (X1+X2)/2,
    Yt is (Y1+Y2)/2.