% Rhombus vertices counterclockwise
w = [ 1; 1i/sqrt(3); -1; -1i/sqrt(3) ];
p = polygon(w);

% Map unit disk to  polygon
f = diskmap(p);

% Prevertices on unit circle corresponding to the polygon vertices
z = prevertex(f);
z = z(:);

% Put prevertices in counterclockwise order to match w
[~,ix] = sort(angle(z));
z = z(ix);

z1 = z(1); z2 = z(2); z3 = z(3); z4 = z(4);

% Cross-ratio? 
x = ((z2 - z1)/(z2 - z4)) * ((z3 - z4)/(z3 - z1));
x = real(x);   % should be real in (0,1) hopefully

C = cardy(x);

fprintf('x = %.16f\n', x);
fprintf('Cardy C(x) = %.16f\n', C);
fprintf('Difference from 1/2: %.3e\n', C - 0.5);

function C = cardy(x)
    pref = gamma(2/3) / (gamma(1/3) * gamma(4/3));
    C = pref * x^(1/3) * hypergeom([1/3, 2/3], 4/3, x);
end