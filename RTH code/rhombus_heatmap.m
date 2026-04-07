clear; close all; clc;

% Get map f and derivative fp
[f, fp, w, uj] = rhombus_to_disk_function();

% Create a grid (similar to what we did in Python)
res = 200;                       
xs  = linspace(-1, 1, res);
ys  = linspace(-1/sqrt(3), 1/sqrt(3), res);
[X, Y] = meshgrid(xs, ys);
G = X + 1i*Y;

% Mask points inside the rhombus
in = inpolygon(X, Y, real(w), imag(w));

% Evaluate only the inside 
zin = G(in);

a  = f(zin);         
d  = fp(zin);         

% Numerator 
num = abs(d).^(5/4) .* (1 - abs(a).^2).^(3/4);

% Denominator 
den = prod(abs(1 - conj(a(:)) * (uj(:).')), 2);

S_in = num ./ den;

% Insert into full grid
S = nan(size(G));
S(in) = S_in;
S(~in) = NaN;


% Plot
h = imagesc(xs, ys, S);
set(h,'AlphaData', ~isnan(S));   
axis xy; axis equal;
set(gca,'Color','white');

colormap(parula(256))            % use parila
clim([min(S_in), max(S_in)])     
cb = colorbar;
cb.Label.String = 'S(x)';

title('Heatmap S(x) on the rhombus');
xlabel('Re(x)'); ylabel('Im(x)');
