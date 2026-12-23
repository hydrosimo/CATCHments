function ymax_rounded = roundup(ymax)
    % Arrotonda ymax al numero "tondo" più grande
    % (esempio: 11 -> 15, 0.48 -> 1, 27 -> 30)
    
    if ymax == 0
        ymax_rounded = 1;
        return
    end
    
    % ordina la grandezza di ymax (esponente base 10)
    ord = 10^floor(log10(ymax));
    
    % valore normalizzato tra 1 e 10
    val = ymax / ord;
    
    % arrotonda val a 1, 1.5, 2, 3, 5, 10 (tipici "nice numbers")
    if val <= 1
        val_rounded = 1;
    elseif val <= 1.5
        val_rounded = 1.5;
    elseif val <= 2
        val_rounded = 2;
    elseif val <= 3
        val_rounded = 3;
    elseif val <= 5
        val_rounded = 5;
    else
        val_rounded = 10;
    end
    
    ymax_rounded = val_rounded * ord;
end
