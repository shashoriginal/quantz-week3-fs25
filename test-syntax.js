// Test file to isolate syntax errors
class MathUtils {
    static normalCDF(x) {
        return 0.5;
    }
    
    static blackScholes(S, K, T, r, sigma, optionType = 'call') {
        if (optionType === 'call') {
            return S - K;
        } else {
            return K - S;
        }
    }
    
    static binomialOptionPrice(S, K, T, r, sigma, n, optionType = 'call') {
        return S - K;
    }
}

console.log('Test syntax loaded successfully');