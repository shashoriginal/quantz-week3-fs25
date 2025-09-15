// Debug version - minimal script
class MathUtils {
    static normalCDF(x) {
        return 0.5 * (1 + this.erf(x / Math.sqrt(2)));
    }
    
    static erf(x) {
        const a1 =  0.254829592;
        const a2 = -0.284496736;
        const a3 =  1.421413741;
        const a4 = -1.453152027;
        const a5 =  1.061405429;
        const p  =  0.3275911;
        
        const sign = x < 0 ? -1 : 1;
        x = Math.abs(x);
        
        const t = 1.0 / (1.0 + p * x);
        const y = 1.0 - (((((a5 * t + a4) * t) + a3) * t + a2) * t + a1) * t * Math.exp(-x * x);
        
        return sign * y;
    }
    
    static blackScholes(S, K, T, r, sigma, optionType = 'call') {
        const d1 = (Math.log(S / K) + (r + 0.5 * sigma * sigma) * T) / (sigma * Math.sqrt(T));
        const d2 = d1 - sigma * Math.sqrt(T);
        
        if (optionType === 'call') {
            return S * this.normalCDF(d1) - K * Math.exp(-r * T) * this.normalCDF(d2);
        } else {
            return K * Math.exp(-r * T) * this.normalCDF(-d2) - S * this.normalCDF(-d1);
        }
    }
    
    static binomialOptionPrice(S, K, T, r, sigma, n, optionType = 'call') {
        const dt = T / n;
        const u = Math.exp(sigma * Math.sqrt(dt));
        const d = 1 / u;
        const p = (Math.exp(r * dt) - d) / (u - d);
        
        let optionValues = new Array(n + 1);
        for (let i = 0; i <= n; i++) {
            const ST = S * Math.pow(u, 2 * i - n);
            if (optionType === 'call') {
                optionValues[i] = Math.max(0, ST - K);
            } else {
                optionValues[i] = Math.max(0, K - ST);
            }
        }
        
        for (let j = n - 1; j >= 0; j--) {
            for (let i = 0; i <= j; i++) {
                optionValues[i] = Math.exp(-r * dt) * (p * optionValues[i + 1] + (1 - p) * optionValues[i]);
            }
        }
        
        return optionValues[0];
    }
}

console.log('Debug script loaded successfully');
console.log('Testing binomialOptionPrice:', MathUtils.binomialOptionPrice(100, 100, 1, 0.05, 0.2, 50, 'call'));