// QuantZ Week 2 - Advanced Quantitative Finance - Interactive JavaScript

// Global variables and state management
let currentProblem = null;
let problemHistory = [];
let chartInstances = {};
let volatilitySurface = null;
let garchModel = null;

// Mathematical constants and utilities - Industry Grade
const MATH_CONSTANTS = {
    PI: Math.PI,
    E: Math.E,
    SQRT_2PI: Math.sqrt(2 * Math.PI),
    TRADING_DAYS: 252,
    BUSINESS_DAYS_PER_YEAR: 252,
    CALENDAR_DAYS_PER_YEAR: 365,
    SQRT_TRADING_DAYS: Math.sqrt(252),
    LN_2: Math.log(2),
    GOLDEN_RATIO: (1 + Math.sqrt(5)) / 2,
    EULERS_GAMMA: 0.5772156649015329,
    // Precision constants for numerical methods
    EPSILON: 1e-15,
    MAX_ITERATIONS: 1000,
    CONVERGENCE_TOLERANCE: 1e-8
};

// Enhanced Mathematical Utilities - Industry Grade
class MathUtils {
    // High-precision normal CDF using rational approximation
    static normalCDF(x) {
        if (Math.abs(x) > 6) {
            return x > 0 ? 1.0 : 0.0;
        }
        
        // Abramowitz and Stegun approximation with higher precision
        const a1 = 0.254829592;
        const a2 = -0.284496736;
        const a3 = 1.421413741;
        const a4 = -1.453152027;
        const a5 = 1.061405429;
        const p = 0.3275911;
        
        const sign = x < 0 ? -1 : 1;
        x = Math.abs(x) / Math.sqrt(2.0);
        
        const t = 1.0 / (1.0 + p * x);
        const y = 1.0 - (((((a5 * t + a4) * t) + a3) * t + a2) * t + a1) * t * Math.exp(-x * x);
        
        return 0.5 * (1.0 + sign * y);
    }
    
    // Inverse normal CDF using Beasley-Springer-Moro algorithm
    static normalInverseCDF(p) {
        if (p <= 0 || p >= 1) {
            throw new Error(`Invalid probability: ${p}. Must be between 0 and 1.`);
        }
        
        const a = [0, -3.969683028665376e+01, 2.209460984245205e+02, -2.759285104469687e+02,
                  1.383577518672690e+02, -3.066479806614716e+01, 2.506628277459239e+00];
        const b = [0, -5.447609879822406e+01, 1.615858368580409e+02, -1.556989798598866e+02,
                  6.680131188771972e+01, -1.328068155288572e+01];
        const c = [0, -7.784894002430293e-03, -3.223964580411365e-01, -2.400758277161838e+00,
                  -2.549732539343734e+00, 4.374664141464968e+00, 2.938163982698783e+00];
        const d = [0, 7.784695709041462e-03, 3.224671290700398e-01, 2.445134137142996e+00,
                  3.754408661907416e+00];
        
        const split1 = 0.425;
        const split2 = 5.0;
        
        let q = p - 0.5;
        
        if (Math.abs(q) <= split1) {
            const r = q * q;
            return q * (((((a[6] * r + a[5]) * r + a[4]) * r + a[3]) * r + a[2]) * r + a[1]) * r + a[0] /
                   (((((b[5] * r + b[4]) * r + b[3]) * r + b[2]) * r + b[1]) * r + 1.0);
        }
        
        let r = p < 0.5 ? p : 1.0 - p;
        r = Math.sqrt(-Math.log(r));
        
        let result;
        if (r <= split2) {
            r -= 1.6;
            result = (((((c[6] * r + c[5]) * r + c[4]) * r + c[3]) * r + c[2]) * r + c[1]) * r + c[0] /
                     ((((d[4] * r + d[3]) * r + d[2]) * r + d[1]) * r + 1.0);
        } else {
            r -= split2;
            result = (((((c[6] * r + c[5]) * r + c[4]) * r + c[3]) * r + c[2]) * r + c[1]) * r + c[0] /
                     ((((d[4] * r + d[3]) * r + d[2]) * r + d[1]) * r + 1.0);
        }
        
        return p < 0.5 ? -result : result;
    }
    
    // Enhanced input validation
    static validateInput(value, name, min = -Infinity, max = Infinity) {
        if (value === null || value === undefined || isNaN(value)) {
            throw new Error(`${name} must be a valid number. Received: ${value}`);
        }
        if (value < min || value > max) {
            throw new Error(`${name} must be between ${min} and ${max}. Received: ${value}`);
        }
        return true;
    }
    
    // Professional error handling wrapper
    static safeCalculation(calculation, fallbackValue = 0, errorMessage = 'Calculation failed') {
        try {
            const result = calculation();
            if (isNaN(result) || !isFinite(result)) {
                console.warn(`${errorMessage}: Result is NaN or infinite`);
                return fallbackValue;
            }
            return result;
        } catch (error) {
            console.error(`${errorMessage}:`, error);
            return fallbackValue;
        }
    }
    
    static normalPDF(x) {
        return Math.exp(-0.5 * x * x) / MATH_CONSTANTS.SQRT_2PI;
    }
    
    static randomNormal(mean = 0, std = 1) {
        // Box-Muller transformation
        let u = 0, v = 0;
        while(u === 0) u = Math.random();
        while(v === 0) v = Math.random();
        
        const z = Math.sqrt(-2.0 * Math.log(u)) * Math.cos(2.0 * Math.PI * v);
        return z * std + mean;
    }
    
    // Industry-grade Black-Scholes with comprehensive validation
    static blackScholes(S, K, T, r, sigma, optionType = 'call', q = 0) {
        return this.safeCalculation(() => {
            // Input validation
            this.validateInput(S, 'Spot price', 0.01, 1e6);
            this.validateInput(K, 'Strike price', 0.01, 1e6);
            this.validateInput(T, 'Time to expiry', 0.001, 30);
            this.validateInput(r, 'Risk-free rate', -0.1, 1);
            this.validateInput(sigma, 'Volatility', 0.001, 5);
            this.validateInput(q, 'Dividend yield', 0, 1);
            
            if (!['call', 'put'].includes(optionType.toLowerCase())) {
                throw new Error(`Invalid option type: ${optionType}. Must be 'call' or 'put'.`);
            }
            
            // Handle edge cases
            if (T < MATH_CONSTANTS.EPSILON) {
                const intrinsic = optionType === 'call' ? Math.max(0, S - K) : Math.max(0, K - S);
                return intrinsic;
            }
            
            if (sigma < MATH_CONSTANTS.EPSILON) {
                const forward = S * Math.exp((r - q) * T);
                const intrinsic = optionType === 'call' ? Math.max(0, forward - K) : Math.max(0, K - forward);
                return Math.exp(-r * T) * intrinsic;
            }
            
            // Calculate d1 and d2
            const d1 = (Math.log(S / K) + (r - q + 0.5 * sigma * sigma) * T) / (sigma * Math.sqrt(T));
            const d2 = d1 - sigma * Math.sqrt(T);
            
            // Calculate option price
            if (optionType.toLowerCase() === 'call') {
                return S * Math.exp(-q * T) * this.normalCDF(d1) - K * Math.exp(-r * T) * this.normalCDF(d2);
            } else {
                return K * Math.exp(-r * T) * this.normalCDF(-d2) - S * Math.exp(-q * T) * this.normalCDF(-d1);
            }
        }, 0, 'Black-Scholes calculation failed');
    }
    
    // Implied volatility calculation using Brent's method
    static impliedVolatility(marketPrice, S, K, T, r, optionType = 'call', q = 0) {
        return this.safeCalculation(() => {
            this.validateInput(marketPrice, 'Market price', 0.001, S);
            
            let volatilityLow = 0.001;
            let volatilityHigh = 5.0;
            let volatilityMid, priceMid, tolerance = MATH_CONSTANTS.CONVERGENCE_TOLERANCE;
            
            // Check bounds
            const priceLow = this.blackScholes(S, K, T, r, volatilityLow, optionType, q);
            const priceHigh = this.blackScholes(S, K, T, r, volatilityHigh, optionType, q);
            
            if (marketPrice < priceLow || marketPrice > priceHigh) {
                throw new Error('Market price is outside the bounds of possible Black-Scholes prices');
            }
            
            // Bisection method with maximum iterations
            for (let i = 0; i < MATH_CONSTANTS.MAX_ITERATIONS; i++) {
                volatilityMid = (volatilityLow + volatilityHigh) / 2;
                priceMid = this.blackScholes(S, K, T, r, volatilityMid, optionType, q);
                
                if (Math.abs(priceMid - marketPrice) < tolerance) {
                    return volatilityMid;
                }
                
                if (priceMid < marketPrice) {
                    volatilityLow = volatilityMid;
                } else {
                    volatilityHigh = volatilityMid;
                }
            }
            
            console.warn('Implied volatility calculation did not converge');
            return volatilityMid;
        }, 0.2, 'Implied volatility calculation failed');
    }
    
    static binomialOptionPrice(S, K, T, r, sigma, n, optionType = 'call') {
        const dt = T / n;
        const u = Math.exp(sigma * Math.sqrt(dt));
        const d = 1 / u;
        const p = (Math.exp(r * dt) - d) / (u - d);
        
        // Initialize option values at expiration
        let optionValues = new Array(n + 1);
        for (let i = 0; i <= n; i++) {
            const ST = S * Math.pow(u, 2 * i - n);
            if (optionType === 'call') {
                optionValues[i] = Math.max(0, ST - K);
            } else {
                optionValues[i] = Math.max(0, K - ST);
            }
        }
        
        // Work backwards through the tree
        for (let j = n - 1; j >= 0; j--) {
            for (let i = 0; i <= j; i++) {
                optionValues[i] = Math.exp(-r * dt) * (p * optionValues[i + 1] + (1 - p) * optionValues[i]);
            }
        }
        
        return optionValues[0];
    }
    
    // Industry-grade Greeks calculation with comprehensive error handling
    static calculateGreeks(S, K, T, r, sigma, optionType = 'call', q = 0) {
        return this.safeCalculation(() => {
            // Input validation
            this.validateInput(S, 'Spot price', 0.01, 1e6);
            this.validateInput(K, 'Strike price', 0.01, 1e6);
            this.validateInput(T, 'Time to expiry', 0.001, 30);
            this.validateInput(r, 'Risk-free rate', -0.1, 1);
            this.validateInput(sigma, 'Volatility', 0.001, 5);
            this.validateInput(q, 'Dividend yield', 0, 1);
            
            // Handle edge cases
            if (T < MATH_CONSTANTS.EPSILON) {
                return {
                    delta: S > K ? 1 : 0,
                    gamma: 0,
                    theta: 0,
                    vega: 0,
                    rho: 0,
                    charm: 0,
                    vanna: 0,
                    volga: 0
                };
            }
            
            const d1 = (Math.log(S / K) + (r - q + 0.5 * sigma * sigma) * T) / (sigma * Math.sqrt(T));
            const d2 = d1 - sigma * Math.sqrt(T);
            const sqrtT = Math.sqrt(T);
            const nd1 = this.normalPDF(d1);
            const Nd1 = this.normalCDF(d1);
            const Nd2 = this.normalCDF(d2);
            const discountFactor = Math.exp(-r * T);
            const dividendFactor = Math.exp(-q * T);
            
            // First-order Greeks
            let delta, theta, rho;
            if (optionType.toLowerCase() === 'call') {
                delta = dividendFactor * Nd1;
                theta = (-S * dividendFactor * nd1 * sigma) / (2 * sqrtT) - 
                        r * K * discountFactor * Nd2 + 
                        q * S * dividendFactor * Nd1;
                rho = K * T * discountFactor * Nd2;
            } else {
                delta = -dividendFactor * this.normalCDF(-d1);
                theta = (-S * dividendFactor * nd1 * sigma) / (2 * sqrtT) + 
                        r * K * discountFactor * this.normalCDF(-d2) - 
                        q * S * dividendFactor * this.normalCDF(-d1);
                rho = -K * T * discountFactor * this.normalCDF(-d2);
            }
            
            // Second-order Greeks
            const gamma = dividendFactor * nd1 / (S * sigma * sqrtT);
            const vega = S * dividendFactor * nd1 * sqrtT / 100; // Expressed per 1% vol change
            
            // Third-order Greeks (for advanced risk management)
            const charm = dividendFactor * nd1 * (2 * (r - q) * T - d2 * sigma * sqrtT) / (2 * T * sigma * sqrtT);
            const vanna = -dividendFactor * nd1 * d2 / sigma / 100; // Per 1% vol change
            const volga = S * dividendFactor * nd1 * sqrtT * d1 * d2 / sigma / 10000; // Per 1% vol squared
            
            return {
                delta: delta,
                gamma: gamma,
                theta: theta / 365, // Daily theta
                vega: vega,
                rho: rho / 100, // Per 1% rate change
                charm: charm,
                vanna: vanna,
                volga: volga,
                // Additional risk metrics
                dollarDelta: delta * S,
                dollarGamma: 0.5 * gamma * S * S * 0.01, // 1% move
                speed: -gamma / S * (d1 / (sigma * sqrtT) + 1), // Third derivative
                zomma: gamma * (d1 * d2 - 1) / sigma // Gamma sensitivity to vol
            };
        }, {
            delta: 0, gamma: 0, theta: 0, vega: 0, rho: 0,
            charm: 0, vanna: 0, volga: 0, dollarDelta: 0,
            dollarGamma: 0, speed: 0, zomma: 0
        }, 'Greeks calculation failed');
    }
    
    static asianOptionPrice(S, K, T, r, sigma, observations, optionType = 'call') {
        // Simplified Asian option pricing using geometric average approximation
        const sigmaAdj = sigma / Math.sqrt(3);
        const rAdj = 0.5 * (r - 0.5 * sigma * sigma + sigma * sigma / 3);
        
        return this.blackScholes(S, K, T, rAdj, sigmaAdj, optionType);
    }
    
    static barrierOptionPrice(S, K, T, r, sigma, barrier, barrierType, rebate = 0) {
        // Simplified barrier option pricing using analytical formulas
        const lambda = (r + 0.5 * sigma * sigma) / (sigma * sigma);
        const y1 = (Math.log(barrier * barrier / (S * K)) + lambda * sigma * sigma * T) / (sigma * Math.sqrt(T));
        
        let price = 0;
        
        if (barrierType === 'up-out' && S < barrier) {
            const vanillaPrice = this.blackScholes(S, K, T, r, sigma, 'call');
            const knockOutAdjustment = Math.pow(barrier / S, 2 * lambda) * this.blackScholes(barrier * barrier / S, K, T, r, sigma, 'call');
            price = vanillaPrice - knockOutAdjustment + rebate;
        }
        
        return Math.max(0, price);
    }
    
    static lookbackOptionPrice(S, K, T, r, sigma, lookbackType, numPaths = 10000) {
        // Monte Carlo simulation for lookback options
        let payoffSum = 0;
        const dt = T / 252;
        
        for (let i = 0; i < numPaths; i++) {
            let currentPrice = S;
            let maxPrice = S;
            let minPrice = S;
            
            for (let j = 0; j < 252; j++) {
                const dW = this.randomNormal() * Math.sqrt(dt);
                currentPrice *= Math.exp((r - 0.5 * sigma * sigma) * dt + sigma * dW);
                maxPrice = Math.max(maxPrice, currentPrice);
                minPrice = Math.min(minPrice, currentPrice);
            }
            
            let payoff = 0;
            if (lookbackType === 'fixed-call') {
                payoff = Math.max(0, maxPrice - K);
            } else if (lookbackType === 'fixed-put') {
                payoff = Math.max(0, K - minPrice);
            } else if (lookbackType === 'floating-call') {
                payoff = currentPrice - minPrice;
            } else if (lookbackType === 'floating-put') {
                payoff = maxPrice - currentPrice;
            }
            
            payoffSum += payoff;
        }
        
        return Math.exp(-r * T) * payoffSum / numPaths;
    }
}

// Stochastic Process Simulator
// Advanced Volatility Models
class VolatilityModels {
    static garchSimulation(omega, alpha, beta, n = 252, initialVol = 0.2) {
        const returns = [];
        const volatilities = [];
        let currentVol = initialVol;
        
        for (let i = 0; i < n; i++) {
            const epsilon = MathUtils.randomNormal();
            const return_t = currentVol * epsilon;
            returns.push(return_t);
            volatilities.push(currentVol);
            
            // GARCH(1,1) volatility update
            const newVariance = omega + alpha * (return_t * return_t) + beta * (currentVol * currentVol);
            currentVol = Math.sqrt(Math.max(0, newVariance));
        }
        
        return { returns, volatilities };
    }
    
    static hestonSimulation(S0, v0, kappa, theta, sigma_v, rho, r, T, n = 252) {
        const dt = T / n;
        const prices = [S0];
        const volatilities = [Math.sqrt(v0)];
        
        let S = S0;
        let v = v0;
        
        for (let i = 0; i < n; i++) {
            const dW1 = MathUtils.randomNormal() * Math.sqrt(dt);
            const dW2 = rho * dW1 + Math.sqrt(1 - rho * rho) * MathUtils.randomNormal() * Math.sqrt(dt);
            
            // Heston volatility process
            const dv = kappa * (theta - v) * dt + sigma_v * Math.sqrt(Math.max(0, v)) * dW2;
            v = Math.max(0, v + dv);
            
            // Stock price process
            const dS = r * S * dt + Math.sqrt(v) * S * dW1;
            S = Math.max(0, S + dS);
            
            prices.push(S);
            volatilities.push(Math.sqrt(v));
        }
        
        return { prices, volatilities };
    }
    
    static buildVolatilitySurface(S0, r, strikes, maturities, model = 'black-scholes') {
        const surface = [];
        
        for (let i = 0; i < maturities.length; i++) {
            const T = maturities[i];
            const row = [];
            
            for (let j = 0; j < strikes.length; j++) {
                const K = strikes[j];
                let impliedVol;
                
                if (model === 'black-scholes') {
                    impliedVol = 0.2; // Constant volatility
                } else if (model === 'heston') {
                    // Simplified Heston implied volatility with smile
                    const moneyness = Math.log(K / S0);
                    impliedVol = 0.2 + 0.1 * moneyness * moneyness + 0.05 * Math.sqrt(T);
                } else if (model === 'sabr') {
                    // SABR volatility smile
                    const f = S0;
                    const alpha = 0.2;
                    const beta = 0.7;
                    const nu = 0.3;
                    const rho = -0.3;
                    
                    const fk = Math.pow(f * K, (1 - beta) / 2);
                    const logfk = Math.log(f / K);
                    const z = (nu / alpha) * fk * logfk;
                    const x = Math.log((Math.sqrt(1 - 2 * rho * z + z * z) + z - rho) / (1 - rho));
                    
                    impliedVol = (alpha / fk) * (z / x) * (1 + ((1 - beta) * (1 - beta) / 24) * (logfk * logfk) + T * (rho * beta * nu * alpha / (4 * fk) + (2 - 3 * rho * rho) * nu * nu / 24));
                }
                
                row.push(Math.max(0.01, impliedVol));
            }
            surface.push(row);
        }
        
        return surface;
    }
}

class StochasticProcesses {
    static brownianMotion(n, T, numPaths = 1) {
        const dt = T / n;
        const paths = [];
        
        for (let path = 0; path < numPaths; path++) {
            const values = [0];
            for (let i = 1; i <= n; i++) {
                const dW = MathUtils.randomNormal(0, Math.sqrt(dt));
                values.push(values[i - 1] + dW);
            }
            paths.push(values);
        }
        
        return paths;
    }
    
    static geometricBrownianMotion(S0, mu, sigma, n, T, numPaths = 1) {
        const dt = T / n;
        const paths = [];
        
        for (let path = 0; path < numPaths; path++) {
            const values = [S0];
            for (let i = 1; i <= n; i++) {
                const dW = MathUtils.randomNormal(0, Math.sqrt(dt));
                const St = values[i - 1] * Math.exp((mu - 0.5 * sigma * sigma) * dt + sigma * dW);
                values.push(St);
            }
            paths.push(values);
        }
        
        return paths;
    }
    
    static randomWalk(n, numPaths = 1) {
        const paths = [];
        
        for (let path = 0; path < numPaths; path++) {
            const values = [0];
            for (let i = 1; i <= n; i++) {
                const step = Math.random() < 0.5 ? -1 : 1;
                values.push(values[i - 1] + step);
            }
            paths.push(values);
        }
        
        return paths;
    }
    
    static meanRevertingProcess(x0, theta, mu, sigma, n, T, numPaths = 1) {
        const dt = T / n;
        const paths = [];
        
        for (let path = 0; path < numPaths; path++) {
            const values = [x0];
            for (let i = 1; i <= n; i++) {
                const dW = MathUtils.randomNormal(0, Math.sqrt(dt));
                const xt = values[i - 1] + theta * (mu - values[i - 1]) * dt + sigma * dW;
                values.push(xt);
            }
            paths.push(values);
        }
        
        return paths;
    }
}

// Monte Carlo Simulation Engine
class MonteCarloEngine {
    static europeanOption(S, K, T, r, sigma, numSims, optionType = 'call') {
        let payoffSum = 0;
        const payoffs = [];
        
        for (let i = 0; i < numSims; i++) {
            const Z = MathUtils.randomNormal();
            const ST = S * Math.exp((r - 0.5 * sigma * sigma) * T + sigma * Math.sqrt(T) * Z);
            
            let payoff;
            if (optionType === 'call') {
                payoff = Math.max(0, ST - K);
            } else {
                payoff = Math.max(0, K - ST);
            }
            
            payoffs.push(payoff);
            payoffSum += payoff;
        }
        
        const price = Math.exp(-r * T) * (payoffSum / numSims);
        const standardError = Math.sqrt(payoffs.reduce((sum, p) => sum + Math.pow(p - payoffSum / numSims, 2), 0) / (numSims - 1)) / Math.sqrt(numSims);
        
        return {
            price: price,
            standardError: standardError * Math.exp(-r * T),
            payoffs: payoffs
        };
    }
    
    static asianOption(S, K, T, r, sigma, numSims, numSteps, optionType = 'call') {
        let payoffSum = 0;
        const dt = T / numSteps;
        
        for (let i = 0; i < numSims; i++) {
            let St = S;
            let priceSum = S;
            
            for (let j = 1; j <= numSteps; j++) {
                const Z = MathUtils.randomNormal();
                St = St * Math.exp((r - 0.5 * sigma * sigma) * dt + sigma * Math.sqrt(dt) * Z);
                priceSum += St;
            }
            
            const avgPrice = priceSum / (numSteps + 1);
            let payoff;
            
            if (optionType === 'call') {
                payoff = Math.max(0, avgPrice - K);
            } else {
                payoff = Math.max(0, K - avgPrice);
            }
            
            payoffSum += payoff;
        }
        
        return Math.exp(-r * T) * (payoffSum / numSims);
    }
    
    static barrierOption(S, K, T, r, sigma, barrier, numSims, barrierType = 'up-and-out', optionType = 'call') {
        let payoffSum = 0;
        const numSteps = 252; // Daily monitoring
        const dt = T / numSteps;
        
        for (let i = 0; i < numSims; i++) {
            let St = S;
            let barrierHit = false;
            
            for (let j = 1; j <= numSteps; j++) {
                const Z = MathUtils.randomNormal();
                St = St * Math.exp((r - 0.5 * sigma * sigma) * dt + sigma * Math.sqrt(dt) * Z);
                
                if (barrierType === 'up-and-out' && St >= barrier) {
                    barrierHit = true;
                    break;
                } else if (barrierType === 'down-and-out' && St <= barrier) {
                    barrierHit = true;
                    break;
                }
            }
            
            let payoff = 0;
            if (!barrierHit) {
                if (optionType === 'call') {
                    payoff = Math.max(0, St - K);
                } else {
                    payoff = Math.max(0, K - St);
                }
            }
            
            payoffSum += payoff;
        }
        
        return Math.exp(-r * T) * (payoffSum / numSims);
    }
}

// Practice Problem Generator
class ProblemGenerator {
    static generateProblem(difficulty, topic) {
        const problems = {
            easy: {
                arbitrage: this.generateArbitrageProblem,
                pricing: this.generateSimplePricingProblem,
                stochastic: this.generateStochasticProblem,
                options: this.generateSimpleOptionProblem,
                greeks: this.generateGreeksProblem,
                volatility: this.generateVolatilityProblem,
                exotic: this.generateSimpleExoticProblem,
                portfolio: this.generatePortfolioProblem
            },
            medium: {
                arbitrage: this.generateComplexArbitrageProblem,
                pricing: this.generateRiskNeutralProblem,
                stochastic: this.generateAdvancedStochasticProblem,
                options: this.generateBinomialProblem,
                greeks: this.generateAdvancedGreeksProblem,
                volatility: this.generateGarchProblem,
                exotic: this.generateAsianOptionProblem,
                portfolio: this.generateCorrelationProblem
            },
            hard: {
                arbitrage: this.generateMultiAssetArbitrageProblem,
                pricing: this.generateComplexPricingProblem,
                stochastic: this.generateMartingaleProblem,
                options: this.generateExoticOptionProblem,
                greeks: this.generatePortfolioGreeksProblem,
                volatility: this.generateHestonProblem,
                exotic: this.generateLookbackOptionProblem,
                portfolio: this.generateOptimizationProblem
            }
        };
        
        if (topic === 'all') {
            const topics = Object.keys(problems[difficulty]);
            topic = topics[Math.floor(Math.random() * topics.length)];
        }
        
        return problems[difficulty][topic]();
    }
    
    static generateArbitrageProblem() {
        const priceA = 100 + Math.random() * 20;
        const priceB = priceA + (Math.random() - 0.5) * 5;
        const exchangeRate = 0.8 + Math.random() * 0.4;
        
        const arbitrageProfit = Math.abs(priceA - priceB * exchangeRate);
        
        return {
            question: `Asset A trades at $${priceA.toFixed(2)} in Market 1 and Asset B (identical to A) trades at $${priceB.toFixed(2)} in Market 2. The exchange rate is ${exchangeRate.toFixed(3)}. What is the arbitrage profit per unit?`,
            answer: arbitrageProfit,
            explanation: `Arbitrage profit = |Price_A - Price_B × Exchange_Rate| = |${priceA.toFixed(2)} - ${priceB.toFixed(2)} × ${exchangeRate.toFixed(3)}| = ${arbitrageProfit.toFixed(4)}`,
            topic: 'arbitrage',
            difficulty: 'easy'
        };
    }
    
    static generateSimplePricingProblem() {
        const S = 90 + Math.random() * 20;
        const K = 95 + Math.random() * 10;
        const T = 0.1 + Math.random() * 0.4;
        const r = 0.02 + Math.random() * 0.08;
        
        const intrinsicValue = Math.max(0, S - K);
        const timeValue = K * Math.exp(-r * T) - K;
        
        return {
            question: `A call option has a current stock price of $${S.toFixed(2)}, strike price of $${K.toFixed(2)}, time to expiry of ${T.toFixed(2)} years, and risk-free rate of ${(r * 100).toFixed(1)}%. What is the intrinsic value?`,
            answer: intrinsicValue,
            explanation: `Intrinsic value = max(0, S - K) = max(0, ${S.toFixed(2)} - ${K.toFixed(2)}) = ${intrinsicValue.toFixed(4)}`,
            topic: 'pricing',
            difficulty: 'easy'
        };
    }
    
    static generateStochasticProblem() {
        const sigma = 0.15 + Math.random() * 0.25;
        const T = 0.5 + Math.random() * 1.5;
        
        const variance = sigma * sigma * T;
        
        return {
            question: `A stock follows geometric Brownian motion with volatility ${(sigma * 100).toFixed(1)}%. What is the variance of log returns over ${T.toFixed(2)} years?`,
            answer: variance,
            explanation: `Variance of log returns = σ² × T = ${sigma.toFixed(3)}² × ${T.toFixed(2)} = ${variance.toFixed(6)}`,
            topic: 'stochastic',
            difficulty: 'easy'
        };
    }
    
    static generateSimpleOptionProblem() {
        const S = 95 + Math.random() * 10;
        const K = 100;
        const T = 0.25;
        const r = 0.05;
        const sigma = 0.2;
        
        const price = MathUtils.blackScholes(S, K, T, r, sigma, 'call');
        
        return {
            question: `Calculate the Black-Scholes price of a European call option with S=$${S.toFixed(2)}, K=$${K}, T=${T} years, r=${(r * 100)}%, σ=${(sigma * 100)}%.`,
            answer: price,
            explanation: `Using Black-Scholes formula with given parameters: ${price.toFixed(4)}`,
            topic: 'options',
            difficulty: 'easy'
        };
    }
    
    static generateGreeksProblem() {
        const S = 100;
        const K = 100;
        const T = 0.25;
        const r = 0.05;
        const sigma = 0.2;
        
        const greeks = MathUtils.calculateGreeks(S, K, T, r, sigma);
        
        return {
            question: `For an at-the-money call option (S=K=$100, T=0.25 years, r=5%, σ=20%), what is the delta?`,
            answer: greeks.delta,
            explanation: `Delta measures price sensitivity to underlying changes. For ATM call: ${greeks.delta.toFixed(4)}`,
            topic: 'greeks',
            difficulty: 'easy'
        };
    }
    
    // Advanced problem generators for Week 2
    static generateComplexArbitrageProblem() {
        const priceA = 100 + Math.random() * 20;
        const priceB = priceA + (Math.random() - 0.5) * 10;
        const priceC = priceA + (Math.random() - 0.5) * 8;
        const correlationAB = 0.8 + Math.random() * 0.15;
        const correlationAC = 0.7 + Math.random() * 0.2;
        
        // Multi-asset arbitrage opportunity
        const theoreticalPrice = correlationAB * priceB + correlationAC * priceC - correlationAB * correlationAC * priceA;
        const arbitrageProfit = Math.abs(priceA - theoreticalPrice);
        
        return {
            question: `Three correlated assets: A=$${priceA.toFixed(2)}, B=$${priceB.toFixed(2)}, C=$${priceC.toFixed(2)}. Correlations: ρ(A,B)=${correlationAB.toFixed(2)}, ρ(A,C)=${correlationAC.toFixed(2)}. What is the arbitrage profit per unit assuming linear relationship?`,
            answer: arbitrageProfit,
            explanation: `Multi-asset arbitrage profit = |A - (ρ_AB × B + ρ_AC × C - ρ_AB × ρ_AC × A)| = ${arbitrageProfit.toFixed(4)}`,
            topic: 'arbitrage',
            difficulty: 'medium'
        };
    }
    
    static generateRiskNeutralProblem() {
        const S = 95 + Math.random() * 10;
        const K = 100;
        const T = 0.25 + Math.random() * 0.5;
        const r = 0.03 + Math.random() * 0.04;
        const q = Math.random() * 0.03; // Dividend yield
        
        // Risk-neutral probability calculation
        const sigma = 0.2;
        const dt = T / 252;
        const u = Math.exp(sigma * Math.sqrt(dt));
        const d = 1 / u;
        const riskNeutralProb = (Math.exp((r - q) * dt) - d) / (u - d);
        
        return {
            question: `For a dividend-paying stock (S=$${S.toFixed(2)}, q=${(q * 100).toFixed(1)}%, r=${(r * 100).toFixed(1)}%, σ=20%, T=${T.toFixed(2)} years), what is the risk-neutral probability of an up move in a binomial model with daily steps?`,
            answer: riskNeutralProb,
            explanation: `Risk-neutral probability = (e^((r-q)×dt) - d) / (u - d) = ${riskNeutralProb.toFixed(4)}`,
            topic: 'pricing',
            difficulty: 'medium'
        };
    }
    
    static generateAdvancedStochasticProblem() {
        const kappa = 0.5 + Math.random() * 1.5; // Mean reversion speed
        const theta = 0.15 + Math.random() * 0.15; // Long-term variance
        const sigma_v = 0.1 + Math.random() * 0.2; // Vol of vol
        const T = 0.5 + Math.random() * 1;
        
        // Heston model variance expectation
        const v0 = 0.04; // Initial variance
        const expectedVariance = theta + (v0 - theta) * Math.exp(-kappa * T);
        
        return {
            question: `In the Heston model with κ=${kappa.toFixed(2)}, θ=${theta.toFixed(3)}, σ_v=${sigma_v.toFixed(2)}, and initial variance v₀=0.04, what is the expected variance after ${T.toFixed(2)} years?`,
            answer: expectedVariance,
            explanation: `E[v_T] = θ + (v₀ - θ)e^(-κT) = ${theta.toFixed(3)} + (0.04 - ${theta.toFixed(3)})e^(-${kappa.toFixed(2)} × ${T.toFixed(2)}) = ${expectedVariance.toFixed(6)}`,
            topic: 'stochastic',
            difficulty: 'medium'
        };
    }
    
    static generateBinomialProblem() {
        const S = 100;
        const K = 100 + (Math.random() - 0.5) * 20;
        const T = 0.25;
        const r = 0.05;
        const sigma = 0.15 + Math.random() * 0.2;
        const n = 5 + Math.floor(Math.random() * 10); // 5-15 steps
        
        const price = MathUtils.binomialOptionPrice(S, K, T, r, sigma, n, 'call');
        
        return {
            question: `Price a European call option using a ${n}-step binomial tree: S=$${S}, K=$${K.toFixed(2)}, T=${T} years, r=${(r * 100)}%, σ=${(sigma * 100).toFixed(1)}%.`,
            answer: price,
            explanation: `Using ${n}-step binomial model: $${price.toFixed(4)}`,
            topic: 'options',
            difficulty: 'medium'
        };
    }
    
    static generateAdvancedGreeksProblem() {
        const S = 100;
        const K = 100;
        const T = 0.25;
        const r = 0.05;
        const sigma = 0.2;
        
        const greeks = MathUtils.calculateGreeks(S, K, T, r, sigma);
        const portfolioSize = 1000;
        const hedgeRatio = Math.round(greeks.delta * portfolioSize);
        
        return {
            question: `You have ${portfolioSize} long call options (ATM, T=0.25 years, σ=20%). How many shares should you short to delta-hedge the portfolio?`,
            answer: hedgeRatio,
            explanation: `Delta hedge = Delta × Portfolio size = ${greeks.delta.toFixed(4)} × ${portfolioSize} = ${hedgeRatio} shares`,
            topic: 'greeks',
            difficulty: 'medium'
        };
    }
    
    static generateMultiAssetArbitrageProblem() {
        const spotUSD = 100;
        const spotEUR = 85 + Math.random() * 10;
        const spotGBP = 125 + Math.random() * 15;
        const rateUSD = 0.05;
        const rateEUR = 0.03;
        const rateGBP = 0.04;
        const T = 1;
        
        // Theoretical forward rates
        const forwardEUR = spotEUR * Math.exp((rateUSD - rateEUR) * T);
        const forwardGBP = spotGBP * Math.exp((rateUSD - rateGBP) * T);
        
        // Market forward (with small deviation)
        const marketForwardEUR = forwardEUR * (1 + (Math.random() - 0.5) * 0.02);
        const arbitrageEUR = Math.abs(forwardEUR - marketForwardEUR);
        
        return {
            question: `USD/EUR spot: ${spotEUR.toFixed(2)}, 1Y USD rate: 5%, 1Y EUR rate: 3%. Market 1Y forward: ${marketForwardEUR.toFixed(4)}. What is the arbitrage profit per EUR?`,
            answer: arbitrageEUR,
            explanation: `Theoretical forward = Spot × e^((r_USD - r_EUR) × T) = ${forwardEUR.toFixed(4)}. Arbitrage = |${forwardEUR.toFixed(4)} - ${marketForwardEUR.toFixed(4)}| = ${arbitrageEUR.toFixed(4)}`,
            topic: 'arbitrage',
            difficulty: 'hard'
        };
    }
    
    static generateComplexPricingProblem() {
        const S = 100;
        const K = 105;
        const T = 0.5;
        const r = 0.04;
        const sigma = 0.25;
        const barrier = 120;
        
        const vanillaPrice = MathUtils.blackScholes(S, K, T, r, sigma, 'call');
        const barrierPrice = MathUtils.barrierOptionPrice(S, K, T, r, sigma, barrier, 'up-and-out');
        const knockInPrice = vanillaPrice - barrierPrice;
        
        return {
            question: `What is the price of an up-and-in barrier call option? S=$${S}, K=$${K}, barrier=$${barrier}, T=${T} years, r=${(r * 100)}%, σ=${(sigma * 100)}%.`,
            answer: knockInPrice,
            explanation: `Up-and-in price = Vanilla - Up-and-out = ${vanillaPrice.toFixed(4)} - ${barrierPrice.toFixed(4)} = ${knockInPrice.toFixed(4)}`,
            topic: 'pricing',
            difficulty: 'hard'
        };
    }
    
    static generateMartingaleProblem() {
        const S0 = 100;
        const r = 0.05;
        const T = 1;
        const sigma = 0.2;
        
        // Discounted stock price expectation under risk-neutral measure
        const expectedDiscountedPrice = S0; // Martingale property
        
        return {
            question: `Under the risk-neutral measure, what is E[e^(-rT) × S_T] for S₀=$${S0}, r=${(r * 100)}%, T=${T} year? (Hint: discounted stock price is a martingale)`,
            answer: expectedDiscountedPrice,
            explanation: `By martingale property: E[e^(-rT) × S_T] = S₀ = ${expectedDiscountedPrice}`,
            topic: 'stochastic',
            difficulty: 'hard'
        };
    }
    
    static generateExoticOptionProblem() {
        const S = 100;
        const K = 100;
        const T = 0.25;
        const r = 0.05;
        const sigma = 0.2;
        const observations = 12; // Monthly observations
        
        const asianPrice = MathUtils.asianOptionPrice(S, K, T, r, sigma, observations, 'call');
        
        return {
            question: `Price an Asian call option with monthly averaging: S=$${S}, K=$${K}, T=${T} years, r=${(r * 100)}%, σ=${(sigma * 100)}%, ${observations} observation points.`,
            answer: asianPrice,
            explanation: `Asian option price (geometric average approximation): $${asianPrice.toFixed(4)}`,
            topic: 'options',
            difficulty: 'hard'
        };
    }
    
    static generatePortfolioGreeksProblem() {
        const positions = [
            { type: 'call', quantity: 100, strike: 95 },
            { type: 'put', quantity: -50, strike: 105 },
            { type: 'call', quantity: -200, strike: 110 }
        ];
        
        const S = 100;
        const T = 0.25;
        const r = 0.05;
        const sigma = 0.2;
        
        let portfolioDelta = 0;
        positions.forEach(pos => {
            const greeks = MathUtils.calculateGreeks(S, pos.strike, T, r, sigma);
            const delta = pos.type === 'call' ? greeks.delta : -greeks.delta;
            portfolioDelta += pos.quantity * delta;
        });
        
        return {
            question: `Calculate portfolio delta: 100 calls K=95, -50 puts K=105, -200 calls K=110. S=$100, T=0.25y, r=5%, σ=20%.`,
            answer: Math.abs(portfolioDelta),
            explanation: `Portfolio delta = Σ(quantity × delta) = ${portfolioDelta.toFixed(2)}. Absolute value: ${Math.abs(portfolioDelta).toFixed(2)}`,
            topic: 'greeks',
            difficulty: 'hard'
        };
    }
    
    // Additional Week 2 Problem Generators
    static generateVolatilityProblem() {
        const returns = [0.02, -0.01, 0.03, -0.02, 0.01];
        const meanReturn = returns.reduce((sum, r) => sum + r, 0) / returns.length;
        const variance = returns.reduce((sum, r) => sum + Math.pow(r - meanReturn, 2), 0) / (returns.length - 1);
        const volatility = Math.sqrt(variance);
        
        return {
            question: `Calculate the sample volatility from these daily returns: ${returns.join(', ')}`,
            answer: volatility,
            explanation: `Sample volatility = √(sample variance) = √(${variance.toFixed(6)}) = ${volatility.toFixed(4)}`,
            topic: 'volatility',
            difficulty: 'easy'
        };
    }
    
    static generateSimpleExoticProblem() {
        const spot = 100;
        const strike = 105;
        const observations = [95, 98, 102, 101, 104];
        const average = observations.reduce((sum, price) => sum + price, 0) / observations.length;
        const payoff = Math.max(0, average - strike);
        
        return {
            question: `An Asian call option (K=$${strike}) has observed prices: ${observations.join(', ')}. What is the payoff at expiration?`,
            answer: payoff,
            explanation: `Average price = ${average.toFixed(2)}. Payoff = max(0, ${average.toFixed(2)} - ${strike}) = ${payoff.toFixed(2)}`,
            topic: 'exotic',
            difficulty: 'easy'
        };
    }
    
    static generatePortfolioProblem() {
        const weight1 = 0.6;
        const weight2 = 0.4;
        const return1 = 0.08;
        const return2 = 0.12;
        const portfolioReturn = weight1 * return1 + weight2 * return2;
        
        return {
            question: `Calculate portfolio return: 60% in Asset A (8% return), 40% in Asset B (12% return).`,
            answer: portfolioReturn,
            explanation: `Portfolio return = w₁r₁ + w₂r₂ = 0.6 × 0.08 + 0.4 × 0.12 = ${portfolioReturn.toFixed(4)}`,
            topic: 'portfolio',
            difficulty: 'easy'
        };
    }
    
    static generateGarchProblem() {
        const omega = 0.000001;
        const alpha = 0.1;
        const beta = 0.85;
        const lastVariance = 0.0004;
        const lastReturn = 0.02;
        
        const newVariance = omega + alpha * Math.pow(lastReturn, 2) + beta * lastVariance;
        
        return {
            question: `GARCH(1,1): ω=${omega}, α=${alpha}, β=${beta}. If σ²(t-1)=${lastVariance} and r(t-1)=${lastReturn}, what is σ²(t)?`,
            answer: newVariance,
            explanation: `σ²(t) = ω + α×r²(t-1) + β×σ²(t-1) = ${omega} + ${alpha}×${Math.pow(lastReturn, 2).toFixed(6)} + ${beta}×${lastVariance} = ${newVariance.toFixed(6)}`,
            topic: 'volatility',
            difficulty: 'medium'
        };
    }
    
    static generateAsianOptionProblem() {
        const spot = 100;
        const strike = 100;
        const T = 0.25;
        const r = 0.05;
        const sigma = 0.2;
        const observations = 12;
        
        const asianPrice = MathUtils.asianOptionPrice(spot, strike, T, r, sigma, observations, 'call');
        
        return {
            question: `Price an Asian call option: S=$${spot}, K=$${strike}, T=${T}y, r=5%, σ=20%, monthly observations.`,
            answer: asianPrice,
            explanation: `Asian option price (geometric average): $${asianPrice.toFixed(4)}`,
            topic: 'exotic',
            difficulty: 'medium'
        };
    }
    
    static generateCorrelationProblem() {
        const weight1 = 0.5;
        const weight2 = 0.5;
        const vol1 = 0.2;
        const vol2 = 0.3;
        const correlation = 0.4;
        
        const portfolioVariance = Math.pow(weight1, 2) * Math.pow(vol1, 2) + 
                                 Math.pow(weight2, 2) * Math.pow(vol2, 2) + 
                                 2 * weight1 * weight2 * correlation * vol1 * vol2;
        const portfolioVol = Math.sqrt(portfolioVariance);
        
        return {
            question: `Portfolio volatility: 50% Asset A (σ=20%), 50% Asset B (σ=30%), correlation=0.4.`,
            answer: portfolioVol,
            explanation: `σ_p = √(w₁²σ₁² + w₂²σ₂² + 2w₁w₂ρσ₁σ₂) = √(${portfolioVariance.toFixed(6)}) = ${portfolioVol.toFixed(4)}`,
            topic: 'portfolio',
            difficulty: 'medium'
        };
    }
    
    static generateHestonProblem() {
        const kappa = 1.0;
        const theta = 0.04;
        const sigma_v = 0.3;
        const v0 = 0.05;
        const T = 1.0;
        
        const expectedVariance = theta + (v0 - theta) * Math.exp(-kappa * T);
        
        return {
            question: `Heston model: κ=${kappa}, θ=${theta}, σ_v=${sigma_v}, v₀=${v0}. Expected variance after ${T} year?`,
            answer: expectedVariance,
            explanation: `E[v_T] = θ + (v₀ - θ)e^(-κT) = ${theta} + (${v0} - ${theta})e^(-${kappa}×${T}) = ${expectedVariance.toFixed(4)}`,
            topic: 'volatility',
            difficulty: 'hard'
        };
    }
    
    static generateLookbackOptionProblem() {
        const spot = 100;
        const strike = 100;
        const T = 0.25;
        const r = 0.05;
        const sigma = 0.2;
        const numPaths = 1000;
        
        const lookbackPrice = MathUtils.lookbackOptionPrice(spot, strike, T, r, sigma, 'fixed-call', numPaths);
        
        return {
            question: `Price a fixed-strike lookback call: S=$${spot}, K=$${strike}, T=${T}y, r=5%, σ=20%.`,
            answer: lookbackPrice,
            explanation: `Lookback call price (Monte Carlo): $${lookbackPrice.toFixed(4)}`,
            topic: 'exotic',
            difficulty: 'hard'
        };
    }
    
    static generateOptimizationProblem() {
        const returns = [0.08, 0.12];
        const vols = [0.15, 0.25];
        const correlation = 0.3;
        const targetReturn = 0.10;
        
        // Calculate optimal weights for target return
        const w1 = (targetReturn - returns[1]) / (returns[0] - returns[1]);
        const w2 = 1 - w1;
        
        return {
            question: `Find weight in Asset A to achieve 10% return: r₁=8%, r₂=12%.`,
            answer: w1,
            explanation: `w₁ = (r_target - r₂)/(r₁ - r₂) = (0.10 - 0.12)/(0.08 - 0.12) = ${w1.toFixed(4)}`,
            topic: 'portfolio',
            difficulty: 'hard'
        };
    }
}

// Enhanced UI Controller with Real-Time Analytics - Industry Grade
class UIController {
    static init() {
        // Performance monitoring
        const initStart = performance.now();
        
        try {
            this.setupEventListeners();
            this.renderFormulas();
            this.initializePlots();
            this.initializeRealTimeAnalytics();
            this.setupPerformanceMonitoring();
            
            // Record initialization time
            window.QuantZPerformance.metrics.initTime = performance.now() - initStart;
            console.log(`QuantZ initialized in ${window.QuantZPerformance.metrics.initTime.toFixed(2)}ms`);
            
        } catch (error) {
            console.error('Failed to initialize QuantZ:', error);
            this.showErrorMessage('System initialization failed. Please refresh the page.');
        }
    }
    
    static initializeRealTimeAnalytics() {
        // Generate initial FI dashboard metrics
        this.updateMarketMetrics();
        
        // Set up periodic updates (every 5 seconds for demo)
        setInterval(() => {
            this.updateMarketMetrics();
        }, 5000);
    }
    
    static updateMarketMetrics() {
        try {
            // Prefer curve-based live metrics if curve exists
            const curve = window.__W3_CURVE__ || [];
            const lvl10 = curve.find(p=>Math.abs(p.T - 10) < 1e-8)?.z || 0.05;
            const lvl2 = curve.find(p=>Math.abs(p.T - 2) < 1e-8)?.z || 0.04;
            const slope = (lvl10 - lvl2) * 10000; // in bps
            const dv01 = curve.length ? curve.filter(p=>p.T<=10).reduce((s,p)=>s + p.df*0.5,0)/10000 : 50/10000;
            const credit = 100 + Math.round((Math.random()-0.5)*10); // toy spread in bps
            
            const levelEl = document.getElementById('curve-level');
            const slopeEl = document.getElementById('curve-slope');
            const irrEl = document.getElementById('irr-risk');
            const creditEl = document.getElementById('credit-spread');
            if (levelEl) levelEl.textContent = (lvl10*100).toFixed(2) + '%';
            if (slopeEl) slopeEl.textContent = slope.toFixed(0) + ' bps';
            if (irrEl) irrEl.textContent = (dv01*1_000_000).toFixed(0); // DV01 per $1mm
            if (creditEl) creditEl.textContent = credit + ' bps';
            
            // Add visual indicators for changes
            this.addChangeIndicator('curve-level', (Math.random()-0.5)*0.001);
            this.addChangeIndicator('curve-slope', (Math.random()-0.5)*1);
            this.addChangeIndicator('irr-risk', (Math.random()-0.5)*10);
            
        } catch (error) {
            console.error('Failed to update market metrics:', error);
        }
    }
    
    static generateMarketData() {
        // Simulate realistic market data with some persistence
        const baseVol = 0.15 + Math.random() * 0.25;
        const volChange = (Math.random() - 0.5) * 0.02;
        
        return {
            volatility: Math.max(0.05, Math.min(0.8, baseVol + volChange)),
            var: Math.max(0.001, Math.random() * 0.05),
            sharpe: -2 + Math.random() * 4, // Can be negative
            maxDD: Math.random() * 0.3,
            volChange: volChange,
            varChange: (Math.random() - 0.5) * 0.01,
            sharpeChange: (Math.random() - 0.5) * 0.1
        };
    }
    
    static addChangeIndicator(elementId, change) {
        const element = document.getElementById(elementId);
        if (!element) return;
        
        // Remove existing classes
        element.classList.remove('metric-up', 'metric-down');
        
        // Add appropriate class
        if (Math.abs(change) > 0.001) {
            element.classList.add(change > 0 ? 'metric-up' : 'metric-down');
            
            // Remove class after animation
            setTimeout(() => {
                element.classList.remove('metric-up', 'metric-down');
            }, 1000);
        }
    }
    
    static setupPerformanceMonitoring() {
        // Monitor calculation performance
        window.QuantZPerformance.measureCalculation = (name, fn) => {
            const start = performance.now();
            const result = fn();
            const duration = performance.now() - start;
            
            if (!window.QuantZPerformance.metrics.calculations) {
                window.QuantZPerformance.metrics.calculations = {};
            }
            
            window.QuantZPerformance.metrics.calculations[name] = {
                duration: duration,
                timestamp: Date.now()
            };
            
            // Warn if calculation takes too long
            if (duration > 100) {
                console.warn(`Slow calculation detected: ${name} took ${duration.toFixed(2)}ms`);
            }
            
            return result;
        };
    }
    
    static showErrorMessage(message) {
        // Professional error display
        const errorDiv = document.createElement('div');
        errorDiv.className = 'error-notification';
        errorDiv.innerHTML = `
            <div class="error-content">
                <strong>Error:</strong> ${message}
                <button onclick="this.parentElement.parentElement.remove()" class="error-close">×</button>
            </div>
        `;
        document.body.appendChild(errorDiv);
        
        // Auto-remove after 10 seconds
        setTimeout(() => {
            if (errorDiv.parentElement) {
                errorDiv.remove();
            }
        }, 10000);
    }
    
    static showSuccessMessage(message) {
        // Professional success display
        const successDiv = document.createElement('div');
        successDiv.className = 'success-notification';
        successDiv.innerHTML = `
            <div class="success-content">
                <strong>Success:</strong> ${message}
                <button onclick="this.parentElement.parentElement.remove()" class="success-close">×</button>
            </div>
        `;
        document.body.appendChild(successDiv);
        
        // Auto-remove after 5 seconds
        setTimeout(() => {
            if (successDiv.parentElement) {
                successDiv.remove();
            }
        }, 5000);
    }
    
    static setupEventListeners() {
        // Arbitrage Detection
        const detectArbitrageBtn = document.getElementById('detect-arbitrage');
        if (detectArbitrageBtn) {
            detectArbitrageBtn.addEventListener('click', () => this.detectArbitrage());
        }
        
        // Risk-Neutral Pricing
        const calculatePriceBtn = document.getElementById('calculate-price');
        if (calculatePriceBtn) {
            calculatePriceBtn.addEventListener('click', () => this.calculateRiskNeutralPrice());
        }
        
        // Stochastic Process Simulation
        const simulateProcessBtn = document.getElementById('simulate-process');
        if (simulateProcessBtn) {
            simulateProcessBtn.addEventListener('click', () => this.simulateStochasticProcess());
        }
        
        // Binomial Tree
        const generateTreeBtn = document.getElementById('generate-tree');
        if (generateTreeBtn) {
            generateTreeBtn.addEventListener('click', () => this.generateBinomialTree());
        }
        
        // Option Pricing
        const priceOptionBtn = document.getElementById('price-option');
        if (priceOptionBtn) {
            priceOptionBtn.addEventListener('click', () => this.priceOption());
        }
        
        // Greeks and Hedging
        const simulateHedgingBtn = document.getElementById('simulate-hedging');
        if (simulateHedgingBtn) {
            simulateHedgingBtn.addEventListener('click', () => this.simulateHedging());
        }
        
        // Monte Carlo
        const runMonteCarloBtn = document.getElementById('run-monte-carlo');
        if (runMonteCarloBtn) {
            runMonteCarloBtn.addEventListener('click', () => this.runMonteCarlo());
        }
        
        // Week 2 - Exotic Options Event Listeners
        const priceAsianBtn = document.getElementById('price-asian-option');
        if (priceAsianBtn) {
            priceAsianBtn.addEventListener('click', () => this.priceAsianOption());
        }
        
        const analyzeBarrierBtn = document.getElementById('analyze-barrier');
        if (analyzeBarrierBtn) {
            analyzeBarrierBtn.addEventListener('click', () => this.analyzeBarrierOption());
        }
        
        const simulateLookbackBtn = document.getElementById('simulate-lookback');
        if (simulateLookbackBtn) {
            simulateLookbackBtn.addEventListener('click', () => this.simulateLookbackOption());
        }
        
        // Week 2 - Volatility Modeling Event Listeners
        const simulateGarchBtn = document.getElementById('simulate-garch');
        if (simulateGarchBtn) {
            simulateGarchBtn.addEventListener('click', () => this.simulateGarch());
        }
        
        const buildSurfaceBtn = document.getElementById('build-surface');
        if (buildSurfaceBtn) {
            buildSurfaceBtn.addEventListener('click', () => this.buildVolatilitySurface());
        }
        
        // Update range input displays
         this.setupRangeInputs();
         
         // Market Microstructure
        const simulateOrderBtn = document.getElementById('simulate-order');
        if (simulateOrderBtn) {
            simulateOrderBtn.addEventListener('click', () => this.simulateOrderBook());
        }
        
        // Case Studies
        document.querySelectorAll('.case-study-btn').forEach(btn => {
            btn.addEventListener('click', (e) => this.showCaseStudy(e.target.dataset.case));
        });
        
        // Practice Problems
        const generateProblemBtn = document.getElementById('generate-problem');
        if (generateProblemBtn) {
            generateProblemBtn.addEventListener('click', () => this.generateNewProblem());
        }
        
        const checkAnswerBtn = document.getElementById('check-answer');
        if (checkAnswerBtn) {
            checkAnswerBtn.addEventListener('click', () => this.checkAnswer());
        }
    }
    
    static renderFormulas() {
        // Risk-neutral pricing formula
        if (typeof katex !== 'undefined') {
            const formulas = {
                'risk-neutral-formula': 'V_0 = e^{-rT} \\mathbb{E}^Q[V_T]',
                'brownian-formula': 'dW_t \\sim N(0, dt)',
                'martingale-formula': '\\mathbb{E}[X_{t+s} | \\mathcal{F}_t] = X_t',
                'random-walk-formula': 'X_{n+1} = X_n + \\epsilon_{n+1}',
                'delta-formula': '\\Delta = \\frac{\\partial V}{\\partial S}',
                'gamma-formula': '\\Gamma = \\frac{\\partial^2 V}{\\partial S^2}',
                'theta-formula': '\\Theta = \\frac{\\partial V}{\\partial t}',
                'vega-formula': '\\nu = \\frac{\\partial V}{\\partial \\sigma}',
                'black-scholes-pde': '\\frac{\\partial V}{\\partial t} + \\frac{1}{2}\\sigma^2 S^2 \\frac{\\partial^2 V}{\\partial S^2} + rS\\frac{\\partial V}{\\partial S} - rV = 0'
            };
            
            Object.entries(formulas).forEach(([id, formula]) => {
                const element = document.getElementById(id);
                if (element) {
                    katex.render(formula, element, {
                        throwOnError: false,
                        displayMode: true
                    });
                }
            });
        }
    }
    
    static initializePlots() {
        // Initialize empty plot containers
        const plotContainers = [
            'stochastic-plot',
            'binomial-tree',
            'hedging-plot',
            'monte-carlo-plot',
            'orderbook-plot',
            'case-study-simulation'
        ];
        
        plotContainers.forEach(id => {
            const container = document.getElementById(id);
            if (container) {
                container.innerHTML = '<div style="display: flex; align-items: center; justify-content: center; height: 100%; color: #888;">Click the button above to generate visualization</div>';
            }
        });
    }
    
    static detectArbitrage() {
        const priceA = parseFloat(document.getElementById('asset-price-a').value);
        const priceB = parseFloat(document.getElementById('asset-price-b').value);
        const exchangeRate = parseFloat(document.getElementById('exchange-rate').value);
        
        const adjustedPriceB = priceB * exchangeRate;
        const arbitrageOpportunity = Math.abs(priceA - adjustedPriceB);
        const threshold = 0.01; // 1 cent threshold
        
        const resultDiv = document.getElementById('arbitrage-result');
        
        if (arbitrageOpportunity > threshold) {
            const strategy = priceA > adjustedPriceB ? 
                `Buy Asset B at $${priceB.toFixed(2)}, sell Asset A at $${priceA.toFixed(2)}` :
                `Buy Asset A at $${priceA.toFixed(2)}, sell Asset B at $${priceB.toFixed(2)}`;
            
            resultDiv.innerHTML = `
                <div class="text-success">
                    <h4>Arbitrage Opportunity Detected!</h4>
                    <p><strong>Profit per unit:</strong> $${arbitrageOpportunity.toFixed(4)}</p>
                    <p><strong>Strategy:</strong> ${strategy}</p>
                    <p><strong>Adjusted Price B:</strong> $${adjustedPriceB.toFixed(4)}</p>
                </div>
            `;
        } else {
            resultDiv.innerHTML = `
                <div class="text-success">
                    <h4>✅ No Arbitrage</h4>
                    <p>Price difference: $${arbitrageOpportunity.toFixed(4)} (below threshold)</p>
                    <p>Market appears efficient - no risk-free profit opportunities.</p>
                </div>
            `;
        }
    }
    
    static calculateRiskNeutralPrice() {
        const S = parseFloat(document.getElementById('spot-price').value);
        const K = parseFloat(document.getElementById('strike-price').value);
        const r = parseFloat(document.getElementById('risk-free-rate').value) / 100;
        const T = parseFloat(document.getElementById('time-to-expiry').value);
        
        // Simple binomial model for demonstration
        const sigma = 0.2; // Assumed volatility
        const n = 100; // Number of steps
        
        const callPrice = MathUtils.binomialOptionPrice(S, K, T, r, sigma, n, 'call');
        const putPrice = MathUtils.binomialOptionPrice(S, K, T, r, sigma, n, 'put');
        
        const resultDiv = document.getElementById('pricing-result');
        resultDiv.innerHTML = `
            <div>
                <h4>Risk-Neutral Option Prices</h4>
                <p><strong>Call Option:</strong> $${callPrice.toFixed(4)}</p>
                <p><strong>Put Option:</strong> $${putPrice.toFixed(4)}</p>
                <p><strong>Put-Call Parity Check:</strong> ${(callPrice - putPrice + K * Math.exp(-r * T) - S).toFixed(6)}</p>
                <p class="text-muted">Using binomial model with σ=20%, n=100 steps</p>
            </div>
        `;
    }
    
    static simulateStochasticProcess() {
        try {
            const processTypeElement = document.getElementById('process-type');
            const numPathsElement = document.getElementById('num-paths');
            const timeStepsElement = document.getElementById('time-steps');
            const volatilityElement = document.getElementById('volatility');
            
            const processType = processTypeElement ? processTypeElement.value : 'brownian';
            const numPaths = numPathsElement ? parseInt(numPathsElement.value) || 5 : 5;
            const timeSteps = timeStepsElement ? parseInt(timeStepsElement.value) || 100 : 100;
            const volatility = volatilityElement ? parseFloat(volatilityElement.value) || 0.2 : 0.2;
            
            console.log(`Simulating ${processType} with ${numPaths} paths, ${timeSteps} steps, volatility ${volatility}`);
            
            let paths;
            const T = 1; // 1 year
            
            switch (processType) {
                case 'brownian':
                    paths = StochasticProcesses.brownianMotion(timeSteps, T, numPaths);
                    break;
                case 'geometric':
                    paths = StochasticProcesses.geometricBrownianMotion(100, 0.05, volatility, timeSteps, T, numPaths);
                    break;
                case 'random-walk':
                    paths = StochasticProcesses.randomWalk(timeSteps, numPaths);
                    break;
            case 'mean-reverting':
                paths = StochasticProcesses.meanRevertingProcess(100, 0.5, 100, volatility * 10, timeSteps, T, numPaths);
                break;
            default:
                paths = StochasticProcesses.brownianMotion(timeSteps, T, numPaths);
        }
        
        this.plotStochasticPaths(paths, processType);
        } catch (error) {
            console.error('Error in simulateStochasticProcess:', error);
            const plotElement = document.getElementById('stochastic-plot');
            if (plotElement) {
                plotElement.innerHTML = '<div style="color: #ff6b6b; text-align: center; padding: 20px;">Error simulating stochastic process. Please check the console for details.</div>';
            }
        }
    }
    
    static plotStochasticPaths(paths, processType) {
        if (typeof Plotly === 'undefined') {
            console.error('Plotly is not loaded');
            document.getElementById('stochastic-plot').innerHTML = '<div style="color: #ff6b6b; text-align: center; padding: 20px;">Error: Plotly library not loaded. Please refresh the page.</div>';
            return;
        }
        
        const traces = paths.map((path, index) => ({
            x: path.map((_, i) => i),
            y: path,
            type: 'scatter',
            mode: 'lines',
            name: `Path ${index + 1}`,
            line: { width: 1.5, color: `hsl(${index * 360 / paths.length}, 70%, 50%)` }
        }));
        
        const layout = {
            title: `${processType.replace('-', ' ').toUpperCase()} Simulation`,
            xaxis: { title: 'Time Steps' },
            yaxis: { title: 'Value' },
            paper_bgcolor: '#1e1e2e',
            plot_bgcolor: '#2a2a3e',
            font: { color: '#ffffff' },
            showlegend: paths.length <= 10
        };
        
        try {
            Plotly.newPlot('stochastic-plot', traces, layout, { responsive: true });
        } catch (error) {
            console.error('Error plotting stochastic paths:', error);
            document.getElementById('stochastic-plot').innerHTML = '<div style="color: #ff6b6b; text-align: center; padding: 20px;">Error creating plot. Please try again.</div>';
        }
    }
    
    static generateBinomialTree() {
        const S0 = parseFloat(document.getElementById('initial-price').value);
        const u = parseFloat(document.getElementById('up-factor').value);
        const d = parseFloat(document.getElementById('down-factor').value);
        const n = parseInt(document.getElementById('tree-steps').value);
        
        const tree = this.buildBinomialTree(S0, u, d, n);
        this.plotBinomialTree(tree, n);
    }
    
    static buildBinomialTree(S0, u, d, n) {
        const tree = [];
        
        for (let i = 0; i <= n; i++) {
            tree[i] = [];
            for (let j = 0; j <= i; j++) {
                tree[i][j] = S0 * Math.pow(u, i - j) * Math.pow(d, j);
            }
        }
        
        return tree;
    }
    
    static plotBinomialTree(tree, n) {
        const traces = [];
        const annotations = [];
        
        // Plot nodes
        for (let i = 0; i <= n; i++) {
            for (let j = 0; j <= i; j++) {
                const x = i;
                const y = i - 2 * j;
                
                traces.push({
                    x: [x],
                    y: [y],
                    mode: 'markers',
                    marker: { size: 12, color: '#e94560' },
                    showlegend: false
                });
                
                annotations.push({
                    x: x,
                    y: y,
                    text: tree[i][j].toFixed(2),
                    showarrow: false,
                    font: { color: '#ffffff', size: 10 }
                });
                
                // Draw connections
                if (i < n) {
                    // Up move
                    traces.push({
                        x: [x, x + 1],
                        y: [y, y + 1],
                        mode: 'lines',
                        line: { color: '#0f3460', width: 2 },
                        showlegend: false
                    });
                    
                    // Down move
                    traces.push({
                        x: [x, x + 1],
                        y: [y, y - 1],
                        mode: 'lines',
                        line: { color: '#0f3460', width: 2 },
                        showlegend: false
                    });
                }
            }
        }
        
        const layout = {
            title: 'Binomial Price Tree',
            xaxis: { title: 'Time Steps' },
            yaxis: { title: 'Price Level' },
            paper_bgcolor: '#1e1e2e',
            plot_bgcolor: '#2a2a3e',
            font: { color: '#ffffff' },
            annotations: annotations,
            showlegend: false
        };
        
        Plotly.newPlot('binomial-tree', traces, layout, { responsive: true });
    }
    
    static priceOption() {
        const S = parseFloat(document.getElementById('option-spot').value);
        const K = parseFloat(document.getElementById('option-strike').value);
        const T = parseFloat(document.getElementById('option-time').value);
        const r = parseFloat(document.getElementById('option-rate').value) / 100;
        const sigma = parseFloat(document.getElementById('option-vol').value) / 100;
        
        const blackScholesPrice = MathUtils.blackScholes(S, K, T, r, sigma, 'call');
        const binomialPrice = MathUtils.binomialOptionPrice(S, K, T, r, sigma, 100, 'call');
        const greeks = MathUtils.calculateGreeks(S, K, T, r, sigma);
        
        document.getElementById('option-price-result').innerHTML = `
            <h4>Option Pricing Results</h4>
            <p><strong>Binomial Model:</strong> $${binomialPrice.toFixed(4)}</p>
            <p><strong>Convergence to Black-Scholes:</strong> ${Math.abs(blackScholesPrice - binomialPrice) < 0.01 ? '✅' : '❌'}</p>
            <div class="mt-2">
                <h5>Greeks:</h5>
                <p>Delta: ${greeks.delta.toFixed(4)}</p>
                <p>Gamma: ${greeks.gamma.toFixed(4)}</p>
                <p>Theta: ${greeks.theta.toFixed(4)}</p>
                <p>Vega: ${greeks.vega.toFixed(4)}</p>
            </div>
        `;
        
        document.getElementById('black-scholes-comparison').innerHTML = `
            <h4>Black-Scholes Comparison</h4>
            <p><strong>Analytical Price:</strong> $${blackScholesPrice.toFixed(4)}</p>
            <p><strong>Difference:</strong> $${Math.abs(blackScholesPrice - binomialPrice).toFixed(6)}</p>
            <p class="text-muted">As n → ∞, binomial converges to Black-Scholes</p>
        `;
    }
    
    static simulateHedging() {
        const S0 = parseFloat(document.getElementById('hedge-spot').value);
        const optionsPosition = parseInt(document.getElementById('hedge-options').value);
        const frequency = document.getElementById('hedge-frequency').value;
        
        // Simulate stock price path
        const T = 0.25; // 3 months
        const sigma = 0.2;
        const r = 0.05;
        const K = S0; // ATM option
        
        let rehedgeSteps;
        switch (frequency) {
            case 'daily': rehedgeSteps = 63; break; // ~3 months of trading days
            case 'hourly': rehedgeSteps = 63 * 8; break; // 8 hours per day
            case 'continuous': rehedgeSteps = 1000; break;
        }
        
        const dt = T / rehedgeSteps;
        const stockPath = [S0];
        const hedgeRatio = [];
        const portfolioValue = [];
        
        let currentStock = S0;
        
        for (let i = 0; i <= rehedgeSteps; i++) {
            const timeToExpiry = T - i * dt;
            
            if (timeToExpiry > 0) {
                const greeks = MathUtils.calculateGreeks(currentStock, K, timeToExpiry, r, sigma);
                hedgeRatio.push(greeks.delta * optionsPosition);
                
                const optionValue = MathUtils.blackScholes(currentStock, K, timeToExpiry, r, sigma, 'call');
                const portfolioVal = optionsPosition * optionValue - hedgeRatio[i] * currentStock;
                portfolioValue.push(portfolioVal);
            }
            
            if (i < rehedgeSteps) {
                const dW = MathUtils.randomNormal(0, Math.sqrt(dt));
                currentStock = currentStock * Math.exp((r - 0.5 * sigma * sigma) * dt + sigma * dW);
                stockPath.push(currentStock);
            }
        }
        
        this.plotHedgingSimulation(stockPath, hedgeRatio, portfolioValue, frequency);
    }
    
    static plotHedgingSimulation(stockPath, hedgeRatio, portfolioValue, frequency) {
        const timeAxis = stockPath.map((_, i) => i);
        
        const traces = [
            {
                x: timeAxis,
                y: stockPath,
                type: 'scatter',
                mode: 'lines',
                name: 'Stock Price',
                yaxis: 'y',
                line: { color: '#e94560' }
            },
            {
                x: timeAxis.slice(0, -1),
                y: hedgeRatio,
                type: 'scatter',
                mode: 'lines',
                name: 'Hedge Ratio (Delta)',
                yaxis: 'y2',
                line: { color: '#0f3460' }
            }
        ];
        
        const layout = {
            title: `Delta Hedging Simulation (${frequency} rebalancing)`,
            xaxis: { title: 'Time Steps' },
            yaxis: { title: 'Stock Price ($)', side: 'left' },
            yaxis2: {
                title: 'Hedge Ratio',
                side: 'right',
                overlaying: 'y'
            },
            paper_bgcolor: '#1e1e2e',
            plot_bgcolor: '#2a2a3e',
            font: { color: '#ffffff' }
        };
        
        Plotly.newPlot('hedging-plot', traces, layout, { responsive: true });
    }
    
    static runMonteCarlo() {
        try {
            const numSimsElement = document.getElementById('mc-simulations');
            const optionTypeElement = document.getElementById('mc-option-type');
            
            const numSims = numSimsElement ? parseInt(numSimsElement.value) || 10000 : 10000;
            const optionType = optionTypeElement ? optionTypeElement.value : 'european-call';
            
            console.log(`Running Monte Carlo with ${numSims} simulations for ${optionType}`);
            
            // Standard parameters
            const S = 100, K = 100, T = 0.25, r = 0.05, sigma = 0.2;
            
            let result;
            
            switch (optionType) {
                case 'european-call':
                    result = MonteCarloEngine.europeanOption(S, K, T, r, sigma, numSims, 'call');
                    break;
                case 'european-put':
                    result = MonteCarloEngine.europeanOption(S, K, T, r, sigma, numSims, 'put');
                    break;
                case 'asian-call':
                    result = { price: MonteCarloEngine.asianOption(S, K, T, r, sigma, numSims, 50, 'call') };
                    break;
                case 'barrier-call':
                    result = { price: MonteCarloEngine.barrierOption(S, K, T, r, sigma, 110, numSims, 'up-and-out', 'call') };
                    break;
                default:
                    result = MonteCarloEngine.europeanOption(S, K, T, r, sigma, numSims, 'call');
            }
            
            const analytical = MathUtils.blackScholes(S, K, T, r, sigma, optionType.includes('call') ? 'call' : 'put');
            
            const resultElement = document.getElementById('monte-carlo-result');
            if (resultElement) {
                resultElement.innerHTML = `
                    <h4>Monte Carlo Results</h4>
                    <p><strong>Simulated Price:</strong> $${result.price.toFixed(4)}</p>
                    ${result.standardError ? `<p><strong>Standard Error:</strong> $${result.standardError.toFixed(4)}</p>` : ''}
                    ${optionType.includes('european') ? `<p><strong>Analytical Price:</strong> $${analytical.toFixed(4)}</p>` : ''}
                    <p><strong>Number of Simulations:</strong> ${numSims.toLocaleString()}</p>
                `;
            }
            
            if (result.payoffs) {
                this.plotMonteCarloResults(result.payoffs);
            }
        } catch (error) {
            console.error('Error in runMonteCarlo:', error);
            const resultElement = document.getElementById('monte-carlo-result');
            if (resultElement) {
                resultElement.innerHTML = '<div style="color: #ff6b6b; text-align: center; padding: 20px;">Error running Monte Carlo simulation. Please check the console for details.</div>';
            }
        }
    }
    
    static plotMonteCarloResults(payoffs) {
        const trace = {
            x: payoffs,
            type: 'histogram',
            nbinsx: 50,
            marker: { color: '#0f3460' },
            name: 'Payoff Distribution'
        };
        
        const layout = {
            title: 'Monte Carlo Payoff Distribution',
            xaxis: { title: 'Payoff ($)' },
            yaxis: { title: 'Frequency' },
            paper_bgcolor: '#1e1e2e',
            plot_bgcolor: '#2a2a3e',
            font: { color: '#ffffff' }
        };
        
        Plotly.newPlot('monte-carlo-plot', [trace], layout, { responsive: true });
    }
    
    static simulateOrderBook() {
        const orderSize = parseInt(document.getElementById('order-size').value);
        const volatility = parseFloat(document.getElementById('market-volatility').value);
        
        // Simulate order book with bid-ask spread
        const midPrice = 100;
        const baseSpread = 0.02 * volatility; // Spread increases with volatility
        
        const bids = [];
        const asks = [];
        
        // Generate order book levels
        for (let i = 1; i <= 10; i++) {
            const bidPrice = midPrice - baseSpread / 2 - (i - 1) * 0.01;
            const askPrice = midPrice + baseSpread / 2 + (i - 1) * 0.01;
            
            const bidSize = Math.floor(Math.random() * 1000 + 500);
            const askSize = Math.floor(Math.random() * 1000 + 500);
            
            bids.push({ price: bidPrice, size: bidSize });
            asks.push({ price: askPrice, size: askSize });
        }
        
        // Calculate market impact
        let remainingSize = orderSize;
        let totalCost = 0;
        let impactedLevels = [];
        
        for (let i = 0; i < asks.length && remainingSize > 0; i++) {
            const levelSize = Math.min(remainingSize, asks[i].size);
            totalCost += levelSize * asks[i].price;
            remainingSize -= levelSize;
            
            impactedLevels.push({
                price: asks[i].price,
                size: levelSize,
                remaining: asks[i].size - levelSize
            });
        }
        
        const avgPrice = totalCost / (orderSize - remainingSize);
        const slippage = avgPrice - midPrice;
        
        this.plotOrderBook(bids, asks, impactedLevels, midPrice, avgPrice, slippage);
    }
    
    static plotOrderBook(bids, asks, impactedLevels, midPrice, avgPrice, slippage) {
        const bidTrace = {
            x: bids.map(b => b.size),
            y: bids.map(b => b.price),
            type: 'bar',
            orientation: 'h',
            name: 'Bids',
            marker: { color: '#4caf50' },
            text: bids.map(b => `$${b.price.toFixed(2)}`),
            textposition: 'auto'
        };
        
        const askTrace = {
            x: asks.map(a => a.size),
            y: asks.map(a => a.price),
            type: 'bar',
            orientation: 'h',
            name: 'Asks',
            marker: { color: '#f44336' },
            text: asks.map(a => `$${a.price.toFixed(2)}`),
            textposition: 'auto'
        };
        
        const layout = {
            title: `Order Book Simulation<br>Slippage: $${slippage.toFixed(4)} | Avg Price: $${avgPrice.toFixed(4)}`,
            xaxis: { title: 'Order Size' },
            yaxis: { title: 'Price ($)' },
            paper_bgcolor: '#1e1e2e',
            plot_bgcolor: '#2a2a3e',
            font: { color: '#ffffff' },
            barmode: 'relative'
        };
        
        Plotly.newPlot('orderbook-plot', [bidTrace, askTrace], layout, { responsive: true });
    }
    
    static showCaseStudy(caseType) {
        const caseStudyDetail = document.getElementById('case-study-detail');
        const caseStudyContent = document.getElementById('case-study-content');
        
        const cases = {
            ltcm: {
                title: 'Taper Tantrum (2013)',
                content: `
                    <h4>Curve Bear-Steepening Shock</h4>
                    <p><strong>Event:</strong> Fed taper guidance drove a rapid rise in yields.</p>
                    <p><strong>Impact:</strong> Large negative bond returns; steepening of 2s10s.</p>
                    <p><strong>Lesson:</strong> Duration/convexity and curve-shape risk matter.</p>
                    <h5>Simulation</h5>
                    <p>We apply a +30 bps shock at 2Y increasing linearly to +100 bps at 10Y and show before/after curves and sample 5Y swap P&L.</p>
                `
            },
            cip: {
                title: 'LIBOR-OIS Spread Blowout (2008)',
                content: `
                    <h4>Funding Stress and Basis</h4>
                    <p><strong>Event:</strong> Interbank funding stress widened LIBOR-OIS basis.</p>
                    <p><strong>Impact:</strong> Discounting vs forwarding split; collateral and CSA effects.</p>
                    <p><strong>Lesson:</strong> Multi-curve framework and basis risk management.</p>
                    <h5>Simulation</h5>
                    <p>We generate a spread time series showing a regime shift and discuss implications for discount vs forward curves.</p>
                `
            },
            flash: {
                title: 'Yield Curve Inversion Episodes',
                content: `
                    <h4>2s10s Inversion and Slope Risk</h4>
                    <p><strong>Event:</strong> 2Y-10Y spread turns negative.</p>
                    <p><strong>Impact:</strong> Repricing of growth/inflation; curve trades and hedging shifts.</p>
                    <p><strong>Lesson:</strong> Key-rate DV01, slope exposure, and scenario analysis.</p>
                    <h5>Simulation</h5>
                    <p>We simulate a 2s10s spread path crossing below zero and highlight slope risk.</p>
                `
            }
        };
        
        const selectedCase = cases[caseType];
        if (selectedCase) {
            caseStudyContent.innerHTML = selectedCase.content;
            caseStudyDetail.classList.remove('hidden');
            
            // Simulate some data for the case study
            this.simulateCaseStudyData(caseType);
        }
    }
    
    static simulateCaseStudyData(caseType) {
        // Generate relevant simulation data for each case study
        const container = document.getElementById('case-study-simulation');
        
        switch (caseType) {
            case 'ltcm':
                this.simulateTaperTantrumCurve();
                break;
            case 'cip':
                this.simulateLiborOIS();
                break;
            case 'flash':
                this.simulateYieldInversion();
                break;
        }
    }
    static simulateTaperTantrumCurve() {
        const base = window.__W3_CURVE__ || [
            { T: 2, df: Math.exp(-0.04*2), z: 0.04 },
            { T: 5, df: Math.exp(-0.045*5), z: 0.045 },
            { T: 10, df: Math.exp(-0.05*10), z: 0.05 }
        ];
        // Shock: +30 bps at 2Y linearly to +100 bps at 10Y
        const shock = (T) => 0.003 + (T - 2) * (0.010 - 0.003) / (10 - 2);
        const shocked = base.map(p => {
            const add = p.T <= 2 ? 0.003 : (p.T >= 10 ? 0.010 : shock(p.T));
            const z = p.z + add;
            return { T: p.T, z, df: Math.exp(-z * p.T) };
        });
        // Plot curves
        const traces = [
            { x: base.map(p=>p.T), y: base.map(p=>p.z*100), type: 'scatter', mode: 'lines+markers', name: 'Zero Base (%)' },
            { x: shocked.map(p=>p.T), y: shocked.map(p=>p.z*100), type: 'scatter', mode: 'lines+markers', name: 'Zero Shocked (%)' }
        ];
        const layout = { title: 'Taper Tantrum: Bear-Steepening Shock', xaxis: { title: 'Maturity (years)' }, yaxis: { title: 'Zero Rate (%)' }, paper_bgcolor: '#1e1e2e', plot_bgcolor: '#2a2a3e', font: { color: '#ffffff' } };
        Plotly.newPlot('case-study-simulation', traces, layout, { responsive: true });
        // Show sample 5Y swap P&L
        const pnl = (() => {
            const pv0 = IRPricers.priceSwap({ notional: 1000000, fixedRate: base.find(p=>p.T===5)?.z || 0.045, tenorYears: 5, frequency: 'Semiannual', curve: base }).pv;
            const pv1 = IRPricers.priceSwap({ notional: 1000000, fixedRate: (base.find(p=>p.T===5)?.z||0.045), tenorYears: 5, frequency: 'Semiannual', curve: shocked }).pv;
            return pv1 - pv0;
        })();
        const content = document.getElementById('case-study-content');
        if (content) content.innerHTML += `<p class="mt-2"><strong>Sample 5Y Swap P&L (pay-fixed):</strong> $${pnl.toFixed(2)}</p>`;
    }
    
    static simulateLiborOIS() {
        // Simulate LIBOR-OIS spread over time with blowout
        const months = 180; // 15 years
        const spread = [];
        const crisis = 60; // crisis start
        
        for (let i = 0; i < months; i++) {
            let s;
            if (i < crisis) {
                s = Math.max(0, MathUtils.randomNormal(10, 3)); // ~10 bps
            } else {
                s = Math.max(0, MathUtils.randomNormal(120, 40)); // blowout ~120 bps
            }
            spread.push(s);
        }
        
        const trace = {
            x: Array.from({length: months}, (_, i) => i),
            y: spread,
            type: 'scatter',
            mode: 'lines',
            name: 'LIBOR-OIS (bps)',
            line: { color: '#e94560' }
        };
        
        const layout = {
            title: 'LIBOR-OIS Spread Blowout (2008)',
            xaxis: { title: 'Months from Start' },
            yaxis: { title: 'Spread (basis points)' },
            paper_bgcolor: '#1e1e2e',
            plot_bgcolor: '#2a2a3e',
            font: { color: '#ffffff' },
            shapes: [{
                type: 'line',
                x0: crisis,
                x1: crisis,
                y0: Math.min(...spread),
                y1: Math.max(...spread),
                line: { color: '#ff9800', width: 2, dash: 'dash' }
            }],
            annotations: [{
                x: crisis,
                y: Math.max(...spread) * 0.8,
                text: 'Crisis',
                showarrow: true,
                arrowcolor: '#ff9800'
            }]
        };
        
        Plotly.newPlot('case-study-simulation', [trace], layout, { responsive: true });
    }
    static simulateYieldInversion() {
        // Simulate 2s10s spread crossing below zero
        const months = 120;
        const spread = [];
        for (let i = 0; i < months; i++) {
            const trend = i < 60 ? 80 - i : -20 - (i-60)*0.5; // bps
            spread.push(trend + MathUtils.randomNormal(0, 5));
        }
        const trace = { x: Array.from({length: months}, (_,i)=>i), y: spread, type: 'scatter', mode: 'lines', name: '2s10s (bps)', line: { color: '#e94560' } };
        const layout = { title: 'Yield Curve Inversion (2s10s)', xaxis: { title: 'Months' }, yaxis: { title: 'Basis Points' }, paper_bgcolor: '#1e1e2e', plot_bgcolor: '#2a2a3e', font: { color: '#ffffff' }, shapes: [{ type: 'line', x0: 0, x1: months, y0: 0, y1: 0, line: { color: '#888', dash: 'dot' } }] };
        Plotly.newPlot('case-study-simulation', [trace], layout, { responsive: true });
    }
    
    static generateNewProblem() {
        try {
            const difficultyElement = document.getElementById('problem-difficulty');
            const topicElement = document.getElementById('problem-topic');
            
            const difficulty = difficultyElement ? difficultyElement.value : 'easy';
            const topic = topicElement ? topicElement.value : 'arbitrage';
            
            console.log(`Generating ${difficulty} problem on ${topic}`);
            
            currentProblem = ProblemGenerator.generateProblem(difficulty, topic);
            
            const problemStatementElement = document.getElementById('problem-statement');
            if (problemStatementElement) {
                problemStatementElement.innerHTML = `
                    <h4>Problem ${problemHistory.length + 1} (${currentProblem.difficulty} - ${currentProblem.topic})</h4>
                    <p>${currentProblem.question}</p>
                `;
            }
            
            const answerInputElement = document.getElementById('answer-input');
            if (answerInputElement) {
                answerInputElement.value = '';
                answerInputElement.focus();
            }
            
            const feedbackElement = document.getElementById('problem-feedback');
            if (feedbackElement) {
                feedbackElement.innerHTML = '';
            }
        } catch (error) {
            console.error('Error generating new problem:', error);
            const problemStatementElement = document.getElementById('problem-statement');
            if (problemStatementElement) {
                problemStatementElement.innerHTML = '<div style="color: #ff6b6b; text-align: center; padding: 20px;">Error generating problem. Please try again.</div>';
            }
        }
    }
    
    static checkAnswer() {
        if (!currentProblem) {
            alert('Please generate a problem first!');
            return;
        }
        
        const userAnswer = parseFloat(document.getElementById('answer-input').value);
        const tolerance = Math.abs(currentProblem.answer) * 0.01; // 1% tolerance
        const isCorrect = Math.abs(userAnswer - currentProblem.answer) <= tolerance;
        
        const feedback = document.getElementById('problem-feedback');
        
        if (isCorrect) {
            feedback.innerHTML = `
                <div class="text-success">
                    <h5>✅ Correct!</h5>
                    <p><strong>Your answer:</strong> ${userAnswer.toFixed(4)}</p>
                    <p><strong>Expected:</strong> ${currentProblem.answer.toFixed(4)}</p>
                    <p><strong>Explanation:</strong> ${currentProblem.explanation}</p>
                </div>
            `;
        } else {
            feedback.innerHTML = `
                <div class="text-danger">
                    <h5>❌ Incorrect</h5>
                    <p><strong>Your answer:</strong> ${userAnswer.toFixed(4)}</p>
                    <p><strong>Correct answer:</strong> ${currentProblem.answer.toFixed(4)}</p>
                    <p><strong>Explanation:</strong> ${currentProblem.explanation}</p>
                </div>
            `;
        }
        
        // Add to history
        problemHistory.push({
            ...currentProblem,
            userAnswer: userAnswer,
            correct: isCorrect,
            timestamp: new Date()
        });
        
        this.updateProblemHistory();
    }
    
    static updateProblemHistory() {
        const historyContainer = document.getElementById('problem-history-list');
        
        if (!historyContainer) {
            console.error('Problem history container not found');
            return;
        }
        
        if (problemHistory.length === 0) {
            historyContainer.innerHTML = '<p class="text-muted">No problems solved yet.</p>';
            return;
        }
        
        const correctCount = problemHistory.filter(p => p.correct).length;
        const accuracy = (correctCount / problemHistory.length * 100).toFixed(1);
        
        historyContainer.innerHTML = `
            <h5>Performance Summary</h5>
            <p><strong>Problems Solved:</strong> ${problemHistory.length}</p>
            <p><strong>Accuracy:</strong> ${accuracy}% (${correctCount}/${problemHistory.length})</p>
            
            <h6>Recent Problems:</h6>
            <div class="problem-history-list">
                ${problemHistory.slice(-5).reverse().map((problem, index) => `
                    <div class="problem-history-item ${problem.correct ? 'correct' : 'incorrect'}">
                        <span class="problem-number">#${problemHistory.length - index}</span>
                        <span class="problem-topic">${problem.topic}</span>
                        <span class="problem-result">${problem.correct ? '✅' : '❌'}</span>
                    </div>
                `).join('')}
            </div>
        `;
    }
    
    // Week 2 Specific Functions - Exotic Options
    static priceAsianOption() {
        try {
            const spot = parseFloat(document.getElementById('asian-spot').value);
            const strike = parseFloat(document.getElementById('asian-strike').value);
            const observations = parseInt(document.getElementById('asian-observations').value);
            
            const T = 0.25; // 3 months
            const r = 0.05; // 5% risk-free rate
            const sigma = 0.2; // 20% volatility
            
            // Price Asian option using Monte Carlo
            const asianPrice = MathUtils.asianOptionPrice(spot, strike, T, r, sigma, observations, 'call');
            const europeanPrice = MathUtils.blackScholes(spot, strike, T, r, sigma, 'call');
            
            const resultDiv = document.getElementById('asian-result');
            resultDiv.innerHTML = `
                <div>
                    <h4>Asian Option Pricing Results</h4>
                    <p><strong>Asian Call Price:</strong> $${asianPrice.toFixed(4)}</p>
                    <p><strong>European Call Price:</strong> $${europeanPrice.toFixed(4)}</p>
                    <p><strong>Discount:</strong> ${((1 - asianPrice / europeanPrice) * 100).toFixed(2)}%</p>
                    <p><strong>Observation Points:</strong> ${observations}</p>
                    <p class="text-muted">Asian options are cheaper due to averaging effect reducing volatility</p>
                </div>
            `;
        } catch (error) {
            console.error('Error pricing Asian option:', error);
            const resultDiv = document.getElementById('asian-result');
            if (resultDiv) {
                resultDiv.innerHTML = '<div style="color: #ff6b6b;">Error pricing Asian option. Please check inputs.</div>';
            }
        }
    }
    
    static analyzeBarrierOption() {
        try {
            const spot = parseFloat(document.getElementById('barrier-spot').value);
            const barrier = parseFloat(document.getElementById('barrier-level').value);
            const barrierType = document.getElementById('barrier-type').value;
            const rebate = parseFloat(document.getElementById('barrier-rebate').value);
            
            const K = spot; // ATM option
            const T = 0.25; // 3 months
            const r = 0.05; // 5% risk-free rate
            const sigma = 0.2; // 20% volatility
            
            // Price barrier option
            const barrierPrice = MathUtils.barrierOptionPrice(spot, K, T, r, sigma, barrier, barrierType, rebate);
            const vanillaPrice = MathUtils.blackScholes(spot, K, T, r, sigma, 'call');
            
            // Calculate probability of barrier breach
            const timeToHit = Math.abs(Math.log(barrier / spot)) / (0.5 * sigma * sigma);
            const breachProb = barrierType.includes('up') ? 
                (spot < barrier ? Math.exp(-2 * Math.log(barrier / spot) * r / (sigma * sigma)) : 1) :
                (spot > barrier ? Math.exp(-2 * Math.log(spot / barrier) * r / (sigma * sigma)) : 1);
            
            const resultDiv = document.getElementById('barrier-result');
            resultDiv.innerHTML = `
                <div>
                    <h4>Barrier Option Analysis</h4>
                    <p><strong>Barrier Option Price:</strong> $${barrierPrice.toFixed(4)}</p>
                    <p><strong>Vanilla Option Price:</strong> $${vanillaPrice.toFixed(4)}</p>
                    <p><strong>Price Difference:</strong> $${(vanillaPrice - barrierPrice).toFixed(4)}</p>
                    <p><strong>Barrier Level:</strong> $${barrier.toFixed(2)}</p>
                    <p><strong>Barrier Type:</strong> ${barrierType}</p>
                    <p><strong>Rebate:</strong> $${rebate.toFixed(2)}</p>
                    <p><strong>Est. Breach Probability:</strong> ${(breachProb * 100).toFixed(1)}%</p>
                    <p class="text-muted">Barrier options provide cost-effective exposure with knockout risk</p>
                </div>
            `;
        } catch (error) {
            console.error('Error analyzing barrier option:', error);
            const resultDiv = document.getElementById('barrier-result');
            if (resultDiv) {
                resultDiv.innerHTML = '<div style="color: #ff6b6b;">Error analyzing barrier option. Please check inputs.</div>';
            }
        }
    }
    
    static simulateLookbackOption() {
        try {
            const spot = parseFloat(document.getElementById('lookback-spot').value);
            const strike = parseFloat(document.getElementById('lookback-strike').value);
            const lookbackType = document.getElementById('lookback-type').value;
            const numPaths = parseInt(document.getElementById('lookback-paths').value);
            
            const T = 0.25; // 3 months
            const r = 0.05; // 5% risk-free rate
            const sigma = 0.2; // 20% volatility
            
            // Price lookback option using Monte Carlo
            const lookbackPrice = MathUtils.lookbackOptionPrice(spot, strike, T, r, sigma, lookbackType, numPaths);
            const europeanPrice = MathUtils.blackScholes(spot, strike, T, r, sigma, lookbackType.includes('call') ? 'call' : 'put');
            
            // Calculate theoretical bounds
            const upperBound = lookbackType.includes('floating') ? spot : Math.max(europeanPrice * 1.5, lookbackPrice);
            const premium = lookbackPrice / europeanPrice;
            
            const resultDiv = document.getElementById('lookback-result');
            resultDiv.innerHTML = `
                <div>
                    <h4>Lookback Option Simulation</h4>
                    <p><strong>Lookback Option Price:</strong> $${lookbackPrice.toFixed(4)}</p>
                    <p><strong>European Option Price:</strong> $${europeanPrice.toFixed(4)}</p>
                    <p><strong>Premium Ratio:</strong> ${premium.toFixed(2)}x</p>
                    <p><strong>Option Type:</strong> ${lookbackType}</p>
                    <p><strong>Monte Carlo Paths:</strong> ${numPaths.toLocaleString()}</p>
                    <p><strong>Theoretical Value:</strong> Perfect timing eliminates regret</p>
                    <p class="text-muted">Lookback options provide optimal exercise timing but command high premiums</p>
                </div>
            `;
        } catch (error) {
            console.error('Error simulating lookback option:', error);
            const resultDiv = document.getElementById('lookback-result');
            if (resultDiv) {
                resultDiv.innerHTML = '<div style="color: #ff6b6b;">Error simulating lookback option. Please check inputs.</div>';
            }
        }
    }
    
    // Week 2 Specific Functions - Volatility Modeling
    static simulateGarch() {
        try {
            const omega = parseFloat(document.getElementById('garch-omega').value);
            const alpha = parseFloat(document.getElementById('garch-alpha').value);
            const beta = parseFloat(document.getElementById('garch-beta').value);
            const periods = parseInt(document.getElementById('garch-periods').value);
            
            // Validate GARCH parameters
            if (alpha + beta >= 1) {
                alert('GARCH parameters invalid: α + β must be < 1 for stationarity');
                return;
            }
            
            // Simulate GARCH process
            const garchData = VolatilityModels.garchSimulation(omega, alpha, beta, periods);
            
            // Plot using Chart.js
            this.plotGarchData(garchData, periods);
            
        } catch (error) {
            console.error('Error simulating GARCH:', error);
            const canvas = document.getElementById('garch-plot');
            if (canvas) {
                const ctx = canvas.getContext('2d');
                ctx.clearRect(0, 0, canvas.width, canvas.height);
                ctx.fillStyle = '#ff6b6b';
                ctx.font = '16px Arial';
                ctx.fillText('Error simulating GARCH. Please check parameters.', 10, 50);
            }
        }
    }
    
    static plotGarchData(garchData, periods) {
        const canvas = document.getElementById('garch-plot');
        const ctx = canvas.getContext('2d');
        
        // Clear previous chart
        if (chartInstances['garch']) {
            chartInstances['garch'].destroy();
        }
        
        const timeLabels = Array.from({length: periods}, (_, i) => i + 1);
        
        chartInstances['garch'] = new Chart(ctx, {
            type: 'line',
            data: {
                labels: timeLabels,
                datasets: [{
                    label: 'Returns',
                    data: garchData.returns,
                    borderColor: '#e94560',
                    backgroundColor: 'rgba(233, 69, 96, 0.1)',
                    borderWidth: 1,
                    yAxisID: 'y'
                }, {
                    label: 'Volatility',
                    data: garchData.volatilities,
                    borderColor: '#0f3460',
                    backgroundColor: 'rgba(15, 52, 96, 0.1)',
                    borderWidth: 2,
                    yAxisID: 'y1'
                }]
            },
            options: {
                responsive: true,
                plugins: {
                    title: {
                        display: true,
                        text: 'GARCH(1,1) Simulation: Returns and Volatility Clustering',
                        color: '#ffffff'
                    },
                    legend: {
                        labels: {
                            color: '#ffffff'
                        }
                    }
                },
                scales: {
                    x: {
                        title: {
                            display: true,
                            text: 'Time Period',
                            color: '#ffffff'
                        },
                        ticks: {
                            color: '#ffffff'
                        },
                        grid: {
                            color: '#444'
                        }
                    },
                    y: {
                        type: 'linear',
                        display: true,
                        position: 'left',
                        title: {
                            display: true,
                            text: 'Returns',
                            color: '#ffffff'
                        },
                        ticks: {
                            color: '#ffffff'
                        },
                        grid: {
                            color: '#444'
                        }
                    },
                    y1: {
                        type: 'linear',
                        display: true,
                        position: 'right',
                        title: {
                            display: true,
                            text: 'Volatility',
                            color: '#ffffff'
                        },
                        ticks: {
                            color: '#ffffff'
                        },
                        grid: {
                            drawOnChartArea: false,
                            color: '#444'
                        }
                    }
                }
            }
        });
    }
    
    static buildVolatilitySurface() {
        try {
            const spot = parseFloat(document.getElementById('vol-surface-spot').value);
            const rate = parseFloat(document.getElementById('vol-surface-rate').value) / 100;
            const strikeMin = parseFloat(document.getElementById('vol-surface-strike-min').value);
            const strikeMax = parseFloat(document.getElementById('vol-surface-strike-max').value);
            const maxMaturity = parseFloat(document.getElementById('vol-surface-maturity').value);
            const model = document.getElementById('vol-surface-model').value;
            
            // Generate strike and maturity grids
            const strikes = [];
            const maturities = [];
            
            for (let k = strikeMin; k <= strikeMax; k += 5) {
                strikes.push(k);
            }
            
            for (let t = 0.25; t <= maxMaturity; t += 0.25) {
                maturities.push(t);
            }
            
            // Build volatility surface
            const surface = VolatilityModels.buildVolatilitySurface(spot, rate, strikes, maturities, model);
            
            // Display results
            const resultDiv = document.getElementById('vol-surface-result');
            resultDiv.innerHTML = `
                <h4>Volatility Surface: ${model.toUpperCase()} Model</h4>
                <p><strong>Spot Price:</strong> $${spot}</p>
                <p><strong>Strike Range:</strong> $${strikeMin} - $${strikeMax}</p>
                <p><strong>Maturity Range:</strong> ${maturities[0]} - ${maxMaturity} years</p>
                <p><strong>Surface Points:</strong> ${strikes.length} × ${maturities.length}</p>
            `;
            
            // Plot 3D surface
            this.plotVolatilitySurface(strikes, maturities, surface, model);
            
        } catch (error) {
            console.error('Error building volatility surface:', error);
            const resultDiv = document.getElementById('vol-surface-result');
            if (resultDiv) {
                resultDiv.innerHTML = '<div style="color: #ff6b6b;">Error building volatility surface. Please check inputs.</div>';
            }
        }
    }
    
    static plotVolatilitySurface(strikes, maturities, surface, model) {
        if (typeof Plotly === 'undefined') {
            console.error('Plotly is not loaded');
            return;
        }
        
        const trace = {
            x: strikes,
            y: maturities,
            z: surface,
            type: 'surface',
            colorscale: 'Viridis',
            showscale: true,
            colorbar: {
                title: 'Implied Volatility',
                titlefont: { color: '#ffffff' },
                tickfont: { color: '#ffffff' }
            }
        };
        
        const layout = {
            title: `${model.toUpperCase()} Volatility Surface`,
            scene: {
                xaxis: { 
                    title: 'Strike Price',
                    titlefont: { color: '#ffffff' },
                    tickfont: { color: '#ffffff' }
                },
                yaxis: { 
                    title: 'Time to Maturity (years)',
                    titlefont: { color: '#ffffff' },
                    tickfont: { color: '#ffffff' }
                },
                zaxis: { 
                    title: 'Implied Volatility',
                    titlefont: { color: '#ffffff' },
                    tickfont: { color: '#ffffff' }
                },
                bgcolor: '#2a2a3e'
            },
            paper_bgcolor: '#1e1e2e',
            font: { color: '#ffffff' }
        };
        
        Plotly.newPlot('vol-surface-plot', [trace], layout, { responsive: true });
    }
    
    static setupRangeInputs() {
        // Add event listeners for range inputs to display current values
        const rangeInputs = document.querySelectorAll('input[type="range"]');
        rangeInputs.forEach(input => {
            const displayValue = () => {
                const label = input.previousElementSibling;
                if (label && label.tagName === 'LABEL') {
                    const originalText = label.textContent.split(':')[0];
                    label.textContent = `${originalText}: ${input.value}`;
                }
            };
            
            // Initial display
            displayValue();
            
            // Update on change
            input.addEventListener('input', displayValue);
        });
    }
}

// Market Data Simulator
class MarketDataSimulator {
    static generateRealisticPrices(symbol, days = 252) {
        const prices = [100]; // Start at $100
        const returns = [];
        
        // Market parameters
        const annualDrift = 0.08; // 8% annual return
        const annualVol = 0.25; // 25% annual volatility
        const dt = 1 / 252; // Daily time step
        
        for (let i = 1; i < days; i++) {
            const drift = annualDrift * dt;
            const diffusion = annualVol * Math.sqrt(dt) * MathUtils.randomNormal();
            const return_ = drift + diffusion;
            
            returns.push(return_);
            prices.push(prices[i-1] * Math.exp(return_));
        }
        
        return { prices, returns };
    }
    
    static generateCorrelatedAssets(numAssets, days = 252, correlation = 0.3) {
        const assets = [];
        const baseReturns = [];
        
        // Generate base random returns
        for (let i = 0; i < days - 1; i++) {
            baseReturns.push(MathUtils.randomNormal());
        }
        
        for (let asset = 0; asset < numAssets; asset++) {
            const prices = [100];
            const returns = [];
            
            for (let i = 0; i < days - 1; i++) {
                // Correlated return = correlation * base + sqrt(1-correlation^2) * independent
                const independentReturn = MathUtils.randomNormal();
                const correlatedReturn = correlation * baseReturns[i] + 
                    Math.sqrt(1 - correlation * correlation) * independentReturn;
                
                const scaledReturn = 0.08 / 252 + 0.25 / Math.sqrt(252) * correlatedReturn;
                returns.push(scaledReturn);
                prices.push(prices[i] * Math.exp(scaledReturn));
            }
            
            assets.push({ prices, returns, symbol: `Asset${asset + 1}` });
        }
        
        return assets;
    }
}

// Advanced Risk Management & Portfolio Analytics - Industry Grade
class RiskMetrics {
    // Value at Risk with multiple methods
    static calculateVaR(returns, confidence = 0.05, method = 'historical') {
        return MathUtils.safeCalculation(() => {
            MathUtils.validateInput(confidence, 'Confidence level', 0.001, 0.999);
            
            if (returns.length < 10) {
                throw new Error('Insufficient data for VaR calculation (minimum 10 observations)');
            }
            
            switch (method.toLowerCase()) {
                case 'historical':
                    return this.historicalVaR(returns, confidence);
                case 'parametric':
                    return this.parametricVaR(returns, confidence);
                case 'monte_carlo':
                    return this.monteCarloVaR(returns, confidence);
                default:
                    return this.historicalVaR(returns, confidence);
            }
        }, 0, 'VaR calculation failed');
    }
    
    static historicalVaR(returns, confidence) {
        const sortedReturns = [...returns].sort((a, b) => a - b);
        const index = Math.floor(confidence * sortedReturns.length);
        return -sortedReturns[index]; // Return positive value for loss
    }
    
    static parametricVaR(returns, confidence) {
        const mean = returns.reduce((sum, r) => sum + r, 0) / returns.length;
        const variance = returns.reduce((sum, r) => sum + Math.pow(r - mean, 2), 0) / (returns.length - 1);
        const std = Math.sqrt(variance);
        const zScore = MathUtils.normalInverseCDF(confidence);
        return -(mean + zScore * std);
    }
    
    static monteCarloVaR(returns, confidence, simulations = 10000) {
        const mean = returns.reduce((sum, r) => sum + r, 0) / returns.length;
        const variance = returns.reduce((sum, r) => sum + Math.pow(r - mean, 2), 0) / (returns.length - 1);
        const std = Math.sqrt(variance);
        
        const simulatedReturns = [];
        for (let i = 0; i < simulations; i++) {
            simulatedReturns.push(MathUtils.randomNormal(mean, std));
        }
        
        return this.historicalVaR(simulatedReturns, confidence);
    }
    
    // Conditional Value at Risk (Expected Shortfall)
    static calculateCVaR(returns, confidence = 0.05) {
        return MathUtils.safeCalculation(() => {
            const var_ = this.calculateVaR(returns, confidence, 'historical');
            const exceedances = returns.filter(r => -r >= var_);
            
            if (exceedances.length === 0) {
                return var_;
            }
            
            return exceedances.reduce((sum, r) => sum - r, 0) / exceedances.length;
        }, 0, 'CVaR calculation failed');
    }
    
    // Advanced drawdown metrics
    static calculateDrawdownMetrics(prices) {
        return MathUtils.safeCalculation(() => {
            if (prices.length < 2) {
                throw new Error('Insufficient price data');
            }
            
            let maxDrawdown = 0;
            let peak = prices[0];
            let peakIndex = 0;
            let troughIndex = 0;
            let maxDuration = 0;
            let currentDuration = 0;
            let drawdownPeriods = [];
            let isInDrawdown = false;
            let drawdownStart = 0;
            
            for (let i = 1; i < prices.length; i++) {
                if (prices[i] > peak) {
                    // New peak
                    if (isInDrawdown) {
                        // End of drawdown period
                        drawdownPeriods.push({
                            start: drawdownStart,
                            end: i - 1,
                            duration: i - 1 - drawdownStart,
                            depth: maxDrawdown
                        });
                        isInDrawdown = false;
                    }
                    peak = prices[i];
                    peakIndex = i;
                    currentDuration = 0;
                } else {
                    // Potential drawdown
                    if (!isInDrawdown) {
                        isInDrawdown = true;
                        drawdownStart = peakIndex;
                    }
                    
                    const drawdown = (peak - prices[i]) / peak;
                    currentDuration = i - peakIndex;
                    
                    if (drawdown > maxDrawdown) {
                        maxDrawdown = drawdown;
                        troughIndex = i;
                    }
                    
                    if (currentDuration > maxDuration) {
                        maxDuration = currentDuration;
                    }
                }
            }
            
            return {
                maxDrawdown: maxDrawdown,
                maxDuration: maxDuration,
                peakIndex: peakIndex,
                troughIndex: troughIndex,
                drawdownPeriods: drawdownPeriods,
                avgDrawdown: drawdownPeriods.length > 0 ? 
                    drawdownPeriods.reduce((sum, dd) => sum + dd.depth, 0) / drawdownPeriods.length : 0,
                avgDuration: drawdownPeriods.length > 0 ? 
                    drawdownPeriods.reduce((sum, dd) => sum + dd.duration, 0) / drawdownPeriods.length : 0
            };
        }, { maxDrawdown: 0, maxDuration: 0 }, 'Drawdown calculation failed');
    }
    
    // Advanced performance metrics
    static calculatePerformanceMetrics(returns, riskFreeRate = 0.02, benchmark = null) {
        return MathUtils.safeCalculation(() => {
            if (returns.length < 2) {
                throw new Error('Insufficient return data');
            }
            
            const annualRiskFree = riskFreeRate / MATH_CONSTANTS.TRADING_DAYS;
            const excessReturns = returns.map(r => r - annualRiskFree);
            const mean = returns.reduce((sum, r) => sum + r, 0) / returns.length;
            const variance = returns.reduce((sum, r) => sum + Math.pow(r - mean, 2), 0) / (returns.length - 1);
            const std = Math.sqrt(variance);
            const skewness = this.calculateSkewness(returns);
            const kurtosis = this.calculateKurtosis(returns);
            
            // Annualized metrics
            const annualizedReturn = mean * MATH_CONSTANTS.TRADING_DAYS;
            const annualizedVol = std * MATH_CONSTANTS.SQRT_TRADING_DAYS;
            const sharpeRatio = excessReturns.reduce((sum, r) => sum + r, 0) / excessReturns.length * MATH_CONSTANTS.TRADING_DAYS / annualizedVol;
            
            // Risk-adjusted metrics
            const sortino = this.calculateSortino(returns, riskFreeRate);
            const calmar = this.calculateCalmar(returns);
            const var95 = this.calculateVaR(returns, 0.05);
            const cvar95 = this.calculateCVaR(returns, 0.05);
            
            let beta = null, alpha = null, treynor = null, informationRatio = null;
            if (benchmark) {
                const regression = this.calculateRegression(returns, benchmark);
                beta = regression.beta;
                alpha = regression.alpha * MATH_CONSTANTS.TRADING_DAYS;
                treynor = excessReturns.reduce((sum, r) => sum + r, 0) / excessReturns.length * MATH_CONSTANTS.TRADING_DAYS / beta;
                informationRatio = this.calculateInformationRatio(returns, benchmark);
            }
            
            return {
                // Return metrics
                totalReturn: (returns.reduce((prod, r) => prod * (1 + r), 1) - 1),
                annualizedReturn: annualizedReturn,
                volatility: annualizedVol,
                skewness: skewness,
                kurtosis: kurtosis,
                
                // Risk metrics
                var95: var95,
                cvar95: cvar95,
                maxDrawdown: this.calculateMaxDrawdown(returns.map((r, i) => returns.slice(0, i + 1).reduce((prod, ret) => prod * (1 + ret), 100))),
                
                // Risk-adjusted metrics
                sharpeRatio: sharpeRatio,
                sortinoRatio: sortino,
                calmarRatio: calmar,
                treynorRatio: treynor,
                informationRatio: informationRatio,
                
                // Market-relative metrics
                beta: beta,
                alpha: alpha,
                
                // Additional metrics
                ulcerIndex: this.calculateUlcerIndex(returns),
                gainToPainRatio: this.calculateGainToPainRatio(returns)
            };
        }, {}, 'Performance metrics calculation failed');
    }
    
    // Helper methods for advanced metrics
    static calculateSkewness(returns) {
        const mean = returns.reduce((sum, r) => sum + r, 0) / returns.length;
        const variance = returns.reduce((sum, r) => sum + Math.pow(r - mean, 2), 0) / returns.length;
        const std = Math.sqrt(variance);
        const skew = returns.reduce((sum, r) => sum + Math.pow((r - mean) / std, 3), 0) / returns.length;
        return skew;
    }
    
    static calculateKurtosis(returns) {
        const mean = returns.reduce((sum, r) => sum + r, 0) / returns.length;
        const variance = returns.reduce((sum, r) => sum + Math.pow(r - mean, 2), 0) / returns.length;
        const std = Math.sqrt(variance);
        const kurt = returns.reduce((sum, r) => sum + Math.pow((r - mean) / std, 4), 0) / returns.length - 3;
        return kurt;
    }
    
    static calculateSortino(returns, riskFreeRate = 0.02) {
        const target = riskFreeRate / MATH_CONSTANTS.TRADING_DAYS;
        const excessReturns = returns.map(r => r - target);
        const downside = excessReturns.filter(r => r < 0);
        
        if (downside.length === 0) return Infinity;
        
        const downsideDeviation = Math.sqrt(downside.reduce((sum, r) => sum + r * r, 0) / returns.length);
        const meanExcess = excessReturns.reduce((sum, r) => sum + r, 0) / returns.length;
        
        return (meanExcess * MATH_CONSTANTS.TRADING_DAYS) / (downsideDeviation * MATH_CONSTANTS.SQRT_TRADING_DAYS);
    }
    
    static calculateCalmar(returns) {
        const annualReturn = returns.reduce((sum, r) => sum + r, 0) / returns.length * MATH_CONSTANTS.TRADING_DAYS;
        const cumReturns = returns.map((r, i) => returns.slice(0, i + 1).reduce((prod, ret) => prod * (1 + ret), 1));
        const maxDD = this.calculateMaxDrawdown(cumReturns.map(r => r * 100));
        
        return maxDD > 0 ? annualReturn / maxDD : Infinity;
    }
    
    static calculateRegression(dependent, independent) {
        const n = Math.min(dependent.length, independent.length);
        const meanX = independent.slice(0, n).reduce((sum, x) => sum + x, 0) / n;
        const meanY = dependent.slice(0, n).reduce((sum, y) => sum + y, 0) / n;
        
        let numerator = 0, denominator = 0;
        for (let i = 0; i < n; i++) {
            numerator += (independent[i] - meanX) * (dependent[i] - meanY);
            denominator += Math.pow(independent[i] - meanX, 2);
        }
        
        const beta = denominator !== 0 ? numerator / denominator : 0;
        const alpha = meanY - beta * meanX;
        
        return { alpha, beta };
    }
    
    static calculateInformationRatio(returns, benchmark) {
        const n = Math.min(returns.length, benchmark.length);
        const activeReturns = returns.slice(0, n).map((r, i) => r - benchmark[i]);
        const meanActive = activeReturns.reduce((sum, r) => sum + r, 0) / n;
        const trackingError = Math.sqrt(activeReturns.reduce((sum, r) => sum + Math.pow(r - meanActive, 2), 0) / (n - 1));
        
        return trackingError > 0 ? (meanActive * MATH_CONSTANTS.TRADING_DAYS) / (trackingError * MATH_CONSTANTS.SQRT_TRADING_DAYS) : 0;
    }
    
    static calculateUlcerIndex(returns) {
        const cumReturns = returns.map((r, i) => returns.slice(0, i + 1).reduce((prod, ret) => prod * (1 + ret), 1));
        let runningMax = cumReturns[0];
        let squaredDrawdowns = 0;
        
        for (let i = 1; i < cumReturns.length; i++) {
            runningMax = Math.max(runningMax, cumReturns[i]);
            const drawdown = (runningMax - cumReturns[i]) / runningMax;
            squaredDrawdowns += drawdown * drawdown;
        }
        
        return Math.sqrt(squaredDrawdowns / cumReturns.length) * 100;
    }
    
    static calculateGainToPainRatio(returns) {
        const positiveReturns = returns.filter(r => r > 0).reduce((sum, r) => sum + r, 0);
        const negativeReturns = Math.abs(returns.filter(r => r < 0).reduce((sum, r) => sum + r, 0));
        
        return negativeReturns > 0 ? positiveReturns / negativeReturns : Infinity;
    }
    
    // Legacy methods for compatibility
    static calculateMaxDrawdown(prices) {
        return this.calculateDrawdownMetrics(prices).maxDrawdown;
    }
    
    static calculateSharpeRatio(returns, riskFreeRate = 0.02) {
        return this.calculatePerformanceMetrics(returns, riskFreeRate).sharpeRatio;
    }
}

// Initialize the application
document.addEventListener('DOMContentLoaded', function() {
    UIController.init();
    
    // Add some initial content to empty sections
    const welcomeMessage = document.getElementById('welcome-message');
    if (welcomeMessage) {
        welcomeMessage.innerHTML = `
            <p>Welcome to QuantZ Week 1 Orientation! This interactive platform will guide you through the foundational concepts of quantitative finance.</p>
            <p>Use the navigation above to explore different sections, or scroll down to begin with the core pillars of quant finance.</p>
        `;
    }
    
    // Initialize problem system
    const problemStatement = document.getElementById('problem-statement');
    if (problemStatement) {
        problemStatement.innerHTML = '<p class="text-muted">Click "Generate New Problem" to start practicing!</p>';
    }
    
    // Add keyboard shortcuts
    document.addEventListener('keydown', function(e) {
        // Enter key in answer input
        if (e.target.id === 'answer-input' && e.key === 'Enter') {
            UIController.checkAnswer();
        }
        
        // Ctrl+G for new problem
        if (e.ctrlKey && e.key === 'g') {
            e.preventDefault();
            UIController.generateNewProblem();
        }
    });
    
    console.log('QuantZ Week 1 Orientation Platform Initialized');
    console.log('Available modules: Arbitrage Detection, Risk-Neutral Pricing, Stochastic Processes, Option Pricing, Monte Carlo, Market Microstructure, Case Studies, Practice Problems');
});

// ==========================
// Week 3 Additions (Fixed Income)
// ==========================

class DayCount {
    static yearFraction(days, basis) {
        switch (basis) {
            case 'ACT/360': return days / 360;
            case 'ACT/365': return days / 365;
            case '30/360': return days / 360; // simplified
            default: return days / 365;
        }
    }
    static tenorToYears(tenor) {
        const t = tenor.trim().toUpperCase();
        if (t.endsWith('M')) return parseInt(t) / 12;
        if (t.endsWith('Y')) return parseInt(t);
        return parseFloat(t);
    }
}

class CurveBuilder {
    static parseDeposits(input) {
        if (!input) return [];
        return input.split(',').map(s => s.trim()).filter(Boolean).map(p => {
            const [tenor, rateStr] = p.split(':');
            return { T: DayCount.tenorToYears(tenor), r: parseFloat(rateStr) / 100 };
        }).sort((a,b) => a.T - b.T);
    }
    static parseFRAs(input) {
        if (!input) return [];
        // format: 1x4=5.35
        return input.split(',').map(s => s.trim()).filter(Boolean).map(item => {
            const [fwd, rateStr] = item.split('=');
            const [s, e] = fwd.split('x').map(x => parseInt(x));
            return { start: s/12, end: e/12, f: parseFloat(rateStr)/100 };
        }).sort((a,b) => a.start - b.start);
    }
    static parseSwaps(input) {
        if (!input) return [];
        return input.split(',').map(s => s.trim()).filter(Boolean).map(p => {
            const [tenor, rateStr] = p.split(':');
            return { T: DayCount.tenorToYears(tenor), S: parseFloat(rateStr) / 100 };
        }).sort((a,b) => a.T - b.T);
    }
    // Simple bootstrap of discount factors using deposits -> FRAs -> par swaps (fixed semiannual)
    static bootstrap({ deposits, fras, swaps, frequency = 2, interpolation = 'linear-zeros' }) {
        const dfs = new Map();
        // deposits as simple money-market: DF(T) = 1 / (1 + r*T)
        deposits.forEach(d => { dfs.set(+d.T.toFixed(8), 1 / (1 + d.r * d.T)); });
        // use FRAs: (1+f*(end-start)) = DF(start)/DF(end)
        fras.forEach(fra => {
            const start = +fra.start.toFixed(8);
            const end = +fra.end.toFixed(8);
            const tau = end - start;
            const dfStart = dfs.get(start) ?? Math.exp(-0.05 * start);
            const dfEnd = dfStart / (1 + fra.f * tau);
            dfs.set(end, dfEnd);
        });
        // par swaps: solve DF by coupon PV = 1 - DF(T)
        swaps.forEach(sw => {
            const T = sw.T;
            const S = sw.S;
            const n = Math.round(T * frequency);
            const tau = 1 / frequency;
            let pvCoupons = 0;
            for (let i = 1; i < n; i++) {
                const ti = +(i * tau).toFixed(8);
                if (!dfs.has(ti)) {
                    const keys = [...dfs.keys()].sort((a,b)=>a-b);
                    const prev = keys.filter(x => x < ti).slice(-1)[0];
                    const next = keys.find(x => x > ti);
                    if (prev == null || next == null) {
                        dfs.set(ti, Math.exp(-0.05 * ti));
                    } else {
                        const w = (ti - prev) / (next - prev);
                        const dfPrev = dfs.get(prev), dfNext = dfs.get(next);
                        if (interpolation === 'linear-df') {
                            dfs.set(ti, (1 - w) * dfPrev + w * dfNext);
                        } else {
                            const ln = (1 - w) * Math.log(dfPrev) + w * Math.log(dfNext);
                            dfs.set(ti, Math.exp(ln));
                        }
                    }
                }
                pvCoupons += tau * dfs.get(ti);
            }
            const Tkey = +(n * tau).toFixed(8);
            const dfT = (1 - S * pvCoupons) / (1 + S * tau);
            dfs.set(Tkey, dfT);
        });
        // convert to zero rates
        const points = [...dfs.keys()].sort((a,b)=>a-b).map(T => {
            const df = dfs.get(T);
            const z = -Math.log(df) / T;
            return { T, df, z };
        }).filter(p => isFinite(p.z));
        return points;
    }
    static forwardsFromCurve(curve) {
        const f = [];
        for (let i = 1; i < curve.length; i++) {
            const t1 = curve[i-1].T, t2 = curve[i].T;
            const df1 = curve[i-1].df, df2 = curve[i].df;
            const inst = Math.max(0, (Math.log(df1) - Math.log(df2)) / (t2 - t1));
            f.push({ T: (t1 + t2)/2, f: inst });
        }
        return f;
    }
}

class IRPricers {
    static priceSwap({ notional, fixedRate, tenorYears, frequency, curve }) {
        const tau = frequency === 'Quarterly' ? 0.25 : (frequency === 'Annual' ? 1.0 : 0.5);
        const n = Math.round(tenorYears / tau);
        let pvFixed = 0;
        let pvFloat = 1 - (curve.find(p => Math.abs(p.T - tenorYears) < 1e-8)?.df ?? Math.exp(-0.05 * tenorYears));
        for (let i = 1; i <= n; i++) {
            const t = +(i * tau).toFixed(8);
            const df = curve.find(p => Math.abs(p.T - t) < 1e-8)?.df ?? Math.exp(-0.05 * t);
            pvFixed += df * tau * fixedRate;
        }
        const pvPerNotional = pvFloat - pvFixed;
        const pv = notional * pvPerNotional;
        // DV01 ~ sum DF * tau / 10000 per notional
        const dv01PerNotional = (Array.from({length:n}, (_,i) => {
            const t = (i+1) * tau;
            const df = curve.find(p => Math.abs(p.T - t) < 1e-8)?.df ?? Math.exp(-0.05 * t);
            return df * tau;
        }).reduce((a,b)=>a+b,0)) / 10000;
        return { pv, pvPerNotional, dv01: dv01PerNotional * notional };
    }
    static blackCapFloor({ notional, strike, tenorYears, vol, forward, df, isCap=true, freq=0.25 }) {
        // Sum of caplets/floorlets using Black '76
        const n = Math.round(tenorYears / freq);
        let pv = 0;
        for (let i = 1; i <= n; i++) {
            const T = i * freq;
            const Fi = forward; // flat
            const D = Math.exp(-(-Math.log(df)) * (T / tenorYears)); // interpolate DF from overall df
            const sigma = vol;
            const std = sigma * Math.sqrt(T);
            const d1 = (Math.log(Fi/strike) + 0.5*std*std) / std;
            const d2 = d1 - std;
            const Nd1 = MathUtils.normalCDF(isCap ? d1 : -d1);
            const Nd2 = MathUtils.normalCDF(isCap ? d2 : -d2);
            const payoff = isCap ? (Fi*Nd1 - strike*Nd2) : (strike*Nd2 - Fi*Nd1);
            pv += D * freq * notional * payoff;
        }
        return { pv };
    }
    static fraPrice({ startMonths, endMonths, notional, curve }) {
        const s = startMonths/12, e = endMonths/12, tau = e - s;
        const dfs = (t) => curve.find(p=>Math.abs(p.T - t) < 1e-8)?.df ?? Math.exp(-0.05*t);
        const F = (dfs(s)/dfs(e) - 1) / tau;
        const pv = notional * F * tau * dfs(e);
        return { forward: F, pv };
    }
    static blackCapFloorNormal({ notional, strike, tenorYears, vol, forward, df, isCap=true, freq=0.25 }) {
        const n = Math.round(tenorYears / freq);
        let pv = 0;
        for (let i = 1; i <= n; i++) {
            const T = i * freq;
            const Fi = forward;
            const D = Math.exp(-(-Math.log(df)) * (T / tenorYears));
            const std = vol * Math.sqrt(T);
            const d = std > 0 ? (Fi - strike) / std : (Fi - strike) > 0 ? Infinity : -Infinity;
            const Nd = MathUtils.normalCDF(isCap ? d : -d);
            const nd = MathUtils.normalPDF(d);
            const payoff = isCap ? ((Fi - strike) * Nd + std * nd) : ((strike - Fi) * Nd + std * nd);
            pv += D * freq * notional * Math.max(0, payoff);
        }
        return { pv };
    }
    static keyRateDV01({ tenors, notional, fixedRate, tenorYears, frequency, curve }) {
        const base = IRPricers.priceSwap({ notional, fixedRate, tenorYears, frequency, curve });
        const bump = 0.0001;
        const results = [];
        tenors.forEach(T => {
            const bumped = curve.map(p => {
                if (Math.abs(p.T - T) < 1e-8) {
                    const zB = p.z + bump;
                    const dfB = Math.exp(-zB * p.T);
                    return { T: p.T, df: dfB, z: zB };
                }
                return p;
            });
            const pvB = IRPricers.priceSwap({ notional, fixedRate, tenorYears, frequency, curve: bumped });
            results.push({ T, dv01: pvB.pv - base.pv });
        });
        return results;
    }
}

class ShortRateModels {
    static simulateVasicek({ r0=0.03, kappa=0.5, theta=0.03, sigma=0.01, steps=252, T=1 }) {
        const dt = T/steps;
        const r = [r0];
        for (let i=1;i<=steps;i++) {
            const eps = MathUtils.randomNormal();
            const dr = kappa*(theta - r[i-1])*dt + sigma*Math.sqrt(dt)*eps;
            r.push(r[i-1] + dr);
        }
        return r;
    }
    static simulateCIR({ r0=0.03, kappa=0.5, theta=0.03, sigma=0.1, steps=252, T=1 }) {
        const dt = T/steps;
        const r = [r0];
        for (let i=1;i<=steps;i++) {
            const eps = MathUtils.randomNormal();
            const dr = kappa*(theta - r[i-1])*dt + sigma*Math.sqrt(Math.max(r[i-1],0))*Math.sqrt(dt)*eps;
            r.push(Math.max(0, r[i-1] + dr));
        }
        return r;
    }
    static priceZeroVasicek({ r, kappa, theta, sigma, t }) {
        const B = (1 - Math.exp(-kappa*t)) / kappa;
        const A = Math.exp((theta - (sigma*sigma)/(2*kappa*kappa))*(B - t) - (sigma*sigma)*(B*B)/(4*kappa));
        return A * Math.exp(-B * r);
    }
}

class XVA {
    static computeSimple({ hazard, recovery, funding, expectedPositiveExposure, df }) {
        const LGD = 1 - recovery;
        const CVA = LGD * hazard * expectedPositiveExposure * df;
        const DVA = (1 - recovery) * hazard * expectedPositiveExposure * df * 0.5; // toy
        const FVA = funding * expectedPositiveExposure * df * 0.5;
        return { CVA, DVA, FVA, total: CVA - DVA + FVA };
    }
}

class Week3Controller {
    static attach() {
        const byId = id => document.getElementById(id);
        const buildCurveBtn = byId('build-curve');
        if (buildCurveBtn) buildCurveBtn.addEventListener('click', () => {
            try {
                const deposits = CurveBuilder.parseDeposits(byId('deposits').value);
                const fras = CurveBuilder.parseFRAs(byId('fras').value);
                const swaps = CurveBuilder.parseSwaps(byId('swaps').value);
                const interpolation = byId('interpolation') ? byId('interpolation').value : 'linear-zeros';
                const curve = CurveBuilder.bootstrap({ deposits, fras, swaps, frequency: 2, interpolation });
                const summary = byId('curve-summary');
                if (summary) {
                    summary.innerHTML = `<h4>Curve Summary</h4><p>Points: ${curve.length}</p><p>Last zero: ${(curve[curve.length-1].z*100).toFixed(2)}%</p>`;
                }
                const plot = byId('curve-plot');
                if (plot && typeof Plotly !== 'undefined') {
                    Plotly.newPlot('curve-plot', [
                        { x: curve.map(p=>p.T), y: curve.map(p=>p.z*100), type: 'scatter', mode: 'lines+markers', name: 'Zero Rate (%)' },
                        { x: curve.map(p=>p.T), y: curve.map(p=>p.df), type: 'scatter', mode: 'lines', name: 'Discount Factor', yaxis: 'y2' }
                    ], {
                        title: 'Bootstrap Yield Curve',
                        xaxis: { title: 'Maturity (years)' },
                        yaxis: { title: 'Zero Rate (%)' },
                        yaxis2: { title: 'DF', overlaying: 'y', side: 'right' },
                        paper_bgcolor: '#1e1e2e', plot_bgcolor: '#2a2a3e', font: { color: '#ffffff' }
                    }, { responsive: true });
                }
                const fwd = CurveBuilder.forwardsFromCurve(curve);
                const fplot = byId('forward-plot');
                if (fplot && typeof Plotly !== 'undefined') {
                    Plotly.newPlot('forward-plot', [{ x: fwd.map(p=>p.T), y: fwd.map(p=>p.f*100), type: 'scatter', mode: 'lines', name: 'Instantaneous Forward (%)' }], {
                        title: 'Forward Curve', xaxis: { title: 'Maturity (years)' }, yaxis: { title: 'f(t) (%)' }, paper_bgcolor: '#1e1e2e', plot_bgcolor: '#2a2a3e', font: { color: '#ffffff' }
                    }, { responsive: true });
                }
                // store for later
                window.__W3_CURVE__ = curve;
            } catch (e) {
                console.error(e);
                const summary = byId('curve-summary');
                if (summary) summary.innerHTML = '<div style="color:#ff6b6b;">Curve build failed. Check inputs.</div>';
            }
        });
        const exportBtn = byId('export-curve');
        if (exportBtn) exportBtn.addEventListener('click', () => {
            const curve = window.__W3_CURVE__ || [];
            const csv = ['T,DF,Zero'];
            curve.forEach(p => csv.push(`${p.T},${p.df},${p.z}`));
            const blob = new Blob([csv.join('\n')], { type: 'text/csv' });
            const url = URL.createObjectURL(blob);
            const a = document.createElement('a'); a.href = url; a.download = 'curve.csv'; a.click(); URL.revokeObjectURL(url);
        });
        const priceSwapBtn = byId('price-swap');
        if (priceSwapBtn) priceSwapBtn.addEventListener('click', () => {
            const curve = window.__W3_CURVE__ || [];
            const notional = parseFloat(byId('swap-notional').value);
            const fixedRate = parseFloat(byId('swap-fixed-rate').value)/100;
            const tenor = parseFloat(byId('swap-tenor').value);
            const freq = byId('swap-frequency').value;
            const res = IRPricers.priceSwap({ notional, fixedRate, tenorYears: tenor, frequency: freq, curve });
            const out = byId('swap-result');
            if (out) out.innerHTML = `<h4>Swap Valuation</h4><p>PV: $${res.pv.toFixed(2)}</p><p>Per 1 notional: ${res.pvPerNotional.toFixed(6)}</p>`;
            const g = byId('swap-greeks');
            if (g) g.innerHTML = `<h4>Risk</h4><p>DV01: $${res.dv01.toFixed(2)}</p>`;
        });
        const priceCapBtn = byId('price-cap');
        if (priceCapBtn) priceCapBtn.addEventListener('click', () => {
            const curve = window.__W3_CURVE__ || [{T:1,df:Math.exp(-0.05),z:0.05}];
            const notional = parseFloat(byId('cap-notional').value);
            const strike = parseFloat(byId('cap-strike').value)/100;
            const tenor = parseFloat(byId('cap-tenor').value);
            const volPct = parseFloat(byId('cap-vol').value)/100;
            const model = byId('vol-model') ? byId('vol-model').value : 'black';
            const df = curve.find(p=>Math.abs(p.T - tenor) < 1e-8)?.df ?? Math.exp(-0.05*tenor);
            const forward = (1/df - 1)/tenor; // rough
            const res = model === 'black' 
                ? IRPricers.blackCapFloor({ notional, strike, tenorYears: tenor, vol: volPct, forward, df, isCap:true })
                : IRPricers.blackCapFloorNormal({ notional, strike, tenorYears: tenor, vol: volPct, forward, df, isCap:true });
            const out = byId('capfloor-result');
            if (out) out.innerHTML = `<h4>Cap Price (${model === 'black' ? 'Black' : 'Normal'})</h4><p>PV: $${res.pv.toFixed(2)}</p>`;
        });
        const priceFloorBtn = byId('price-floor');
        if (priceFloorBtn) priceFloorBtn.addEventListener('click', () => {
            const curve = window.__W3_CURVE__ || [{T:1,df:Math.exp(-0.05),z:0.05}];
            const notional = parseFloat(byId('cap-notional').value);
            const strike = parseFloat(byId('cap-strike').value)/100;
            const tenor = parseFloat(byId('cap-tenor').value);
            const volPct = parseFloat(byId('cap-vol').value)/100;
            const model = byId('vol-model') ? byId('vol-model').value : 'black';
            const df = curve.find(p=>Math.abs(p.T - tenor) < 1e-8)?.df ?? Math.exp(-0.05*tenor);
            const forward = (1/df - 1)/tenor; // rough
            const res = model === 'black' 
                ? IRPricers.blackCapFloor({ notional, strike, tenorYears: tenor, vol: volPct, forward, df, isCap:false })
                : IRPricers.blackCapFloorNormal({ notional, strike, tenorYears: tenor, vol: volPct, forward, df, isCap:false });
            const out = byId('capfloor-result');
            if (out) out.innerHTML = `<h4>Floor Price (${model === 'black' ? 'Black' : 'Normal'})</h4><p>PV: $${res.pv.toFixed(2)}</p>`;
        });
        // Key-rate DV01
        const krBtn = byId('compute-swap-risk');
        if (krBtn) krBtn.addEventListener('click', () => {
            const curve = window.__W3_CURVE__ || [];
            const notional = parseFloat(byId('swap-notional').value);
            const fixedRate = parseFloat(byId('swap-fixed-rate').value)/100;
            const tenor = parseFloat(byId('swap-tenor').value);
            const freq = byId('swap-frequency').value;
            const available = curve.map(p=>p.T);
            const preferred = [1,2,3,5,10];
            const tenors = preferred.filter(T => available.some(x=>Math.abs(x - T) < 1e-8));
            const krs = IRPricers.keyRateDV01({ tenors, notional, fixedRate, tenorYears: tenor, frequency: freq, curve });
            const out = byId('swap-krdv01');
            if (out) out.innerHTML = `<h4>Key-Rate DV01</h4>${krs.map(k=>`<p>${k.T}Y: $${k.dv01.toFixed(2)}</p>`).join('')}`;
        });
        // FRA pricer
        const fraBtn = byId('price-fra');
        if (fraBtn) fraBtn.addEventListener('click', () => {
            const curve = window.__W3_CURVE__ || [];
            const spec = byId('fra-spec').value.trim();
            const [s, e] = spec.split('x').map(x => parseInt(x));
            const notional = parseFloat(byId('fra-notional').value);
            const res = IRPricers.fraPrice({ startMonths: s, endMonths: e, notional, curve });
            const out = byId('fra-result');
            if (out) out.innerHTML = `<h4>FRA</h4><p>Forward: ${(res.forward*100).toFixed(4)}%</p><p>PV: $${res.pv.toFixed(2)}</p>`;
        });
        const vasicekBtn = byId('simulate-vasicek');
        if (vasicekBtn) vasicekBtn.addEventListener('click', () => {
            const kappa = parseFloat(byId('v-kappa').value);
            const theta = parseFloat(byId('v-theta').value)/100;
            const sigma = parseFloat(byId('v-sigma').value)/100;
            const steps = parseInt(byId('v-steps').value);
            const rpath = ShortRateModels.simulateVasicek({ r0: theta, kappa, theta, sigma, steps, T:1 });
            Week3Controller.plotShortRate(rpath, 'Vasicek');
            const zc = ShortRateModels.priceZeroVasicek({ r: rpath[0], kappa, theta, sigma, t: 1 });
            const out = byId('zc-prices');
            if (out) out.innerHTML = `<h4>Zero Coupon (1Y)</h4><p>Price: ${zc.toFixed(6)}</p>`;
        });
        const cirBtn = byId('simulate-cir');
        if (cirBtn) cirBtn.addEventListener('click', () => {
            const kappa = parseFloat(byId('v-kappa').value);
            const theta = parseFloat(byId('v-theta').value)/100;
            const sigma = parseFloat(byId('v-sigma').value)/100;
            const steps = parseInt(byId('v-steps').value);
            const rpath = ShortRateModels.simulateCIR({ r0: theta, kappa, theta, sigma, steps, T:1 });
            Week3Controller.plotShortRate(rpath, 'CIR');
        });
        const xvaBtn = byId('compute-xva');
        if (xvaBtn) xvaBtn.addEventListener('click', () => {
            const hazard = parseFloat(byId('xva-hazard').value)/100;
            const recovery = parseFloat(byId('xva-recovery').value)/100;
            const spread = parseFloat(byId('xva-spread').value)/100;
            const epe = 100000; // placeholder expected positive exposure
            const df = 0.95;
            const res = XVA.computeSimple({ hazard, recovery, funding: spread, expectedPositiveExposure: epe, df });
            const out = byId('xva-result');
            if (out) out.innerHTML = `<h4>XVA Estimates</h4><p>CVA: $${res.CVA.toFixed(2)}</p><p>DVA: $${res.DVA.toFixed(2)}</p><p>FVA: $${res.FVA.toFixed(2)}</p><p>Total: $${res.total.toFixed(2)}</p>`;
        });
        const simulateExposureBtn = byId('simulate-exposure');
        if (simulateExposureBtn) simulateExposureBtn.addEventListener('click', () => {
            try {
                const steps = 40; // 40 months (~3.3y)
                const exposure = Array.from({length:steps}, (_,i) => Math.max(0, 100000*Math.exp(-i/steps) + Math.random()*20000 - 10000));
                if (typeof Plotly !== 'undefined') {
                    Plotly.newPlot('exposure-plot', [{ x: exposure.map((_,i)=>i/12), y: exposure, type: 'scatter', mode: 'lines', name: 'EPE' }], {
                        title: 'Expected Positive Exposure', xaxis: { title: 'Years' }, yaxis: { title: 'Exposure ($)' }, paper_bgcolor: '#1e1e2e', plot_bgcolor: '#2a2a3e', font: { color: '#ffffff' }
                    }, { responsive: true });
                }
                const hazard = parseFloat(byId('xva-hazard').value)/100; 
                const recovery = parseFloat(byId('xva-recovery').value)/100; 
                const funding = parseFloat(byId('xva-spread').value)/100;
                const df = 0.95; 
                const epeAvg = exposure.reduce((a,b)=>a+b,0)/exposure.length;
                const res = XVA.computeSimple({ hazard, recovery, funding, expectedPositiveExposure: epeAvg, df });
                const out = byId('xva-result');
                if (out) out.innerHTML = `<h4>XVA Estimates (from EPE)</h4><p>CVA: $${res.CVA.toFixed(2)}</p><p>DVA: $${res.DVA.toFixed(2)}</p><p>FVA: $${res.FVA.toFixed(2)}</p><p>Total: $${res.total.toFixed(2)}</p>`;
            } catch(e) {
                console.error('Exposure simulation failed', e);
            }
        });
    }
    static plotShortRate(path, name) {
        const el = document.getElementById('short-rate-plot');
        if (!el || typeof Plotly === 'undefined') return;
        Plotly.newPlot('short-rate-plot', [{ x: path.map((_,i)=>i), y: path.map(r=>r*100), type: 'scatter', mode: 'lines', name }], {
            title: `${name} Short Rate Path`, xaxis: { title: 'Step' }, yaxis: { title: 'Rate (%)' }, paper_bgcolor: '#1e1e2e', plot_bgcolor: '#2a2a3e', font: { color: '#ffffff' }
        }, { responsive: true });
    }
}

// Attach Week 3 listeners after base init
document.addEventListener('DOMContentLoaded', function() {
    try { Week3Controller.attach(); } catch (e) { console.error('Week3 init failed', e); }
});