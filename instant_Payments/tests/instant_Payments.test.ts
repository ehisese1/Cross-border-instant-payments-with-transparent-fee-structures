// payment.test.js
import { describe, it, expect, beforeEach } from 'vitest'

// Mock Clarinet contract interaction
class PaymentContract {
  constructor() {
    this.balances = new Map()
    this.payments = new Map()
    this.paymentCounter = 0
    this.timestampCounter = 0
    this.exchangeRates = new Map([
      ['USD-EUR', { rate: 8500, decimals: 4 }],
      ['EUR-USD', { rate: 11765, decimals: 4 }],
      ['USD-GBP', { rate: 7800, decimals: 4 }]
    ])
    this.feeStructures = new Map([
      ['USD', { baseFee: 300, percentageFee: 50, minFee: 100, maxFee: 5000 }],
      ['EUR', { baseFee: 250, percentageFee: 50, minFee: 85, maxFee: 4250 }],
      ['GBP', { baseFee: 220, percentageFee: 50, minFee: 75, maxFee: 3750 }]
    ])
  }

  getBalance(user, currency) {
    return this.balances.get(`${user}-${currency}`) || 0
  }

  deposit(user, amount, currency) {
    if (amount <= 0) throw new Error('Invalid amount')
    const key = `${user}-${currency}`
    const currentBalance = this.getBalance(user, currency)
    this.balances.set(key, currentBalance + amount)
    return currentBalance + amount
  }

  calculateFee(amount, currency) {
    const feeStructure = this.feeStructures.get(currency)
    if (!feeStructure) return 0
    
    const baseFee = feeStructure.baseFee
    const percentageFee = Math.floor((amount * feeStructure.percentageFee) / 10000)
    const totalFee = baseFee + percentageFee
    
    return Math.max(feeStructure.minFee, Math.min(totalFee, feeStructure.maxFee))
  }

  calculateConversion(amount, fromCurrency, toCurrency) {
    if (fromCurrency === toCurrency) return amount
    
    const rateKey = `${fromCurrency}-${toCurrency}`
    const rateData = this.exchangeRates.get(rateKey)
    if (!rateData) throw new Error('Unsupported currency pair')
    
    return Math.floor((amount * rateData.rate) / Math.pow(10, rateData.decimals))
  }

  getPaymentQuote(amount, fromCurrency, toCurrency) {
    const fee = this.calculateFee(amount, fromCurrency)
    const netAmount = amount - fee
    const convertedAmount = this.calculateConversion(netAmount, fromCurrency, toCurrency)
    
    return {
      originalAmount: amount,
      fee,
      netAmount,
      convertedAmount,
      fromCurrency,
      toCurrency
    }
  }

  createPayment(sender, recipient, amount, fromCurrency, toCurrency) {
    if (amount <= 0) throw new Error('Invalid amount')
    if (sender === recipient) throw new Error('Invalid recipient')
    
    const fee = this.calculateFee(amount, fromCurrency)
    const totalRequired = amount + fee
    const senderBalance = this.getBalance(sender, fromCurrency)
    
    if (senderBalance < totalRequired) {
      throw new Error('Insufficient balance')
    }
    
    const netAmount = amount - fee
    const convertedAmount = this.calculateConversion(netAmount, fromCurrency, toCurrency)
    
    // Update balances
    this.balances.set(`${sender}-${fromCurrency}`, senderBalance - totalRequired)
    const recipientBalance = this.getBalance(recipient, toCurrency)
    this.balances.set(`${recipient}-${toCurrency}`, recipientBalance + convertedAmount)
    
    // Record payment
    const paymentId = ++this.paymentCounter
    const timestamp = ++this.timestampCounter
    
    this.payments.set(paymentId, {
      sender,
      recipient,
      amount,
      currency: fromCurrency,
      targetCurrency: toCurrency,
      convertedAmount,
      fee,
      status: 'completed',
      timestamp
    })
    
    return paymentId
  }

  getPayment(paymentId) {
    return this.payments.get(paymentId)
  }
}

describe('Cross-Border Payment System', () => {
  let contract

  beforeEach(() => {
    contract = new PaymentContract()
  })

  describe('Deposit functionality', () => {
    it('should allow users to deposit funds', () => {
      const user = 'user1'
      const amount = 100000 // $1000.00
      const currency = 'USD'
      
      const newBalance = contract.deposit(user, amount, currency)
      
      expect(newBalance).toBe(100000)
      expect(contract.getBalance(user, currency)).toBe(100000)
    })

    it('should reject invalid deposit amounts', () => {
      expect(() => {
        contract.deposit('user1', 0, 'USD')
      }).toThrow('Invalid amount')
    })
  })

  describe('Fee calculation', () => {
    it('should calculate fees correctly for USD', () => {
      const amount = 100000 // $1000.00
      const fee = contract.calculateFee(amount, 'USD')
      
      // Base fee: 300 + Percentage fee: (100000 * 50) / 10000 = 500
      // Total: 800 (within min/max bounds)
      expect(fee).toBe(800)
    })

    it('should apply minimum fee when calculated fee is too low', () => {
      const smallAmount = 1000 // $10.00
      const fee = contract.calculateFee(smallAmount, 'USD')
      
      // Should return minimum fee of 100
      expect(fee).toBe(100)
    })
  })

  describe('Currency conversion', () => {
    it('should convert USD to EUR correctly', () => {
      const amount = 100000 // $1000.00
      const converted = contract.calculateConversion(amount, 'USD', 'EUR')
      
      // 100000 * 8500 / 10000 = 85000 (€850.00)
      expect(converted).toBe(85000)
    })

    it('should return same amount for same currency conversion', () => {
      const amount = 100000
      const converted = contract.calculateConversion(amount, 'USD', 'USD')
      
      expect(converted).toBe(amount)
    })
  })

  describe('Payment quotes', () => {
    it('should provide accurate payment quotes', () => {
      const amount = 100000 // $1000.00
      const quote = contract.getPaymentQuote(amount, 'USD', 'EUR')
      
      expect(quote.originalAmount).toBe(100000)
      expect(quote.fee).toBe(800)
      expect(quote.netAmount).toBe(99200)
      expect(quote.convertedAmount).toBe(84320) // 99200 * 0.85
      expect(quote.fromCurrency).toBe('USD')
      expect(quote.toCurrency).toBe('EUR')
    })
  })

  describe('Cross-border payments', () => {
    it('should process payments successfully', () => {
      const sender = 'alice'
      const recipient = 'bob'
      const amount = 100000 // $1000.00
      
      // Deposit funds first
      contract.deposit(sender, 150000, 'USD') // $1500.00
      
      const paymentId = contract.createPayment(sender, recipient, amount, 'USD', 'EUR')
      
      expect(paymentId).toBe(1)
      
      // Check balances
      expect(contract.getBalance(sender, 'USD')).toBe(49200) // 150000 - 100000 - 800 (fee)
      expect(contract.getBalance(recipient, 'EUR')).toBe(84320) // Converted amount
      
      // Check payment record
      const payment = contract.getPayment(paymentId)
      expect(payment.sender).toBe(sender)
      expect(payment.recipient).toBe(recipient)
      expect(payment.amount).toBe(amount)
      expect(payment.fee).toBe(800)
      expect(payment.status).toBe('completed')
    })

    it('should reject payments with insufficient balance', () => {
      const sender = 'alice'
      const recipient = 'bob'
      const amount = 100000
      
      // Don't deposit enough funds
      contract.deposit(sender, 50000, 'USD') // Only $500.00
      
      expect(() => {
        contract.createPayment(sender, recipient, amount, 'USD', 'EUR')
      }).toThrow('Insufficient balance')
    })

    it('should reject self-payments', () => {
      const user = 'alice'
      const amount = 100000
      
      contract.deposit(user, 150000, 'USD')
      
      expect(() => {
        contract.createPayment(user, user, amount, 'USD', 'EUR')
      }).toThrow('Invalid recipient')
    })
  })

  describe('Multiple payments', () => {
    it('should handle multiple sequential payments', () => {
      const sender = 'alice'
      const recipient1 = 'bob'
      const recipient2 = 'charlie'
      
      contract.deposit(sender, 300000, 'USD') // $3000.00
      
      const payment1 = contract.createPayment(sender, recipient1, 100000, 'USD', 'EUR')
      const payment2 = contract.createPayment(sender, recipient2, 50000, 'USD', 'GBP')
      
      expect(payment1).toBe(1)
      expect(payment2).toBe(2)
      
      // Check first payment
      const p1 = contract.getPayment(payment1)
      expect(p1.timestamp).toBe(1)
      
      // Check second payment
      const p2 = contract.getPayment(payment2)
      expect(p2.timestamp).toBe(2)
    })
  })
})