import { describe, it, expect, beforeEach } from 'vitest'
import { Clarinet, Tx, Chain, Account } from '@hirosystems/clarinet-sdk'

const TOKEN_A = 'ST000000000000000000002AMW42H.token-a'
const TOKEN_B = 'ST000000000000000000002AMW42H.token-b'
const DEX_CONTRACT = 'dex'

describe('Bitcoin-Native DEX Contract', () => {
  let chain: Chain
  let deployer: Account
  let wallet1: Account

  beforeEach(async () => {
    chain = new Chain()
    deployer = chain.getDeployer()
    wallet1 = chain.getWallet(1)
  })

  it('should create a new pool', () => {
    const block = chain.mineBlock([
      Tx.contractCall(
        DEX_CONTRACT,
        'create-pool',
        [`'${TOKEN_A}`, `'${TOKEN_B}`, 'u1000', 'u1000'],
        deployer.address
      )
    ])
    const result = block.receipts[0].result
    expect(result.ok).toBe(true)
    expect(result.ok).toMatchInlineSnapshot('"u31"') // sqrt(1000000) ≈ 1000 -> approx sqrt ≈ 31
  })

  it('should add liquidity to existing pool', () => {
    chain.mineBlock([
      Tx.contractCall(
        DEX_CONTRACT,
        'create-pool',
        [`'${TOKEN_A}`, `'${TOKEN_B}`, 'u1000', 'u1000'],
        deployer.address
      )
    ])
    const block = chain.mineBlock([
      Tx.contractCall(
        DEX_CONTRACT,
        'add-liquidity',
        [`'${TOKEN_A}`, `'${TOKEN_B}`, 'u1000', 'u1000', 'u20'],
        deployer.address
      )
    ])
    const result = block.receipts[0].result
    expect(result.ok).toBe(true)
    expect(parseInt(result.ok.replace('u', ''))).toBeGreaterThan(0)
  })

  it('should get a quote for swap output', () => {
    chain.mineBlock([
      Tx.contractCall(
        DEX_CONTRACT,
        'create-pool',
        [`'${TOKEN_A}`, `'${TOKEN_B}`, 'u1000', 'u1000'],
        deployer.address
      )
    ])
    const block = chain.callReadOnlyFn(
      DEX_CONTRACT,
      'get-amount-out-quote',
      [`'${TOKEN_A}`, `'${TOKEN_B}`, 'u100'],
      deployer.address
    )
    expect(block.result.ok).toBe(true)
    const out = parseInt(block.result.ok.replace('u', ''))
    expect(out).toBeGreaterThan(0)
  })

  it('should swap tokens successfully', () => {
    chain.mineBlock([
      Tx.contractCall(
        DEX_CONTRACT,
        'create-pool',
        [`'${TOKEN_A}`, `'${TOKEN_B}`, 'u1000', 'u1000'],
        deployer.address
      )
    ])
    const block = chain.mineBlock([
      Tx.contractCall(
        DEX_CONTRACT,
        'swap',
        [`'${TOKEN_A}`, `'${TOKEN_B}`, 'u100', 'u90'],
        deployer.address
      )
    ])
    const result = block.receipts[0].result
    expect(result.ok).toBe(true)
    const amountOut = parseInt(result.ok.replace('u', ''))
    expect(amountOut).toBeGreaterThan(0)
  })
})
