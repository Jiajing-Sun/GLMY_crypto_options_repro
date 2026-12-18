"""Asset-type screen and migration lineages for the archive-based pressure index."""

import re

STABLE = set("""
tether usd-coin dai multi-collateral-dai sai single-collateral-dai true-usd
paxos-standard usdp gemini-dollar sgemini-dollar usd-coin-pos usds susds
first-digital-usd paypal-usd terrausd terra-usd terrausd-wormhole frax frax-usd
fei-usd liquity-usd magic-internet-money mimatic reserve reserve-protocol
neutrino-usd neutrino-synth-usd empty-set-dollar dynamic-set-dollar
basis-cash basis-dollar dollar-online ampleforth ampleforth-wormhole
digix-gold digix-gold-token pax-gold tether-gold aurusgold
goldfinch-prime gold-token meld-gold aureus-nummus-gold
usdollar us-dollar-on-chain stasis-eurs stably-usd stableusd s-usd susd
dola-usd dola crvusd alchemix-usd origin-dollar
savings-dai frax-price-index hourglass-dollar gatechain-usd binance-usd
usdk husd cny-tether bitcny bitusd bitgold biteur nusd xsgd xaut
trueaud truecad truegbp truehkd stableusd usd-coin-wormhole dola-borrowing
vai acala-dollar kusd kolibri-usd usdx kusama-dollar kava-usdx
iron titanium-usd usdd usd-digital usdb usde usual-usd usual-usd0
usdtb ripple-usd world-liberty-financial-usd1 falcon-usd mountain-protocol-usdm
ondo-us-dollar-yield openeden-usdo openeden-open-dollar m0 m-dash
global-dollar agora-dollar yield-optimizer-s-usd resupply-usd bitcoin-usd
celo-dollar celo-euro celo-real boba-usd mai tether-eurt euro-tether
euro-coin monerium-eur emoney-eur emoney-usd strata-senior-usde
ethena-usde ethena-staked-usde ethena-usdtb basis-theorem-usd
flex-usd sperax-usd tor hedget-usd fraxlend-interest-bearing-usd angle-eur
truefi-trueusd paxos-gold peru-gold cheese-usd digi-dollar fluid-usd
usual-usd-plus usdx-money-usdx gate-usd s-usdai usdai staked-usdai
midas-m-liquid-yield-token midas-m-tbill hashnote-usyc usyc superstate-short-duration-us-government-securities-fund-ustb
blackrock-usd-institutional-digital-liquidity-fund ondo-short-term-us-government-bond-fund
franklin-onchain-u-s-government-money-fund wisdomtree-government-money-market-digital-fund
superstate-crypto-carry-fund celsius-dollar gemach-usd yield-basis-usd
digital-dollar zd-usd stable-usd us-sol fiat24-usd briusd yusd-stablecoin
usdd-2 nusd-2 deuro fei-protocol-usd gho gho-token aave-gho
bfusd usdt0 honey-3 bera-usd compounding-open-dollar ylds neutrino
resolv-usr resolv-wstusr usdf trusttoken-trueusd
agora-usd eigenlayer-usd fluid-stablecoin united-stables tlx-usd
alchemy-pay-usd davos-protocol-usd parallel-par parallel-usd
usd-pi perp-usd msc-usd resil-cash omnichain-usd syrupusdc syrupusdt
""".split())

# Explicit historical aliases, present-day slugs, and tokens with unrecognizable slugs.
RECEIPTS = set("""
weth wbtc wbnb wsol wmatic wpol wxrp wavax wftm wsteth cb-btc cbbtc
staked-ether lido-staked-ether rocket-pool-eth staked-frax-ether frax-ether alchemix-eth
seamless-protocol-ilm-wsteth semiliquid-eth-receipt steakhouse-eth
baby-doge-inu-bnb yield-basis-lp-btc merchant-token-staked-btc
coinbase-wrapped-staked-eth wrapped-steth sweth mantle-staked-ether
mantle-restaked-eth ether-fi-staked-eth ether-fi-staked-btc renzo-restaked-eth
puffer-finance-pufeth kelp-dao-restaked-eth ether-fi-weeth stakewise-staked-eth
stakewise-v3-oseth stakewise-staked-eth2 frax-staked-ether
bitcoin-avalanche-bridged-btc-b renbtc renbtc-2 tbtc tbtc-2 chain-key-bitcoin
lombard-staked-btc bedrock-btc babylon-bitcoin-staking-token
solv-btc solv-protocol-solvbtc-bbn solv-protocol-staked-btc solv-protocol-solvbtc
solvbtc solvbtc-bbn xsolvbtc avalon-labs-usda universal-btc pumpbtc
bitcoin-on-katana btc-bridge lend-btc merlin-chain-bitcoin bob-wrapped-bitcoin
sbtc sbtc-2 stakehouse-btc bitlayer-bitcoin huobi-btc hbtc bitcoin-bep2
bitcoin-trc20 btc-standard-hashrate-token synthetix-sbtc
binance-eth-staking binance-staked-sol binance-wrapped-btc binance-eth
msol jito-staked-sol bsol sanctum-infinity sanctum-lst infinity
jupiter-staked-sol lido-staked-sol blazestake-staked-sol marinadesol jitosol
jupiter-perps-liquidity-provider-token gm-gmx glp gmx-glp gmx-solana
aave-link aave-eth interest-bearing-eth compound-ether compound-wrapped-btc
compound-usd-coin compound-usdt compound-dai compound-0x compound-uniswap
compound-basic-attention-token aave-balancer balancer-boosted-aave-usd
spark-savings-usdc spark-savings-usds staked-usds savings-usds
wbtc-polygon bitcoin-plus-bep2 ankr-reward-earning-eth ankr-staked-ftm
liquid-staked-ethereum stader-ethx stader-bnbx claystack-staked-eth
stake-link-staked-link weeths yield-eth yield-bearing-eth
sfrxeth stbt weth2 steth ethx stmatic stmatic-token shibarium-wrapped-bone
wavax-2 weth-2 wbtc-2 gnosischain-wrapped-ether celo-wrapped-ether
fraxtal-frax-ether curve-lp-3pool curve-fi-amdai-amusdc-amusdt
defipulse-index index-cooperative-bitcoin-2x-index index-cooperative-eth-2x-flexible-leverage-index
index-coop-ethereum-2x-index eth-2x-flexible-leverage-index
sologenic-stock-tokenized coinbase-tokenized-stock-ftx tesla-tokenized-stock-ftx
grayscale-bitcoin-trust microstrategy-tokenized-stock-ftx
binance-wrapped-dot binance-wrapped-eth lorenzo-stbtc
ocean-staked-eth lido-wsteth interest-bearing-btc lido-staked-matic
aster-asbnb kintsu-staked-monad aster-staked-bnb
savia-intent-based-restaked-eth
coinbase-wrapped-btc cdai e-radix figure-heloc xsushi kinesis-gold kinesis-silver
kinetic-staked-hype jupiter-perpetuals-liquidity-provider-token
wrappedm-by-m0 compounding-open-dollar
""".split())

# Explicit overrides to avoid treating governance tokens like the receipts they issue.
ALWAYS_ELIGIBLE_TYPE = set("""
origin-dollar-governance digixdao ether-fi lido-dao rocket-pool jito-governance-token
usual usual-2 angle reserve-rights-token ethena ethena-2 liquity liquity-2
usd-coin-bridged-from-ethereum-governance stable stable-2 stable-3
puffer-finance renzo stader ankr etherfi ether-fi-governance-token
goldfinch goldfinch-protocol goldfinch-prime-governance sologenic
pumpbtc-2
""".split())

STABLE_PATTERN = re.compile(
    r"(^|-)(stablecoin|tether|usdc|usdt|usde|usdy|usdd|usd0|usd1|"
    r"usdp|usds|usdtb|susde|tusd|fdusd|pyusd|lusd|gusd|husd|"
    r"usdm|usda|usdb|usdf|usdg|usdh|usdn|usdq|usdr|usdx|usdz|"
    r"usd-plus|eurc|eurt|eurs|eura|eure|xaut|paxg|crvusd)(-|$)"
)
RECEIPT_PATTERN = re.compile(
    r"(^wrapped-|bridged-|-bridged$|-binance-peg$|^binance-peg-|"
    r"^bridged-|^portal-bridged-|^layerzero-bridged-|"
    r"^staked-(?:eth|ether|sol|bnb|btc|dot|avax|sei|ton|trx|atom)(?:-|$)|"
    r"-staked-(?:eth|ether|sol|bnb|btc|dot|avax|sei|ton|trx|atom)(?:-|$)|"
    r"-staked$|^restaked-|-restaked-|^compound-(?:ether|eth|dai|usd|0x|basic|uniswap)|"
    r"^aave-(?:wbtc|weth|eth|usdt|usdc|dai|link|uni|wmatic|wavax)(?:-|$)|"
    r"-tokenized-stock(?:-|$)|-xstock(?:-|$)|-ondo-tokenized(?:-|$)|"
    r"^tokenized-|^wrapped-|^wsteth(?:-|$)|^cbeth(?:-|$)|^weeth(?:-|$)|"
    r"^rsteth(?:-|$)|^sfrxeth(?:-|$)|^rsweth(?:-|$)|^ezeth(?:-|$)|^rseth(?:-|$)|"
    r"^reth(?:-|$)|^weth(?:-|$)|^wbtc(?:-|$)|^wbnb(?:-|$)|^wsol(?:-|$)|"
    r"^swbtc(?:-|$)|^solvbtc(?:-|$)|^xsolvbtc(?:-|$)|^steth(?:-|$)|"
    r"^susd(?:-|$)|^stbtc(?:-|$)|^liquid-staked-|^superstate-)"
)

# One economic exposure per rebalance. No cross-ID synthetic returns or scale splices.
LINEAGES = {
    "maker-sky": ("maker", "sky", "sky-2", "sky-protocol"),
    "eos-vaulta": ("eos", "vaulta", "vaulta-2"),
    "polygon": ("matic-network", "polygon", "polygon-ecosystem-token", "pol-ex-matic"),
    "render": ("render-token", "render", "render-network", "render-token-solana"),
    "fantom-sonic": ("fantom", "sonic-3", "sonic-prev-ftm"),
    "telcoin": ("telcoin", "telcoin-2"),
    "mantra": ("mantra-dao", "mantra", "mantra-2", "mantra-chain", "mantra-new"),
    "fetch-artificial-superintelligence": (
        "fetch-ai", "artificial-superintelligence-alliance", "fetch-ai-2",
    ),
    "klaytn-kaia": ("klay-token", "klaytn", "kaia"),
    "iota": ("iota", "iota-2", "iota-rebased"),
    "bittorrent": ("bittorrent", "bittorrent-old", "bittorrent-2"),
    "xdce-xdc": ("xdce-crowd-sale", "xdc-network"),
    "binance-native": ("binancecoin", "bnb"),
    "avalanche-native": ("avalanche-2", "avalanche"),
    "crypto-com-native": ("crypto-com-chain", "cronos", "crypto-com-coin"),
    "gate-native": ("gatechain-token", "gatetoken", "gate-token"),
    "okb": ("okb", "okb-2"),
    "ethereum-native": ("ethereum", "ethereum-2"),
    "bitcoin-native": ("bitcoin", "bitcoin-btc"),
    "story": ("story-2", "story-protocol"),
    "tokenize": ("tokenize-xchange", "tokenize-exchange"),
    "dydx": ("dydx", "dydx-chain", "dydx-eth", "dydx-ethereum"),
    "mantle": ("bitdao", "mantle"),
    "elrond-multiversx": ("elrond", "elrond-erd-2", "multiversx"),
    "ethereum-pow": ("ethereum-pow-iou", "ethereumpow"),
}

LINEAGE_BY_SLUG = {
    slug: lineage for lineage, slugs in LINEAGES.items() for slug in slugs
}

def classify(slug):
    """Return the exclusion reason, or an empty string for a candidate."""
    if slug in ALWAYS_ELIGIBLE_TYPE:
        return ""
    if slug in STABLE or STABLE_PATTERN.search(slug):
        return "stable_or_externally_pegged"
    if slug in RECEIPTS or RECEIPT_PATTERN.search(slug):
        return "wrapper_receipt_or_asset_backed"
    return ""
