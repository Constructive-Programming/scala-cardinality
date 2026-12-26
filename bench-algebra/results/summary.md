# Measured benchmark results

Times are microseconds/op; allocation is bytes/op. ± is JMH's reported
99.9% confidence interval half-width, not standard deviation.

| Run | Operation | Backend | n | µs/op | ± | B/op |
| --- | --- | --- | ---: | ---: | ---: | ---: |
| jmh.json | eitherBelowPair | symja | - | 2.7559 | 0.4441 | 1464.1 |
| jmh.json | pairBelowSumOfPowers | symja | - | 11.4952 | 1.0135 | 6576.3 |
| jmh.json | sumBelowCube | symja | - | 6.0297 | 0.4915 | 3072.1 |
| jmh.json | eitherPairBelowOptionPair | symja | - | 13.7064 | 0.7006 | 7665.6 |
| jmh.json | optionBelowBooleanOption | symja | - | 6.6389 | 0.4741 | 2832.2 |
| jmh.json | mixedAboveOptionPair | symja | - | 13.3573 | 1.0082 | 7264.3 |
| jmh.json | squaredEqualsExpansion | symja | - | 21.1316 | 2.4344 | 11568.5 |
| jmh.json | eitherBelowPair | rings | - | 0.0008 | 0.0000 | 0.0 |
| jmh.json | pairBelowSumOfPowers | rings | - | 0.1057 | 0.0068 | 880.0 |
| jmh.json | sumBelowCube | rings | - | 0.0008 | 0.0000 | 0.0 |
| jmh.json | eitherPairBelowOptionPair | rings | - | 0.2099 | 0.0050 | 1728.0 |
| jmh.json | optionBelowBooleanOption | rings | - | 0.1052 | 0.0023 | 864.0 |
| jmh.json | mixedAboveOptionPair | rings | - | 0.2162 | 0.0171 | 1728.0 |
| jmh.json | squaredEqualsExpansion | rings | - | 0.3040 | 0.0046 | 2592.0 |
| jmh.json | eitherBelowPair | model | - | 0.0013 | 0.0000 | 0.0 |
| jmh.json | pairBelowSumOfPowers | model | - | 0.0017 | 0.0001 | 0.0 |
| jmh.json | sumBelowCube | model | - | 0.0013 | 0.0000 | 0.0 |
| jmh.json | eitherPairBelowOptionPair | model | - | 0.0016 | 0.0000 | 0.0 |
| jmh.json | optionBelowBooleanOption | model | - | 0.0019 | 0.0005 | 0.0 |
| jmh.json | mixedAboveOptionPair | model | - | 0.0020 | 0.0001 | 0.0 |
| jmh.json | squaredEqualsExpansion | model | - | 0.0018 | 0.0001 | 0.0 |
| jmh.json | eitherBelowPair | current | - | 0.0525 | 0.0035 | 288.0 |
| jmh.json | pairBelowSumOfPowers | current | - | 0.0600 | 0.0139 | 288.0 |
| jmh.json | sumBelowCube | current | - | 0.0495 | 0.0006 | 288.0 |
| jmh.json | eitherPairBelowOptionPair | current | - | 0.0528 | 0.0031 | 288.0 |
| jmh.json | optionBelowBooleanOption | current | - | 0.0536 | 0.0052 | 288.0 |
| jmh.json | mixedAboveOptionPair | current | - | 0.0545 | 0.0040 | 288.0 |
| jmh.json | squaredEqualsExpansion | current | - | 0.0575 | 0.0026 | 288.0 |
| jmh.json | binomial | symja | 8 | 1.7007 | 0.0878 | 1160.0 |
| jmh.json | product | symja | 8 | 66.3437 | 2.2476 | 34889.6 |
| jmh.json | sum | symja | 8 | 74.6907 | 2.0943 | 43505.8 |
| jmh.json | render | symja | 8 | 0.2225 | 0.0096 | 232.0 |
| jmh.json | binomial | symja | 64 | 1.6345 | 0.0656 | 1160.0 |
| jmh.json | product | symja | 64 | 859.2417 | 49.8753 | 443804.2 |
| jmh.json | sum | symja | 64 | 3518.1308 | 348.6136 | 1725641.4 |
| jmh.json | render | symja | 64 | 0.2178 | 0.0062 | 232.0 |
| jmh.json | binomial | rings | 8 | 0.4146 | 0.0294 | 4272.0 |
| jmh.json | product | rings | 8 | 0.9914 | 0.0339 | 9184.0 |
| jmh.json | sum | rings | 8 | 0.9889 | 0.0599 | 7608.0 |
| jmh.json | render | rings | 8 | 0.2771 | 0.0144 | 1744.0 |
| jmh.json | binomial | rings | 64 | 12.1216 | 0.3945 | 76024.3 |
| jmh.json | product | rings | 64 | 57.0640 | 3.1429 | 478193.3 |
| jmh.json | sum | rings | 64 | 9.0892 | 1.6549 | 70095.4 |
| jmh.json | render | rings | 64 | 4.3448 | 0.2546 | 31280.1 |
| jmh.json | binomial | model | 8 | 0.1359 | 0.0074 | 224.0 |
| jmh.json | product | model | 8 | 0.4038 | 0.0217 | 896.0 |
| jmh.json | sum | model | 8 | 0.4515 | 0.0186 | 2080.0 |
| jmh.json | render | model | 8 | 0.0197 | 0.0012 | 160.0 |
| jmh.json | binomial | model | 64 | 0.4461 | 0.0389 | 1408.0 |
| jmh.json | product | model | 64 | 5.8320 | 0.8311 | 32944.1 |
| jmh.json | sum | model | 64 | 4.1415 | 0.3160 | 19240.1 |
| jmh.json | render | model | 64 | 0.1087 | 0.0075 | 844.0 |
| jmh.json | binomial | current | 8 | 0.9298 | 0.0666 | 4000.0 |
| jmh.json | product | current | 8 | 7.4152 | 2.3818 | 46147.9 |
| jmh.json | sum | current | 8 | 7.2731 | 1.0371 | 54963.1 |
| jmh.json | render | current | 8 | 0.1590 | 0.0209 | 872.0 |
| jmh.json | binomial | current | 64 | 2.4976 | 0.3481 | 5944.1 |
| jmh.json | product | current | 64 | 68.8324 | 7.1379 | 423665.6 |
| jmh.json | sum | current | 64 | 59.6019 | 8.7367 | 449437.4 |
| jmh.json | render | current | 64 | 0.1349 | 0.0106 | 968.0 |
| jmh.json | finitePower | symja | 64 | 0.2235 | 0.0835 | 280.0 |
| jmh.json | finitePower | symja | 4096 | 1.8833 | 0.1931 | 2968.0 |
| jmh.json | finitePower | rings | 64 | 0.1001 | 0.0198 | 592.0 |
| jmh.json | finitePower | rings | 4096 | 3.5501 | 0.9338 | 3640.1 |
| jmh.json | finitePower | model | 64 | 0.7507 | 0.1354 | 592.0 |
| jmh.json | finitePower | model | 4096 | 2.1649 | 0.3632 | 4000.1 |
| jmh.json | finitePower | current | 64 | 0.0583 | 0.0024 | 544.0 |
| jmh.json | finitePower | current | 4096 | 0.0464 | 0.0041 | 376.0 |
| jmh.json | finitePower | natural | 64 | 0.0255 | 0.0013 | 240.0 |
| jmh.json | finitePower | natural | 4096 | 0.0461 | 0.0022 | 744.0 |
| jmh.json | eitherStrings | symja | - | 2.1782 | 0.3283 | 1304.1 |
| jmh.json | optionString | symja | - | 2.2730 | 0.3417 | 1468.1 |
| jmh.json | pairStrings | symja | - | 4.2878 | 0.2797 | 2824.1 |
| jmh.json | pairOptions | symja | - | 6.0878 | 0.1032 | 3736.1 |
| jmh.json | tripleOptions | symja | - | 6.8639 | 0.6305 | 3764.2 |
| jmh.json | booleanOption | symja | - | 3.8021 | 0.0979 | 2416.1 |
| jmh.json | eitherStringPair | symja | - | 5.8007 | 0.2626 | 3836.1 |
| jmh.json | optionEither | symja | - | 5.3767 | 0.2707 | 3272.1 |
| jmh.json | eitherStrings | rings | - | 0.0425 | 0.0023 | 344.0 |
| jmh.json | optionString | rings | - | 0.0676 | 0.0063 | 552.0 |
| jmh.json | pairStrings | rings | - | 0.1147 | 0.0552 | 448.0 |
| jmh.json | pairOptions | rings | - | 0.1415 | 0.0138 | 800.0 |
| jmh.json | tripleOptions | rings | - | 0.2045 | 0.0409 | 1112.0 |
| jmh.json | booleanOption | rings | - | 0.0657 | 0.0037 | 552.0 |
| jmh.json | eitherStringPair | rings | - | 0.0849 | 0.0049 | 656.0 |
| jmh.json | optionEither | rings | - | 0.1387 | 0.0235 | 864.0 |
| jmh.json | eitherStrings | model | - | 0.0077 | 0.0017 | 56.0 |
| jmh.json | optionString | model | - | 0.0075 | 0.0013 | 56.0 |
| jmh.json | pairStrings | model | - | 0.0052 | 0.0007 | 56.0 |
| jmh.json | pairOptions | model | - | 0.0047 | 0.0003 | 56.0 |
| jmh.json | tripleOptions | model | - | 0.0047 | 0.0003 | 56.0 |
| jmh.json | booleanOption | model | - | 0.0053 | 0.0009 | 56.0 |
| jmh.json | eitherStringPair | model | - | 0.0051 | 0.0015 | 56.0 |
| jmh.json | optionEither | model | - | 0.0086 | 0.0024 | 56.0 |
| jmh.json | eitherStrings | current | - | 0.1240 | 0.0207 | 488.0 |
| jmh.json | optionString | current | - | 0.1046 | 0.0342 | 472.0 |
| jmh.json | pairStrings | current | - | 0.0688 | 0.0041 | 392.0 |
| jmh.json | pairOptions | current | - | 0.1109 | 0.0211 | 680.0 |
| jmh.json | tripleOptions | current | - | 0.1243 | 0.0081 | 784.0 |
| jmh.json | booleanOption | current | - | 0.1012 | 0.0087 | 568.0 |
| jmh.json | eitherStringPair | current | - | 0.0861 | 0.0070 | 472.0 |
| jmh.json | optionEither | current | - | 0.1101 | 0.0179 | 672.0 |

## Physical source size

Code lines exclude blank and comment-only lines, but include imports and braces.
No attempt is made to treat a whole upstream library as equivalent adapter code.

| Source | Physical lines | Code lines |
| --- | ---: | ---: |
| bench-algebra/src/main/scala/cardinality/bench/algebra/Algebra.scala | 131 | 87 |
| bench-algebra/src/main/scala/cardinality/bench/algebra/CompareBench.scala | 46 | 35 |
| bench-algebra/src/main/scala/cardinality/bench/algebra/ConstructBench.scala | 44 | 32 |
| bench-algebra/src/main/scala/cardinality/bench/algebra/CurrentAlgebra.scala | 19 | 13 |
| bench-algebra/src/main/scala/cardinality/bench/algebra/FiniteBench.scala | 43 | 32 |
| bench-algebra/src/main/scala/cardinality/bench/algebra/ModelAlgebra.scala | 94 | 68 |
| bench-algebra/src/main/scala/cardinality/bench/algebra/ProjectBench.scala | 47 | 35 |
| bench-algebra/src/main/scala/cardinality/bench/algebra/RingsAlgebra.scala | 48 | 36 |
| bench-algebra/src/main/scala/cardinality/bench/algebra/SymjaAlgebra.scala | 49 | 37 |
| bench-algebra/src/main/scala/cardinality/bench/algebra/Verify.scala | 216 | 175 |
| core/src/main/scala/cardinality/analysis/inhabitation/Natural.scala | 374 | 268 |
| core/src/main/scala/cardinality/capacity/Size.scala | 292 | 139 |
