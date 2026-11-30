"
Tests for DRNonLocalVarsInPredecessorsScheluder.
"
Class {
	#name : 'DRNonLocalVarsInPredecessorsScheluderTest',
	#superclass : 'DRMethodOptimizationTest',
	#category : 'Druid-Opal-Tests',
	#package : 'Druid-Opal-Tests'
}

{ #category : 'tests' }
DRNonLocalVarsInPredecessorsScheluderTest >> testDependencyFromAnotherCFGIsNotRewritten [

	| outerCFG outerValue blockCFG messageSend |
	"The self of an inlined block is produced in the enclosing CFG.
	 It must stay a copied value, not become a block-local temporary."
	outerCFG := DRMethodControlFlowGraph new.
	outerCFG scope: DRScope new.
	outerValue := outerCFG initialBasicBlock copy: 1.

	blockCFG := DRMethodControlFlowGraph new.
	blockCFG scope: DRScope new.
	messageSend := blockCFG initialBasicBlock
		               messageSend: #last
		               withOperands: { outerValue }.

	DRNonLocalVarsInPredecessorsScheluder new applyTo: blockCFG.

	self assert: messageSend operands first equals: outerValue
]

{ #category : 'tests' }
DRNonLocalVarsInPredecessorsScheluderTest >> testDependencyInSameBlockIsNotRewritten [

	| cfg t0 t1 |
	cfg := self setUpCFG: 2.
	t0 := cfg b1 add: 1 to: 2.
	t1 := cfg b1 add: t0 to: 5.

	DRNonLocalVarsInPredecessorsScheluder new applyTo: cfg.

	self deny:
		(cfg b1 instructions anySatisfy: [ :i | i isStoreTemporaryVariable ]).
	self assert: t1 operand1 equals: t0
]

{ #category : 'tests' }
DRNonLocalVarsInPredecessorsScheluderTest >> testOneUseBecomesStoreAndLoad [

	| cfg t0 t1 |
	cfg := self setUpCFG: 2.
	t0 := cfg b1 add: 1 to: 2.
	t1 := cfg b2 add: t0 to: 5.

	DRNonLocalVarsInPredecessorsScheluder new applyTo: cfg.

	self assert: cfg b1 instructions second isStoreTemporaryVariable.
	self assert: cfg b1 instructions second storeValue equals: t0.
	self assert: cfg b2 instructions first isLoadTemporaryVariable.
	self assert: t1 operand1 equals: cfg b2 instructions first.
	self assert: cfg b2 instructions second equals: t1
]

{ #category : 'tests' }
DRNonLocalVarsInPredecessorsScheluderTest >> testPhiOneOperandBecomesStoreAndLoad [

	| cfg t1 load copy store |
	cfg := self setUpCFG: 2.
	t1 := cfg b1 copy: 1.
	cfg b2 phiWith: t1.

	DRPhiInstructionStackScheluder new applyTo: cfg.
	DRNonLocalVarsInPredecessorsScheluder new applyTo: cfg.

	load := cfg b2 instructions first.
	copy := cfg b2 instructions second.
	store := cfg b1 instructions detect: [ :i |
		         i isStoreTemporaryVariable ].

	self assert: load isLoadTemporaryVariable.
	self assert: copy isCopy.
	self assert: copy operand equals: load.
	self assert: store storeValue equals: t1
]

{ #category : 'tests' }
DRNonLocalVarsInPredecessorsScheluderTest >> testPhiPushDependenciesAreNotSpilled [

	| cfg |
	cfg := self setUpCFGWithConditionalWithPhi.
	cfg b4 return: cfg phi.

	DRPhiInstructionStackScheluder new applyTo: cfg.
	DRNonLocalVarsInPredecessorsScheluder new applyTo: cfg.

	self assert: cfg b2 instructions second isPush.
	self assert: cfg b3 instructions second isPush.
	self assert: cfg b4 instructions first isPop.
	self deny:
		(cfg instructions anySatisfy: [ :i | i isStoreTemporaryVariable ])
]

{ #category : 'tests' }
DRNonLocalVarsInPredecessorsScheluderTest >> testResultsAreStored [

	| cfg t0 t1 t2 |
	cfg := self setUpCFG: 3.
	t0 := cfg b1 add: 1 to: 2.
	t1 := cfg b2 add: t0 to: 5.
	t2 := cfg b3 add: t0 to: 4.

	DRNonLocalVarsInPredecessorsScheluder new applyTo: cfg.

	self assert: cfg b1 instructions second isStoreTemporaryVariable.
	self assert: cfg b1 instructions second storeValue equals: t0.
	self assert: cfg b1 instructions third isStoreTemporaryVariable.
	self assert: cfg b1 instructions third storeValue equals: t0.
	self assert: cfg b2 instructions first isLoadTemporaryVariable.
	self assert: t1 operand1 equals: cfg b2 instructions first.
	self assert: cfg b3 instructions first isLoadTemporaryVariable.
	self assert: t2 operand1 equals: cfg b3 instructions first
]
