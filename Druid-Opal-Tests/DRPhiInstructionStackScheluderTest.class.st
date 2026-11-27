"
Tests for DRPhiInstructionStackScheluder.
"
Class {
	#name : 'DRPhiInstructionStackScheluderTest',
	#superclass : 'DRMethodOptimizationTest',
	#category : 'Druid-Opal-Tests',
	#package : 'Druid-Opal-Tests'
}

{ #category : 'running' }
DRPhiInstructionStackScheluderTest >> newCompiler [

	^ DRMethodCompilerCompiler new
]

{ #category : 'tests' }
DRPhiInstructionStackScheluderTest >> testDependencyFromAnotherCFGIsNotRewritten [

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

	DRPhiInstructionStackScheluder new applyTo: blockCFG.

	self assert: messageSend operands first equals: outerValue
]

{ #category : 'tests' }
DRPhiInstructionStackScheluderTest >> testOnLoops [

	| cfg phi b5 |
	cfg := self setUpCFGWithLoop.
	b5 := cfg b1 predecessors first.
	phi := cfg phiFunctions unique.
	cfg b1 endInstruction replaceOperandAtIndex: 1 by: phi.

	DRPhiInstructionStackScheluder new applyTo: cfg.

	"The phi becomes a pop used by the condition"
	self assert: cfg b1 instructions first isPop.
	self
		assert: cfg b1 endInstruction operand1
		equals: cfg b1 instructions first.

	"The initial value is pushed by the pre-header"
	self assert: b5 instructions second isPush.
	self assert: b5 instructions second operand1 equals: phi operand1.

	"The loop body pushes its value back"
	self assert: cfg b2 endInstruction isBackJump.
	self assert: cfg b2 instructions third isPush.
	self
		assert: cfg b2 instructions third operand1
		equals: cfg b2 instructions second
]

{ #category : 'tests' }
DRPhiInstructionStackScheluderTest >> testOneUseBecomesStoreAndLoad [

	| cfg t0 t1 |
	cfg := self setUpCFG: 2.
	t0 := cfg b1 add: 1 to: 2.
	t1 := cfg b2 add: t0 to: 5.

	DRPhiInstructionStackScheluder new applyTo: cfg.

	self assert: cfg b1 instructions second isStoreTemporaryVariable.
	self assert: cfg b1 instructions second storeValue equals: t0.
	self assert: cfg b2 instructions first isLoadTemporaryVariable.
	self assert: t1 operand1 equals: cfg b2 instructions first.
	self assert: cfg b2 instructions second equals: t1
]

{ #category : 'tests' }
DRPhiInstructionStackScheluderTest >> testPhiBecomesPop [

	| cfg |
	cfg := self setUpCFGWithConditionalWithPhi.
	cfg b4 return: cfg phi.

	DRPhiInstructionStackScheluder new applyTo: cfg.

	self assert: cfg b2 instructions second isPush.
	self
		assert: cfg b2 instructions second operand1
		equals: cfg b2 instructions first.
	self assert: cfg b3 instructions second isPush.
	self
		assert: cfg b3 instructions second operand1
		equals: cfg b3 instructions first.
	self assert: cfg b4 instructions first isPop.
	self
		assert: cfg b4 endInstruction operand1
		equals: cfg b4 instructions first
]

{ #category : 'tests' }
DRPhiInstructionStackScheluderTest >> testPhiOneOperand [

	| cfg t1 |
	cfg := self setUpCFG: 2.
	t1 := cfg b1 copy: 1.
	cfg b2 phiWith: t1.

	DRPhiInstructionStackScheluder new applyTo: cfg.

	self assert: cfg b2 instructions first isLoadTemporaryVariable.
	self assert: cfg b2 instructions second isCopy.
	self
		assert: cfg b2 instructions second operand
		equals: cfg b2 instructions first
]

{ #category : 'tests' }
DRPhiInstructionStackScheluderTest >> testResultsAreStored [

	| cfg t0 t1 t2 |
	cfg := self setUpCFG: 3.
	t0 := cfg b1 add: 1 to: 2.
	t1 := cfg b2 add: t0 to: 5.
	t2 := cfg b3 add: t0 to: 4.

	DRPhiInstructionStackScheluder new applyTo: cfg.

	self assert: cfg b1 instructions second isStoreTemporaryVariable.
	self assert: cfg b1 instructions second storeValue equals: t0.
	self assert: cfg b1 instructions third isStoreTemporaryVariable.
	self assert: cfg b1 instructions third storeValue equals: t0.
	self assert: cfg b2 instructions first isLoadTemporaryVariable.
	self assert: t1 operand1 equals: cfg b2 instructions first.
	self assert: cfg b3 instructions first isLoadTemporaryVariable.
	self assert: t2 operand1 equals: cfg b3 instructions first
]
