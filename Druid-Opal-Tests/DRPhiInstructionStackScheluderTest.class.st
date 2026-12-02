"
Tests for DRPhiInstructionStackScheluder.
"
Class {
	#name : 'DRPhiInstructionStackScheluderTest',
	#superclass : 'DRMethodOptimizationTest',
	#category : 'Druid-Opal-Tests',
	#package : 'Druid-Opal-Tests'
}

{ #category : 'initialization' }
DRPhiInstructionStackScheluderTest >> setUp [

	super setUp.
	optimisation := DRPhiInstructionStackScheluder new
]

{ #category : 'tests' }
DRPhiInstructionStackScheluderTest >> testOnLoops [

	| cfg phi b5 |
	cfg := self setUpCFGWithLoop.
	b5 := cfg b1 predecessors first.
	phi := cfg phiFunctions unique.
	cfg b1 endInstruction replaceOperandAtIndex: 1 by: phi.

	optimisation applyTo: cfg.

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
	self assert: cfg b2 instructions second isPush.
	self
		assert: cfg b2 instructions second operand1
		equals: cfg b2 instructions first
]

{ #category : 'tests' }
DRPhiInstructionStackScheluderTest >> testPhiBecomesPop [

	| cfg |
	cfg := self setUpCFGWithConditionalWithPhi.
	cfg b4 return: cfg phi.

	optimisation applyTo: cfg.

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

	optimisation applyTo: cfg.

	self assert: cfg b2 instructions first isCopy.
	self assert: cfg b2 instructions first operand equals: t1
]
