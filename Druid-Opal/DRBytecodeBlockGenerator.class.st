Class {
	#name : 'DRBytecodeBlockGenerator',
	#superclass : 'DRBytecodeGenerator',
	#instVars : [
		'blockScope'
	],
	#category : 'Druid-Opal-BytecodeGeneration',
	#package : 'Druid-Opal',
	#tag : 'BytecodeGeneration'
}

{ #category : 'as yet unclassified' }
DRBytecodeBlockGenerator >> blockScope: aDRScope [

	blockScope := aDRScope
]

{ #category : 'compiling' }
DRBytecodeBlockGenerator >> compileBlockFrom: aDRControlFlowGraph withScope: aScope [ 
	
	| ir compiledBlock |
	builder numArgs: aDRControlFlowGraph numArgs.
	
	ir := builder ir.
	
	compiledBlock := ir compiledBlock: aScope.
	
	^ compiledBlock 
]

{ #category : 'code-generation' }
DRBytecodeBlockGenerator >> generateTargetASTFromIR: aDRControlFlowGraph [
	
	aDRControlFlowGraph reversePostOrderBlocks do: [ :block |
		self visitBasicBlock: block ].
	

]

{ #category : 'code-generation' }
DRBytecodeBlockGenerator >> interpretInitializeScope: scope [

	| args ownLocalTemps |
	args := scope argumentNames.

	"arguments"
	args do: [ :arg | builder addTemp: arg ].

	"Incoming copied values from outer scopes (only for this block's root scope, exact order matching copiedValues)"
	scope = blockScope ifTrue: [
		scope allIncomingCopiedVarNames do: [ :var | builder addTemp: var ] ].

	"Block's own local temps (regular tempVars + temps copied to inner blocks, excluding arguments)"
	ownLocalTemps := scope tempVarNames
	                 ,
	                 (scope outerCopiedVarNames reject: [ :var |
		                  args includes: var ]).
	ownLocalTemps do: [ :var | builder addTemp: var ].

	"Block's own temp vectors (could be many due to inlinings)"
	scope definedTempVectors keysAndValuesDo: [ :vector :temps |
		self createTempVector: temps vectorName: vector ]
]

{ #category : 'code-generation' }
DRBytecodeBlockGenerator >> isResultInstruction: aDRInstruction [

	^ aDRInstruction users isEmpty or: [
			  (aDRInstruction isStore and: [ aDRInstruction users anySatisfy: [ :i | i isReturn not ] ]) or: [
				  aDRInstruction class = DRInitializeScope ] ]
]

{ #category : 'ir-to-target' }
DRBytecodeBlockGenerator >> visitBlockReturn: aDBlockRReturn [ 

	aDBlockRReturn operand1 acceptVisitor: self.
	builder blockReturnTop.
]

{ #category : 'ir-to-target' }
DRBytecodeBlockGenerator >> visitReturn: aDRReturn [ 

	"Non-local returns can only jump to the end of the method"
	aDRReturn scope = blockScope rootScope ifFalse: [
		Error signal: 'Non-local return on inlined method breaks the semantics' ].

	super visitReturn: aDRReturn
]
