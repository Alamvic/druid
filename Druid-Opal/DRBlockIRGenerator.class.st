Class {
	#name : 'DRBlockIRGenerator',
	#superclass : 'DRMethodIRGenerator',
	#instVars : [
		'variableFrame',
		'closureInstruction'
	],
	#category : 'Druid-Opal-Compiler',
	#package : 'Druid-Opal',
	#tag : 'Compiler'
}

{ #category : 'accessing' }
DRBlockIRGenerator >> closureInstruction [

	^ closureInstruction
]

{ #category : 'accessing' }
DRBlockIRGenerator >> closureInstruction: anObject [

	closureInstruction := anObject
]

{ #category : 'visiting' }
DRBlockIRGenerator >> finishCodeInterpretation: lastFrame [
	
	lastFrame returnedValue isReturn ifFalse: [ 
		currentBasicBlock blockReturn: lastFrame returnedValue.
	]
	
]

{ #category : 'accessing' }
DRBlockIRGenerator >> interpretAssignmentNode: aRBAssignmentNode [

	| value |
	
	value := super interpretAssignmentNode: aRBAssignmentNode.
	
	value isStoreTemporaryVariable ifTrue: [ 
		self closureInstruction addOperand: value.
		 ].
	
	^ value.
]

{ #category : 'API' }
DRBlockIRGenerator >> interpretBlockClosure: aDRBlockClosure [
	"Create the initial basic block"

	| numArgs cfg |
	numArgs := aDRBlockClosure numberOfArguments.
	self numberOfArguments: numArgs.
	self interpretCode: aDRBlockClosure maybeClosure: aDRBlockClosure.

	cfg := self ir.
	cfg numArgs: numArgs.

	"Clean garbage to generate a valid CFG"
	DRDeadBlockElimination new applyTo: cfg.
	DRDeadCodeElimination new applyTo: cfg.
	cfg validate.	

	^ cfg
]

{ #category : 'testing' }
DRBlockIRGenerator >> isEmpty [

	^ self ir instructions last isNoop
	
]

{ #category : 'as yet unclassified' }
DRBlockIRGenerator >> temporariesListfrom: aNode [

	^ self scope allTempsWithOuterTemps 
]

{ #category : 'accessing' }
DRBlockIRGenerator >> variableFrame: aDRStackFrame [

	variableFrame := aDRStackFrame
]

{ #category : 'accessing' }
DRBlockIRGenerator >> visitArgumentVariableNode: aRBVariableNode [
	"TODO: Repeat code"

	| loadArg varName scope |
	varName := aRBVariableNode name.
	scope := self lookupScopeDefiningVariable: aRBVariableNode.
	loadArg := self
		           addInstructionFrom: aRBVariableNode
		           instructionKind: DRBCLoadArgument
		           operands: { aRBVariableNode variable index }.

	loadArg argName: varName. "Is it required?"
	loadArg scope: scope.
	
	self closureInstruction addOperand: loadArg.
	
	^ loadArg
]

{ #category : 'visiting' }
DRBlockIRGenerator >> visitReturnNode: aRBReturnNode [

	| value return scope |
	scope := self scope lookupScopeForNode: aRBReturnNode methodNode.
	scope ifNil: [ self unexplored ].	

	value := self visitOperand: aRBReturnNode value.
	return := currentBasicBlock return: value.
	return scope: scope.
	return originAST: aRBReturnNode.
	self pushOperand: return
]

{ #category : 'accessing' }
DRBlockIRGenerator >> visitTemporaryVariableNode: aRBVariableNode [

	| loadTemp |
	
	loadTemp := super visitTemporaryVariableNode: aRBVariableNode.
	
	self closureInstruction addOperand: loadTemp .
	
	^ loadTemp.
]
