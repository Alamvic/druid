Class {
	#name : 'DRBlockClosure',
	#superclass : 'DRCode',
	#instVars : [
		'outerContext',
		'blockNode',
		'blockCFG',
		'outerTemporaries'
	],
	#category : 'Druid-CompilerCompiler',
	#package : 'Druid',
	#tag : 'CompilerCompiler'
}

{ #category : 'comparing' }
DRBlockClosure >> = otherCode [

	self class = otherCode class ifTrue: [
			self blockNode == otherCode blockNode ifTrue: [
				^ self result == otherCode result ] ].
	^ false
]

{ #category : 'visiting' }
DRBlockClosure >> acceptVisitor: aVisitor [

	^ aVisitor visitBlockClosure: self
]

{ #category : 'accessing' }
DRBlockClosure >> argName: index [

	^ blockNode argumentNames at: index
]

{ #category : 'activating' }
DRBlockClosure >> basicNewFrame [

	^ DRClosureStackFrame new
]

{ #category : 'accessing' }
DRBlockClosure >> blockCFG [
	^ blockCFG
]

{ #category : 'as yet unclassified' }
DRBlockClosure >> blockCFG: aDRControlFlowGraph [

	blockCFG := aDRControlFlowGraph
]

{ #category : 'accessing' }
DRBlockClosure >> blockNode [

	^ blockNode
]

{ #category : 'accessing' }
DRBlockClosure >> blockNode: anObject [

	blockNode := anObject
]

{ #category : 'accessing' }
DRBlockClosure >> codeNode [
	
	^ blockNode
]

{ #category : 'activation' }
DRBlockClosure >> defaultReturnValueForInterpreter: interpreter receiver: aReceiver [

	^ DRNullValue new
]

{ #category : 'executing' }
DRBlockClosure >> executeOn: interpreter [
	
	interpreter interpretBlockActivation: blockNode
]

{ #category : 'comparing' }
DRBlockClosure >> hash [

	^ blockNode hash
]

{ #category : 'testing' }
DRBlockClosure >> initialize [

	super initialize.
	outerTemporaries := Dictionary new
]

{ #category : 'testing' }
DRBlockClosure >> isDRBlockClosure [
	
	^ true
]

{ #category : 'ir-generation' }
DRBlockClosure >> methodTopFrame [

	^ outerContext deferredMethodReturns values unique topFrame
]

{ #category : 'accessing' }
DRBlockClosure >> name [

	^ 'a block'
]

{ #category : 'accessing' }
DRBlockClosure >> numberOfArguments [
	
	^ blockNode arguments size
]

{ #category : 'printing' }
DRBlockClosure >> opcode [
	
	^ 'DRBlock ', blockNode asString 
]

{ #category : 'operands' }
DRBlockClosure >> operandAt: anInteger put: aValue [ 
	1halt.
	^ super at: anInteger put: aValue
]

{ #category : 'accessing' }
DRBlockClosure >> outerContext [

	^ outerContext
]

{ #category : 'accessing' }
DRBlockClosure >> outerContext: anObject [

	outerContext := anObject
]

{ #category : 'accessing' }
DRBlockClosure >> outerTemporaries [
	^ outerTemporaries
]

{ #category : 'as yet unclassified' }
DRBlockClosure >> outerTemporaries: aDictionary [

	outerTemporaries := aDictionary.
	self operands: aDictionary values
]

{ #category : 'activation' }
DRBlockClosure >> pushFrame: frame In: interpreter receiver: aReceiver [

"self operands ifNotEmpty: [ 1halt ]."
	super pushFrame: frame In: interpreter receiver: aReceiver
]

{ #category : 'replacing' }
DRBlockClosure >> replaceOperand: anOperand by: anotherOperand [

	| key |
	"TODO: Improve this code for border cases and confirm this decision"
	key := outerTemporaries keyAtValue: anOperand.
	outerTemporaries at: key put: anotherOperand.

	^ super replaceOperand: anOperand by: anotherOperand
]

{ #category : 'SCCP' }
DRBlockClosure >> sccpLatticeValueFor: sccp [ 
	
	"This instruction has no value"
	^ sccp bottom
]

{ #category : 'replacing' }
DRBlockClosure >> supportConstantOperand [

	^ false
]

{ #category : 'initialization' }
DRBlockClosure >> setMaybeClosureTo: aDRStackFrame [

	aDRStackFrame maybeClosure: self
]

{ #category : 'activation' }
DRBlockClosure >> typeWithAlreadySeen: aCollection [

	^ BlockClosure asDRType 
]
