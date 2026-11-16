Class {
	#name : 'DRBytecodeGenerator',
	#superclass : 'Object',
	#instVars : [
		'builder',
		'methodName',
		'numArgs',
		'vectorTempIndex'
	],
	#category : 'Druid-Opal-BytecodeGeneration',
	#package : 'Druid-Opal',
	#tag : 'BytecodeGeneration'
}

{ #category : 'API' }
DRBytecodeGenerator >> createTempVector: temporariesList vectorName: vectorName [
	
	builder createTempVectorNamed: vectorName withVars: temporariesList.
	
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> generateJump: aDRBranch [

	| createJumpToEnd trueLabel falseLabel |
	self flag: #TOCHECK. "Always ifTrue: ?"
	builder addLiteral: #ifTrue:.

	trueLabel := self labelBlock: aDRBranch trueBranch.
	falseLabel := self labelBlock: aDRBranch falseBranch.
		
	builder jumpAheadTo: falseLabel if: false.
	builder jumpAheadTo: trueLabel.

]

{ #category : 'API' }
DRBytecodeGenerator >> generateTargetASTFromIR: aDRControlFlowGraph methodName: selector [

	aDRControlFlowGraph reversePostOrderBlocks do: [ :block |
		self visitBasicBlock: block ]
]

{ #category : 'initialization' }
DRBytecodeGenerator >> initialize [

	builder := IRBuilder new.
	numArgs := 0.
	
	vectorTempIndex:= nil.
]

{ #category : 'API' }
DRBytecodeGenerator >> interpretInitializeScope: scope [

	| args  |	
	args := scope argumentNames.
	
	"Add arguments"
	args do: [ :arg| 
		builder addTemp: arg ].
	
	scope copiedVarNames do: [ :tmp| 
		builder addTemp: tmp ].
	
	scope outerCopiedVarNames do: [ :var |
		builder addTemp: var ].
	
	"Add local temp"
	scope tempVarNames do: [ :var |
		builder addTemp: var ].
		
	"Add own temp vectors (could be many due to inlinings)"
	scope definedTempVectors keysAndValuesDo: [ :vector :temps |
		self createTempVector: temps vectorName: vector
		 ].
]

{ #category : 'testing' }
DRBytecodeGenerator >> isResultInstruction: aDRInstruction [

	^ aDRInstruction users isEmpty
		or: [ aDRInstruction isStore
			or: [ aDRInstruction class = DRInitializeScope ] ]
]

{ #category : 'testing' }
DRBytecodeGenerator >> isSelf: aDRInstruction [

	^ aDRInstruction simpleConstantFold asDRValue isLoadReceiver
]

{ #category : 'jump' }
DRBytecodeGenerator >> labelBlock: aDRBasicBlock [

	^ ('b' , aDRBasicBlock id asString) asSymbol
]

{ #category : 'accessing' }
DRBytecodeGenerator >> methodName: aString [

	methodName := aString
]

{ #category : 'accessing' }
DRBytecodeGenerator >> numArgs: anInteger [

	numArgs := anInteger.
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> sendMessage: selector fromInstruction: aDRInstruction [

	| sendAST |
	aDRInstruction operands do: [ :o | o acceptVisitor: self ].

	"TODO: Avoid come back to the AST. Include super in the IR."
	sendAST := aDRInstruction originAST.
	(sendAST ifNotNil: [sendAST superOf])
		ifNil: [ builder send: selector ]
		ifNotNil: [ :behavior |  builder send: selector toSuperOf: behavior ].

	aDRInstruction isConditionalBranch ifFalse: [
		aDRInstruction users ifEmpty: [ 
			builder popTop ] ]
]

{ #category : 'building' }
DRBytecodeGenerator >> targetAST [

	| method ir |
	ir := builder ir.
	ir numArgs: numArgs.

	method := ir compiledMethod.
	method selector: methodName.
	^ method
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitAddition: aDRAdd [

	self sendMessage: #+ fromInstruction: aDRAdd
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitArrayNode: aDRArrayNode [

	aDRArrayNode operands size > 127 ifTrue: [ "Long form: using at:put:"
		builder pushLiteralVariable: Array binding.
		builder pushLiteral: aDRArrayNode operands size.
		builder send: #new:.
		aDRArrayNode operands withIndexDo: [ :each :index |
			builder pushDup.
			builder pushLiteral: index.
			each acceptVisitor: self.
			builder send: #at:put:.
			builder popTop ].
		^ self ].

	aDRArrayNode operands do: [ :each | each acceptVisitor: self ].

	builder pushConsArray: aDRArrayNode operands size
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitBasicBlock: aDRBasicBlock [

	aDRBasicBlock hasPredecessors ifTrue: [
		| label |
		"Somebody will jump to me, set a target"
		label := self labelBlock: aDRBasicBlock.
		aDRBasicBlock predecessors do: [ :pred |
			pred endInstruction isBackJump
				ifTrue: [ builder jumpBackTarget: label ]
				ifFalse: [ builder jumpAheadTarget: label ] ] ].

	aDRBasicBlock instructionsDo: [ :i |
		(self isResultInstruction: i) ifTrue: [ i acceptVisitor: self ] ]
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitBitAnd: aDRBitAnd [ 

	self sendMessage: #bitAnd: fromInstruction: aDRBitAnd 
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitBitOr: aDRBitOr [ 

		self sendMessage: #bitOr: fromInstruction: aDRBitOr 
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitBitShift: aDRBitShift [ 

	self sendMessage: #bitShift: fromInstruction: aDRBitShift 
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitBlockClosure: aDRBlockClosure [

	| compiledBlock blockCFG blockBytecodeGenerator copiedValues |

	blockCFG := aDRBlockClosure blockCFG.
	
	blockCFG applyOptimisation: DRFrameInfoCleaner new.
	blockCFG applyOptimisation: DRBranchCollapse new.
	blockCFG applyOptimisation: DRPhiSimplication new.
	blockCFG applyOptimisation: (DRSCCP then: DRDeadCodeElimination).
	DRBreakCriticalEdges new applyTo: blockCFG.
	DRLocalVariableInstructionScheluder new applyTo: blockCFG.
	blockCFG applyOptimisation: DRCleanInlinedClosures new.
	blockCFG applyOptimisation: DRCleanScopes new.
	blockCFG applyOptimisation: DRDeadCodeElimination new.
	
	blockBytecodeGenerator := DRBytecodeBlockGenerator new.
	blockBytecodeGenerator blockScope: blockCFG scope.
	blockBytecodeGenerator generateTargetASTFromIR: blockCFG.	
	compiledBlock := blockBytecodeGenerator
		                 compileBlockFrom: blockCFG
		                 withScope: blockCFG scope.
	
	copiedValues := blockCFG scope outerScope outerCopiedVarNames, blockCFG scope copiedVarNames. "copied vars + temp vector"
	builder
		pushFullClosureCompiledBlock: compiledBlock
		copiedValues: copiedValues
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitBranchIfCondition: aDRConditionalBranch [

	aDRConditionalBranch condition
		acceptVisitor: self
		withBranch: aDRConditionalBranch.

	self generateJump: aDRConditionalBranch
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitConstant: aDRConstantValue [

	aDRConstantValue value isLiteral ifFalse: [
		aDRConstantValue value isThisContextVariable ifTrue: [
			^ builder pushThisContext ].
		aDRConstantValue value isGlobalVariable ifTrue: [
			^ builder pushLiteralVariable: aDRConstantValue value ] ].

	builder pushLiteral: aDRConstantValue value
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitCopy: aDRCopy [

	aDRCopy operand1 acceptVisitor: self
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitDivision: aDRDivision [ 
	"TODO: / and // are compiled as this instruction"
	| selector |
	selector := 	aDRDivision originAST ifNotNil: [ :ast | ast selector ] ifNil: [ #/ ].
	self sendMessage: selector fromInstruction: aDRDivision 
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitEqualsThan: aDREqualsThanComparison inBranch: aDRBranchIfCondition [

	self sendMessage: #= fromInstruction: aDRBranchIfCondition
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitGetConditionCode: aDRGetConditionCode [ 

	aDRGetConditionCode condition acceptVisitor: self withBranch: aDRGetConditionCode
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitGreaterOrEqualsThan: aDRGreaterOrEqualsThanComparison inBranch: aDRBranch [

	self sendMessage: #'>=' fromInstruction: aDRBranch
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitGreaterThan: aDRGreaterThanComparison inBranch: aDRBranchIfCondition [

	self sendMessage: #> fromInstruction: aDRBranchIfCondition
]

{ #category : 'API' }
DRBytecodeGenerator >> visitInitializePragma: aDRInitializePragma [ 
	
	builder irPrimitive: aDRInitializePragma primitiveFromPragma .

	aDRInitializePragma pragmas do: [ :each | 
		each acceptVisitor: self .
		"TO DO: if the pragma is a primitive that defines an error variable, we need to store error value"
	].
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitInitializeScope: aDRInitializeScope [ 

	self interpretInitializeScope: aDRInitializeScope scope
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitJump: aDRJump [

	| targetLabel |
	targetLabel := self labelBlock: aDRJump target.

	aDRJump isBackJump ifTrue: [
		^ builder jumpBackTo: targetLabel ].

	^ builder jumpAheadTo: targetLabel
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitLessOrEqualsThan: aDRLessOrEqualsThanComparison inBranch: aDRGetConditionCode [

	self sendMessage: #'<=' fromInstruction: aDRGetConditionCode
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitLessThan: aDRLessThanComparison inBranch: aDRBranchIfCondition [

	self sendMessage: #< fromInstruction: aDRBranchIfCondition
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitLoadArgument: aDRLoadArgument [
	
	builder pushTemp: aDRLoadArgument variableName 
	
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitLoadInstVar: aDRLoadInstVar [
	
	(self isSelf: aDRLoadInstVar operand1) ifTrue: [
		builder pushInstVar: aDRLoadInstVar index.
		^ self 
	].

	aDRLoadInstVar operand1 acceptVisitor: self.
	builder pushLiteral: aDRLoadInstVar index.
	builder send: #instVarAt:.
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitLoadLiteralVariable: aDRLoadLiteralVariable [ 

	builder pushLiteralVariable: aDRLoadLiteralVariable operand1 value
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitLoadReceiver: aDRLoadReceiver [ 
	
	"We write the receiver as pushSelf only we are on the toplevel scope.
	Otherwise this instruction should have been transformed before to another expression"
	self assert: aDRLoadReceiver operand1 scope homeScope == aDRLoadReceiver controlFlowGraph scope homeScope.

	builder pushReceiver
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitLoadTemporaryVariable: aDRLoadTemporaryVariable [

	builder
		pushRemoteTemp: aDRLoadTemporaryVariable variableName
		inVector: aDRLoadTemporaryVariable scope tempVectorName
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitMessageSend: aDRMessageSend [ 

	self sendMessage: aDRMessageSend selector fromInstruction: aDRMessageSend
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitMod: aDRMod [

	self sendMessage: #\\ fromInstruction: aDRMod
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitMultiply: aDRMultiply [

	self sendMessage: #* fromInstruction: aDRMultiply
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitNegate: aDRNegate [ 

	self sendMessage: #negated fromInstruction: aDRNegate
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitNoop: aDRNoop [

	"Do nothing"

	
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitNullValue: aDRNullValue [

	builder pushLiteral: nil
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitPhiFunction: aDRPhiFunction [

	self error: 'Phi functions are not compiled'
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitPhysicalRegister: aDRPhysicalRegister [

	self flag: #TODO. "Remove physical registers, use LoadReceiver / LoadArgument instructions"
	aDRPhysicalRegister name = 'ReceiverResultReg' ifTrue: [ ^ builder pushReceiver ].
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitPop: aDRPop [ 

	"The value is already in the stack, then do nothing"
]

{ #category : 'API' }
DRBytecodeGenerator >> visitPragmaNode: aPragmaNode [ 
	
	builder addPragma: aPragmaNode pragma.
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitPush: aDRPush [ 

	"Values are pushed on visiting, do nothing here"
	aDRPush operand1 acceptVisitor: self
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitReturn: aDRReturn [ 

	aDRReturn operand1 acceptVisitor: self.
	builder returnTop.
]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitStoreInstVar: aDRStoreInstanceVariable [
	
	1halt.
	(self isSelf: aDRStoreInstanceVariable operand1) ifTrue: [
		aDRStoreInstanceVariable operand3 acceptVisitor: self.
		builder storeInstVar: aDRStoreInstanceVariable operand2 value.
		aDRStoreInstanceVariable users isEmpty ifTrue: [ 
			builder popTop.
		].
		^ self 
	].
	aDRStoreInstanceVariable operand1 acceptVisitor: self.
	builder pushLiteral: aDRStoreInstanceVariable operand2 value.
	aDRStoreInstanceVariable operand3 acceptVisitor: self.
	builder send: #instVarAt:put:.
	builder popTop
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitStoreLiteralVariable: aDRStoreLiteralVariable [

	| value |
	value := aDRStoreLiteralVariable operand2.
	value acceptVisitor: self.

	builder storeIntoLiteralVariable:
		aDRStoreLiteralVariable operand1 value.

	aDRStoreLiteralVariable hasUsers ifFalse: [ builder popTop ]
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitStoreTempVar: aDRStoreTemporaryVariable [

	| value |
	value := aDRStoreTemporaryVariable operand1 simpleConstantFold asDRValue.
	"Avoid store of stores, they should be compiled as store + read"	
	self assert: value isStoreTemporaryVariable not.
	
	value acceptVisitor: self.
	
	aDRStoreTemporaryVariable isInTempVector
	 ifTrue: [  builder
		storeRemoteTemp: aDRStoreTemporaryVariable operand1 value
		inVector: aDRStoreTemporaryVariable scope tempVectorName.
	] 
	ifFalse: [ builder storeTemp: aDRStoreTemporaryVariable operand1 value. ].

	"Stores should not have users, only block closures catch temporaries"	
	self assert: (aDRStoreTemporaryVariable users allSatisfy: [ :each | each isDRBlockClosure ]).		

	builder popTop

]

{ #category : 'ir-to-target' }
DRBytecodeGenerator >> visitSubstract: aDRSubstract [

	self sendMessage: #- fromInstruction: aDRSubstract
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitTemporaryVariable: aDRLoadTemporaryVariable [


	aDRLoadTemporaryVariable isInTempVector 
	ifTrue: [ builder pushRemoteTemp: aDRLoadTemporaryVariable operand1 value
		inVector: aDRLoadTemporaryVariable scope tempVectorName 
	] 
	ifFalse: [ builder pushTemp: aDRLoadTemporaryVariable operand1 value
	]

	
]

{ #category : 'visiting' }
DRBytecodeGenerator >> visitTypeOf: aDRTypeOf inBranch: aDRBranchIfCondition [ 

	aDRBranchIfCondition operand1 acceptVisitor: self.
	builder send: #class.
	builder pushLiteralVariable: aDRBranchIfCondition operand2 value classType binding.
	builder send: #=.
]
