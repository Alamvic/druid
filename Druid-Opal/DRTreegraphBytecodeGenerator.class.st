Class {
	#name : 'DRTreegraphBytecodeGenerator',
	#superclass : 'Object',
	#instVars : [
		'methodName',
		'numArgs',
		'vectorTempIndex',
		'generationStack',
		'opalBytecodeBuilder',
		'generationStacks',
		'alreadyGenerated'
	],
	#category : 'Druid-Opal-BytecodeGeneration',
	#package : 'Druid-Opal',
	#tag : 'BytecodeGeneration'
}

{ #category : 'state stack' }
DRTreegraphBytecodeGenerator >> abstractPop: aDRInstruction [
	"The top should be the given DRInstruction. Otherwise fail"

	self
		assert: generationStack top == aDRInstruction
		description: 'The stack value is not what was expected'.
	^ generationStack pop
]

{ #category : 'state stack' }
DRTreegraphBytecodeGenerator >> abstractPush: aValue [

	generationStack push: aValue
]

{ #category : 'API' }
DRTreegraphBytecodeGenerator >> createTempVector: temporariesList vectorName: vectorName [

	opalBytecodeBuilder createTempVectorNamed: vectorName withVars: temporariesList
]

{ #category : 'as yet unclassified' }
DRTreegraphBytecodeGenerator >> ensureOperandsOnStack: aDRInstruction [
	
	| operandsToGenerate |
	operandsToGenerate := self instructionOperands: aDRInstruction.
	operandsToGenerate do: [ :e | self visitInstruction: e ].
	self reorderOperands: operandsToGenerate.
	^ operandsToGenerate
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> generateJump: aDRBranch [

	| createJumpToEnd trueLabel falseLabel |
	self flag: #TOCHECK. "Always ifTrue: ?"
	opalBytecodeBuilder addLiteral: #ifTrue:.

	trueLabel := self labelBlock: aDRBranch trueBranch.
	falseLabel := self labelBlock: aDRBranch falseBranch.
		
	opalBytecodeBuilder jumpAheadTo: falseLabel if: false.
	opalBytecodeBuilder jumpAheadTo: trueLabel.

]

{ #category : 'API' }
DRTreegraphBytecodeGenerator >> generateTargetASTFromIR: aDRControlFlowGraph methodName: selector [

	aDRControlFlowGraph reversePostOrderBlocks do: [ :block |
		self visitBasicBlock: block ]
]

{ #category : 'API' }
DRTreegraphBytecodeGenerator >> incomingCopiedVarNamesFor: scope [
	"The copied variable names that this scope receives from enclosing scopes and that must be registered as temps when initializing it. A method generator receives none; the block generator adds its root scope incoming copies."

	^ #(  )
]

{ #category : 'initialization' }
DRTreegraphBytecodeGenerator >> initialize [

	opalBytecodeBuilder := OCIRBuilder new.
	numArgs := 0.
	
	generationStacks := Dictionary new.
	alreadyGenerated := Set new.
]

{ #category : 'as yet unclassified' }
DRTreegraphBytecodeGenerator >> instructionOperands: aDRInstruction [

	(aDRInstruction isInstruction and: [ aDRInstruction isDRBlockClosure ])
		ifTrue: [ 
			"We do not need to push anything, that's done by the builder itself.
			Strange, huh?"
			^ #(  ) ].
	
	"Pops really have no operands. Why do they have operands?
	This is a leftover of a different Pop instruction from the Cogit"
	(aDRInstruction isInstruction and: [ aDRInstruction isPop ])
		ifTrue: [ ^ #(  ) ].
	
	"Load/Store i.v.s have different behavior depending on inlined or self accesses...
	Check the corresponding visit methods, they expect different stack layouts"
	(aDRInstruction isInstruction and: [ aDRInstruction isLoadInstanceVariable ]) ifTrue: [
			^ (self isSelf: aDRInstruction operand1)
				  ifTrue: [ #(  ) ]
				  ifFalse: [ aDRInstruction operands ] ].
	(aDRInstruction isInstruction and: [ aDRInstruction isStoreInstanceVariable ]) ifTrue: [
			^ (self isSelf: aDRInstruction operand1)
				  ifTrue: [ { aDRInstruction operands last } ]
				  ifFalse: [ aDRInstruction operands ] ].
	^ aDRInstruction operands select: [ :e | e class ~= DRInitializeScope ]
]

{ #category : 'API' }
DRTreegraphBytecodeGenerator >> interpretInitializeScope: scope [

	| args ownLocalTemps |
	args := scope argumentNames.

	"Arguments"
	args do: [ :arg | opalBytecodeBuilder addTemp: arg ].

	"Copied values incoming from outer scopes"
	(self incomingCopiedVarNamesFor: scope) do: [ :var |
		opalBytecodeBuilder addTemp: var ].

	"Own local temps (regular tempVars + temps copied to inner blocks, excluding arguments)"
	ownLocalTemps := scope tempVarNames
	                 ,
	                 (scope outerCopiedVarNames reject: [ :var |
		                  args includes: var ]).
	ownLocalTemps do: [ :var | opalBytecodeBuilder addTemp: var ].

	"Own temp vectors (could be many due to inlinings)"
	scope definedTempVectors keysAndValuesDo: [ :vector :temps |
		self createTempVector: temps vectorName: vector ]
]

{ #category : 'testing' }
DRTreegraphBytecodeGenerator >> isSelf: aDRInstruction [

	^ aDRInstruction simpleConstantFold asDRValue isLoadReceiver
]

{ #category : 'as yet unclassified' }
DRTreegraphBytecodeGenerator >> jumpPredecessors: aDRBasicBlock [

	| label |
	"Somebody will jump to me, set a target"
	label := self labelBlock: aDRBasicBlock.
	aDRBasicBlock predecessors do: [ :pred |
			pred endInstruction isBackJump
				ifTrue: [ opalBytecodeBuilder jumpBackTarget: label ]
				ifFalse: [ opalBytecodeBuilder jumpAheadTarget: label ] ]
]

{ #category : 'jump' }
DRTreegraphBytecodeGenerator >> labelBlock: aDRBasicBlock [

	^ ('b' , aDRBasicBlock id asString) asSymbol
]

{ #category : 'accessing' }
DRTreegraphBytecodeGenerator >> mergeStacks: predecessorStacks [

	| newStack stackSize |
	self validateMergeStacks: predecessorStacks.
	stackSize := predecessorStacks first size.
	newStack := Stack new.
	stackSize > 0 ifTrue: [
		stackSize to: 1 do: [ :i |
			| firstValue merged |
			firstValue := predecessorStacks first at: i.
			"If all have the same value, keep it"
			merged := (predecessorStacks allSatisfy: [ :stack |
				(stack at: i) = firstValue ])
					ifTrue: [ firstValue ]
					ifFalse: [ DRNullValue new ].
			newStack push: merged ] ].
	^ newStack
]

{ #category : 'accessing' }
DRTreegraphBytecodeGenerator >> methodName: aString [

	methodName := aString
]

{ #category : 'instance creation' }
DRTreegraphBytecodeGenerator >> newStackFor: aDRBasicBlock [
	"We enter a basic block. Each block has its own stack.
	We should merge the stacks of the predecessors here, and validate that they are conherent: all same size"

	^ aDRBasicBlock predecessors ifEmpty: [ Stack new ] ifNotEmpty: [
			  (aDRBasicBlock predecessors size = 1 or: [
					   aDRBasicBlock predecessors anySatisfy: [ :p |
						   (generationStacks includesKey: p) not ] ])
				  ifTrue: [
						  (generationStacks at:
							   (aDRBasicBlock predecessors detect: [ :p |
								    generationStacks includesKey: p ])) copy ]
				  ifFalse: [
						  | predecessorStacks newStack |
						  predecessorStacks := aDRBasicBlock predecessors collect: [ :p |
							                       generationStacks at: p ].
						  self mergeStacks: predecessorStacks ] ]
]

{ #category : 'accessing' }
DRTreegraphBytecodeGenerator >> numArgs: anInteger [

	numArgs := anInteger.
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> pushValues: values usingIndexMap: operandStackMap [
	"Push each value back from its swap temp, in the given order, mirroring the abstract stack."

	values do: [ :value |
			| index |
			index := operandStackMap at: value.
			opalBytecodeBuilder pushTemp: ('swap' , index asString) asSymbol.
			self abstractPush: value ]
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> reorderOperands: operands [
	"Maybe there is nothing to do"

	| operandStackMap stackDepthToReorder tempNames reorderedInstructions otherInstructions |
	self assert: generationStack size >= operands size.
	(generationStack first: operands size) reversed = operands asArray
		ifTrue: [ ^ self ].

	operandStackMap := Dictionary new.

	"An operand may occur several times on the stack (when user references it more than once).
	The reordering must cover the last index"
	operands do: [ :op |
			operandStackMap
				at: op
				put: (generationStack lastIndexOf: op ifAbsent: [ self error ]) ].


	stackDepthToReorder := operandStackMap values max.
	1 to: stackDepthToReorder do: [ :i |
	operandStackMap at: (generationStack at: i) put: i ].
	tempNames := (1 to: stackDepthToReorder) collect: [ :idx |
		             ('swap' , idx asString) asSymbol ].
	
	(stackDepthToReorder > 10) ifTrue: [ 
		'Long stack depth (' trace.
		stackDepthToReorder trace.
		') ' trace.
		methodName traceCr ].
	
	"Store all values into temps"
	opalBytecodeBuilder addTemps: tempNames.
	tempNames do: [ :n |
			opalBytecodeBuilder storeTemp: n.
			opalBytecodeBuilder popTop ].
	reorderedInstructions := (generationStack first: stackDepthToReorder)
		                         reversed.
	stackDepthToReorder timesRepeat: [
		self abstractPop: generationStack top ].

	"Take care of dups!"
	otherInstructions := reorderedInstructions asOrderedCollection.
	operands do: [ :op | otherInstructions remove: op ].

	"Push all but the ones we care about"
	otherInstructions do: [ :i |
			| index |
			index := operandStackMap at: i.
			opalBytecodeBuilder pushTemp: ('swap' , index asString) asSymbol.
			self abstractPush: i ].
	"Finally push the ones we care about!"
	operands do: [ :i |
			| index |
			index := operandStackMap at: i.
			opalBytecodeBuilder pushTemp: ('swap' , index asString) asSymbol.
			self abstractPush: i ].

	"Let's see if swapping fixed the order"
	self assert:
		(generationStack first: operands size) reversed = operands asArray
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> sendMessage: selector fromInstruction: aDRInstruction [

	| sendAST |

	"TODO: Avoid come back to the AST. Include super in the IR."
	sendAST := aDRInstruction originAST.
	(sendAST ifNotNil: [ sendAST superOf ])
		ifNil: [ opalBytecodeBuilder send: selector ]
		ifNotNil: [ :behavior | opalBytecodeBuilder send: selector toSuperOf: behavior ]
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> stackIndexMapForOperands: operands [
	"Answer a map from each value in the top of the generation stack to its index (1 is the top), covering at least the deepest occurrence of every operand.
	An operand may occur several times on the stack (duplicated by its pusher for a user referencing it more than once), so the map must be built from the last occurrence of each operand, not just the topmost one."

	| operandStackMap stackDepthToReorder |
	operandStackMap := Dictionary new.
	operands do: [ :op |
			operandStackMap
				at: op
				put: (generationStack lastIndexOf: op ifAbsent: [ self error ]) ].
	stackDepthToReorder := operandStackMap values max.
	1 to: stackDepthToReorder do: [ :i |
	operandStackMap at: (generationStack at: i) put: i ].
	^ operandStackMap
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> storeTopStackValuesIntoSwapTemps: stackDepthToReorder [
	"Store the top stackDepthToReorder values into swap temps (the top value into swap1, the next into swap2, and so on), pop them from the abstract stack, and answer them from bottom to top."

	| reorderedInstructions tempNames |
	stackDepthToReorder > 10 ifTrue: [
			'Long stack depth (' trace.
			stackDepthToReorder trace.
			') ' trace.
			methodName traceCr ].
	tempNames := (1 to: stackDepthToReorder) collect: [ :idx |
		             ('swap' , idx asString) asSymbol ].
	opalBytecodeBuilder addTemps: tempNames.
	tempNames do: [ :n |
			opalBytecodeBuilder storeTemp: n.
			opalBytecodeBuilder popTop ].
	reorderedInstructions := (generationStack first: stackDepthToReorder)
		                         reversed.
	stackDepthToReorder timesRepeat: [
		self abstractPop: generationStack top ].
	^ reorderedInstructions
]

{ #category : 'building' }
DRTreegraphBytecodeGenerator >> targetAST [

	| method ir |
	ir := opalBytecodeBuilder ir.
	ir numArgs: numArgs.

	method := ir compiledMethod.
	method selector: methodName.
	^ method
]

{ #category : 'as yet unclassified' }
DRTreegraphBytecodeGenerator >> validateMergeStacks: predecessorStacks [

	predecessorStacks ifEmpty: [ self error: 'No predecessors found' ].

	(predecessorStacks allSatisfy: [ :stack |
		 stack size = predecessorStacks first size ]) ifFalse: [
			| sizes |
			sizes := predecessorStacks collect: #size as: Array.
			self error: 'Predecessors stacks mismatch sizes: ' , sizes asString ]
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitAddition: aDRAdd [

	self sendMessage: #+ fromInstruction: aDRAdd
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitAnd: aDRAnd [

	self sendMessage: #and: fromInstruction: aDRAnd
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitArrayNode: aDRArrayNode [

	aDRArrayNode operands size > 127 ifTrue: [ 
		"The frame does not support this stack size!
			Rollback pushed operands and use the long form"
		aDRArrayNode operands size timesRepeat: [ opalBytecodeBuilder popTop ].
		"Long form: using at:put:"
		opalBytecodeBuilder pushLiteralVariable: Array binding.
		opalBytecodeBuilder pushLiteral: aDRArrayNode operands size.
		opalBytecodeBuilder send: #new:.
		aDRArrayNode operands withIndexDo: [ :each :index |
			opalBytecodeBuilder pushDup.
			opalBytecodeBuilder pushLiteral: index.
			each acceptVisitor: self.
			opalBytecodeBuilder send: #at:put:.
			opalBytecodeBuilder popTop ].
		^ self ].

	opalBytecodeBuilder pushConsArray: aDRArrayNode operands size.
	
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitBasicBlock: aDRBasicBlock [
	"This is the tree graph algo.
	We only start from the roots of the graph, i.e., mandatory instructions with side effects.
	Then we visit depth first post order.
	We only visit the current instruction if all dependencies are visited
		- data dependencies
		- effect dependencies
	For each instruction,
	 - consume the operands from the stack.
	 - gen the instruction
	 - pop it if no more users
	"

	aDRBasicBlock hasPredecessors ifTrue: [
		self jumpPredecessors: aDRBasicBlock ].

	generationStack := self newStackFor: aDRBasicBlock.
	generationStacks at: aDRBasicBlock put: generationStack.

	aDRBasicBlock instructionsDo: [ :i |
		i isMandatoryInstruction ifTrue: [ self visitInstruction: i ] ].

	"Remove it so we avoid stack confusion :)"
	generationStack := nil
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitBitAnd: aDRBitAnd [ 

	self sendMessage: #bitAnd: fromInstruction: aDRBitAnd 
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitBitOr: aDRBitOr [

	self sendMessage: #bitOr: fromInstruction: aDRBitOr
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitBitShift: aDRBitShift [ 

	self sendMessage: #bitShift: fromInstruction: aDRBitShift 
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitBlockClosure: aDRBlockClosure [

	| compiledBlock blockCFG blockBytecodeGenerator copiedValues |
	blockCFG := aDRBlockClosure blockCFG.

	blockCFG applyOptimisation: DRFrameInfoCleaner new.
	blockCFG applyOptimisation: DRBranchCollapse new.
	blockCFG applyOptimisation: DRPhiSimplication new.
	blockCFG applyOptimisation: (DRSCCP then: DRDeadCodeElimination).

	blockCFG applyOptimisation: DRCleanInlinedClosures new.
	blockCFG applyOptimisation: DRCleanScopes new.
	blockCFG applyOptimisation: DRDeadCodeElimination new.
	blockCFG applyOptimisation: DRCopyPropagation new.

	"First break critical edges so we can resolve phis into the right blocks"
	DRBreakCriticalEdges new applyTo: blockCFG.
	DRPhiInstructionStackScheluder new applyTo: blockCFG.
	DRNonLocalVarsInPredecessorsScheluder new applyTo: blockCFG.
	blockCFG applyOptimisation: DRDeadCodeElimination new.

	blockBytecodeGenerator := DRTreegraphBytecodeBlockGenerator new.
	blockBytecodeGenerator blockScope: blockCFG scope.
	blockBytecodeGenerator generateTargetASTFromIR: blockCFG.
	compiledBlock := blockBytecodeGenerator
		                 compileBlockFrom: blockCFG
		                 withScope: blockCFG scope.

	copiedValues := blockCFG scope allIncomingCopiedVarNames.

	opalBytecodeBuilder
		pushFullClosureCompiledBlock: compiledBlock
		copiedValues: copiedValues
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitBranchIfCondition: aDRConditionalBranch [

	aDRConditionalBranch condition
		acceptVisitor: self
		withBranch: aDRConditionalBranch.

	self generateJump: aDRConditionalBranch
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitConstant: aDRConstantValue [

	aDRConstantValue value isLiteral ifFalse: [
			aDRConstantValue value isThisContextVariable
				ifTrue: [ ^ opalBytecodeBuilder pushThisContext ].
			aDRConstantValue value isGlobalVariable
				ifTrue: [ ^ opalBytecodeBuilder pushLiteralVariable: aDRConstantValue value ].
			(aDRConstantValue value isKindOf: DRClassType)
				ifTrue: [ ^ opalBytecodeBuilder pushLiteralVariable: aDRConstantValue value binding ] ].

	opalBytecodeBuilder pushLiteral: aDRConstantValue value
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitCopy: aDRCopy [

	"gen does nothing for a copy!"
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitDivision: aDRDivision [ 
	"TODO: / and // are compiled as this instruction"
	| selector |
	selector := 	aDRDivision originAST ifNotNil: [ :ast | ast selector ] ifNil: [ #/ ].
	self sendMessage: selector fromInstruction: aDRDivision 
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitEqualsThan: aDREqualsThanComparison inBranch: aDRBranchIfCondition [

	self sendMessage: #= fromInstruction: aDRBranchIfCondition
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitGetConditionCode: aDRGetConditionCode [ 

	aDRGetConditionCode condition acceptVisitor: self withBranch: aDRGetConditionCode
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitGreaterOrEqualsThan: aDRGreaterOrEqualsThanComparison inBranch: aDRBranch [

	self sendMessage: #'>=' fromInstruction: aDRBranch
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitGreaterThan: aDRGreaterThanComparison inBranch: aDRBranchIfCondition [

	self sendMessage: #> fromInstruction: aDRBranchIfCondition
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitInitializePragma: aDRInitializePragma [ 
	
	opalBytecodeBuilder irPrimitive: aDRInitializePragma primitiveFromPragma .

	aDRInitializePragma pragmas do: [ :each | 
		each acceptVisitor: self .
		"TO DO: if the pragma is a primitive that defines an error variable, we need to store error value"
	].
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitInitializeScope: aDRInitializeScope [ 

	self interpretInitializeScope: aDRInitializeScope scope
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitInstruction: aDRInstruction [

	| repush sizeBefore operands userSize userReferences users |
	"Make constant values pushed every time instead of fetched from the stack.
	LoadReceiver and copies of non-instruction values are also pushed every
	time: they have no side effects, and their users may live in blocks or
	CFGs whose stacks do not share the dup copies pushed for the other users."
	repush := aDRInstruction isLoadReceiver or: [
			          aDRInstruction isCopy and: [
					          aDRInstruction operand1 isInstruction not and: [
						          aDRInstruction isMandatoryInstruction not ] ] ].
	(aDRInstruction isInstruction and: [
		 repush not and: [ alreadyGenerated includes: aDRInstruction ] ])
		ifTrue: [ ^ self ].
	repush ifFalse: [ alreadyGenerated add: aDRInstruction ].

	"Visit dependencies"
	operands := self ensureOperandsOnStack: aDRInstruction.
	"Closures have a dependency to the value, but they do not need to be pushed,
	so they are actually not popped either"
	users := aDRInstruction class = DRInitializeScope
		         ifTrue: [ #(  ) ]
		         ifFalse: [
		         aDRInstruction users reject: [ :u | u isDRBlockClosure ] ].
	"A user may reference this instruction several times in its operands. 
	Each reference	needs its own copy on the stack"
	userReferences := users sum: [ :u | u operands occurrencesOf: aDRInstruction ].

	sizeBefore := generationStack size.

	"Do the instruction's GEN"
	aDRInstruction acceptVisitor: self.

	"Maintain abstract stack.
	First check nobody broke it.
	Then pop the operands -- we can do it unconditionally because they have been dupped by the pusher.
	Finally, push myself"
	self assert: sizeBefore = generationStack size.

	"Sync abstract stack"
	operands reversed do: [ :e | self abstractPop: e ].

	"Pop this instruction value if this is an instruction, not a value"
	((aDRInstruction class = DRInitializeScope) not and: [
		 aDRInstruction isInstruction ]) ifTrue: [ "Return, jump, initscope, do not push a result, no need to pop."
			(users isEmpty and: [
					 aDRInstruction isReturn not and: [
							 aDRInstruction isJump not and: [
									 ({
										  DRInitializeScope.
										  DRInitializePragma } includes: aDRInstruction class) not
										 and: [ aDRInstruction isPush not ] ] ] ]) ifTrue: [
				opalBytecodeBuilder popTop ].
			(repush not and: [ userReferences > 1 ]) ifTrue: [
				userReferences - 1 timesRepeat: [ opalBytecodeBuilder pushDup ] ] ].

	"Push this instruction"
	userSize := (aDRInstruction isInstruction and: [ repush not ])
		            ifTrue: [ userReferences ]
		            ifFalse: [ 1 ].
	userSize timesRepeat: [ self abstractPush: aDRInstruction ]
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitInterpreterValue: aDRInterpreterValue [ 

	self flag: #TODO. "It is always self ?"
	opalBytecodeBuilder pushReceiver
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitJump: aDRJump [

	| targetLabel |
	targetLabel := self labelBlock: aDRJump target.

	aDRJump isBackJump ifTrue: [
		^ opalBytecodeBuilder jumpBackTo: targetLabel ].

	^ opalBytecodeBuilder jumpAheadTo: targetLabel
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitLessOrEqualsThan: aDRLessOrEqualsThanComparison inBranch: aDRGetConditionCode [

	self sendMessage: #'<=' fromInstruction: aDRGetConditionCode
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitLessThan: aDRLessThanComparison inBranch: aDRBranchIfCondition [

	self sendMessage: #< fromInstruction: aDRBranchIfCondition
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitLoadArgument: aDRLoadArgument [

	opalBytecodeBuilder pushTemp: aDRLoadArgument variableName
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitLoadInstVar: aDRLoadInstVar [

	(self isSelf: aDRLoadInstVar operand1) ifTrue: [
			opalBytecodeBuilder pushInstVar: aDRLoadInstVar index.
			^ self ].

	opalBytecodeBuilder send: #instVarAt:
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitLoadLiteralVariable: aDRLoadLiteralVariable [ 

	opalBytecodeBuilder pushLiteralVariable: aDRLoadLiteralVariable operand1 value
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitLoadReceiver: aDRLoadReceiver [

	opalBytecodeBuilder pushReceiver
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitLoadTemporaryVariable: aDRLoadTemporaryVariable [

	aDRLoadTemporaryVariable isInTempVector
		ifTrue: [
				opalBytecodeBuilder
					pushRemoteTemp: aDRLoadTemporaryVariable variableName value
					inVector: aDRLoadTemporaryVariable scope tempVectorName ]
		ifFalse: [
				opalBytecodeBuilder pushTemp:
					aDRLoadTemporaryVariable variableName value ]
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitMessageSend: aDRMessageSend [ 

	self sendMessage: aDRMessageSend selector fromInstruction: aDRMessageSend
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitMod: aDRMod [

	self sendMessage: #\\ fromInstruction: aDRMod
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitMultiply: aDRMultiply [

	self sendMessage: #* fromInstruction: aDRMultiply
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitNegate: aDRNegate [ 

	self sendMessage: #negated fromInstruction: aDRNegate
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitNoop: aDRNoop [

	"Do nothing"

	
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitNotEqualsThan: aDRNotEqualsThanComparison inBranch: aDRBranchIfCondition [

	self sendMessage: #'~=' fromInstruction: aDRBranchIfCondition
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitNullValue: aDRNullValue [

	opalBytecodeBuilder pushLiteral: nil
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitPhiFunction: aDRPhiFunction [

	self error: 'Phi functions are not compiled'
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitPhysicalRegister: aDRPhysicalRegister [

	self flag: #TODO. "Remove physical registers, use LoadReceiver / LoadArgument instructions"
	aDRPhysicalRegister name = 'ReceiverResultReg' ifTrue: [ ^ opalBytecodeBuilder pushReceiver ].
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitPop: aDRPop [

	"Does nothing"
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitPragmaNode: anOCPragmaNode [

	opalBytecodeBuilder addPragma: anOCPragmaNode pragma
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitPush: aDRPush [ 

	"gen does nothing for a push"
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitReturn: aDRReturn [

	opalBytecodeBuilder returnTop
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitStoreInstVar: aDRStoreInstanceVariable [

	(self isSelf: aDRStoreInstanceVariable operand1)
		ifTrue: [ opalBytecodeBuilder storeInstVar: aDRStoreInstanceVariable operand2 value ]
		ifFalse: [ opalBytecodeBuilder send: #instVarAt:put: ]
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitStoreLiteralVariable: aDRStoreLiteralVariable [

	opalBytecodeBuilder storeIntoLiteralVariable: aDRStoreLiteralVariable operand1 value
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitStoreTempVar: aDRStoreTemporaryVariable [

	aDRStoreTemporaryVariable isInTempVector
		ifTrue: [
				opalBytecodeBuilder
					storeRemoteTemp: aDRStoreTemporaryVariable variableName value
					inVector: aDRStoreTemporaryVariable scope tempVectorName ]
		ifFalse: [
				opalBytecodeBuilder storeTemp:
					aDRStoreTemporaryVariable variableName value ]
]

{ #category : 'ir-to-target' }
DRTreegraphBytecodeGenerator >> visitSubstract: aDRSubstract [

	self sendMessage: #- fromInstruction: aDRSubstract
]

{ #category : 'visiting' }
DRTreegraphBytecodeGenerator >> visitTypeOf: aDRTypeOf inBranch: aDRBranchIfCondition [ 

	aDRBranchIfCondition operand1 acceptVisitor: self.
	opalBytecodeBuilder send: #class.
	opalBytecodeBuilder pushLiteralVariable: aDRBranchIfCondition operand2 value classType binding.
	opalBytecodeBuilder send: #=.
]
