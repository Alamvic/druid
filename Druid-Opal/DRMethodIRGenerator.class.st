Class {
	#name : 'DRMethodIRGenerator',
	#superclass : 'DRIRGenerator',
	#category : 'Druid-Opal-Compiler',
	#package : 'Druid-Opal',
	#tag : 'Compiler'
}

{ #category : 'adding' }
DRMethodIRGenerator >> addAssignmentInstructionFrom: anAssignmentNode instructionKind: aClass operands: operands [

	| store load scope |
	store := self
		         addInstructionWithNoResultFrom: anAssignmentNode
		         instructionKind: aClass
		         operands: operands.

	self popOperand.

	load := self
		        addInstructionFrom: anAssignmentNode variable
		        instructionKind: aClass loadInstructionKind
		        operands: operands allButLast.

	store isScopedInstruction ifTrue: [
		scope := self lookupScopeDefiningVariable: anAssignmentNode variable.
		store scope: scope.
		load scope: scope ].

	^ load
]

{ #category : 'execution state' }
DRMethodIRGenerator >> addFrameReturn: aDRStackFrame [

	| return |
	return := super addFrameReturn: aDRStackFrame.
	self scope returnInstruction: return.
	^ return
]

{ #category : 'building' }
DRMethodIRGenerator >> blockClosureFor: aRBBlockNode [

	                | block |
	                block := self
		                         addInstructionFrom: aRBBlockNode
		                         instructionKind: DRBlockClosure.
	                block
		                blockNode: aRBBlockNode;
		                outerContext: self topFrame;
		                yourself.
	                self scope initInstruction ifNotNil: [ :init |
		                block addOperand: init ].
	                ^ block
]

{ #category : 'building' }
DRMethodIRGenerator >> blockClosureGenerator [

	| blockGenerator |
	blockGenerator := DRBlockIRGenerator new.
	blockGenerator instructionFactory: self instructionFactory.
	blockGenerator initializeIR.
	
	"For debugging?"
	blockGenerator variableFrame: self topFrame copy.
	
	blockGenerator ir scope
		outerScope: self scope;
		id: self instructionFactory allocateScopeId.
		
	^ blockGenerator
]

{ #category : 'activation' }
DRMethodIRGenerator >> createSelfInstructionFrom: aNode [
	"Answer a new instruction loading self of the method that owns aNode.
	The receiver type is stored in the instruction at creation time because
	the scope init instruction may be removed later by DRCleanScopes."

	| receiver |
	receiver := self
		            addInstructionFrom: aNode
		            instructionKind: DRBCLoadReceiver.
	receiver classType: self scope node methodNode methodClass asDRType.
	^ receiver
]

{ #category : 'activation' }
DRMethodIRGenerator >> defaultReturnValueForMethod: aDRMethod receiver: aReceiver [
	"Answer the value representing self in the activation of aDRMethod.
	It is not considered as pushed on the operand stack."

	^ aReceiver ifNil: [
		self createSelfInstructionFrom: aDRMethod codeNode.
		self popOperand ]

]

{ #category : 'visiting' }
DRMethodIRGenerator >> finishCodeInterpretation: lastFrame [

	currentBasicBlock return: lastFrame returnedValue
]

{ #category : 'initialization' }
DRMethodIRGenerator >> initialize [

	super initialize.
	controlFlowGraph scope: self newScope.
	typeSystem := DRPragmaBasedTypeSystem new
]

{ #category : 'initialization' }
DRMethodIRGenerator >> initializeArgumentsNames: aDRCode with: argumentsValues [

	| argumentNames |
	argumentNames := aDRCode codeNode argumentNames.
	1 to: argumentNames size do: [ :i |
		| name |
		name := argumentNames at: i.
		self topFrame
			writeTemporaryNamed: name
			withValue: (argumentsValues at: i) ]
]

{ #category : 'initialization' }
DRMethodIRGenerator >> initializeIR [

	super initializeIR.
	self initializeScope
]

{ #category : 'initialization' }
DRMethodIRGenerator >> initializePragma: pragmas [

	| instr |
	instr := self currentBasicBlock initializePragma.
	instr pragmas: pragmas.
	pragmas do: [ :each | each acceptVisitor: self].
]

{ #category : 'initialization' }
DRMethodIRGenerator >> initializeScope [
	
	^ self currentBasicBlock initializeScope: self scope.
]

{ #category : 'initialization' }
DRMethodIRGenerator >> initializeSpecialCases [

	super initializeSpecialCases.

	specialCases at: #bitShift: put: #interpretBitShiftWith:.

	specialCases at: #sendingMessageTo: put: #ignoreMessageWith:.

]

{ #category : 'inline' }
DRMethodIRGenerator >> inlineGenerator [

	^ DRMethodIRGeneratorInline new
		  controlFlowGraph: controlFlowGraph;
		  typeSystem: typeSystem;
		  outerScope: self scope;
		  generateScope;
		  yourself
]

{ #category : 'interpreting' }
DRMethodIRGenerator >> interpretAssignmentNode: aRBAssignmentNode [

	| value |
	value := self visitOperand: aRBAssignmentNode value.

	aRBAssignmentNode variable binding isInstanceVariable ifTrue: [
		| receiver |
		"Push self, and pop it.
		We need it as a data dependency to the load inst var only."
		receiver := self visitSelfNode: aRBAssignmentNode.
		self popOperand.
		
		^ self
			  addAssignmentInstructionFrom: aRBAssignmentNode
			  instructionKind: DRStoreInstanceVariable
			  operands: {
					  receiver.
					  aRBAssignmentNode variable binding index asDRValue.
					  value } ].

	aRBAssignmentNode variable binding isClassVariable ifTrue: [
		^ self
			  addAssignmentInstructionFrom: aRBAssignmentNode
			  instructionKind: DRStoreLiteralVariable
			  operands: {
					  aRBAssignmentNode variable binding asDRValue.
					  value } ].

	aRBAssignmentNode variable binding originalVar isTempVariable
		ifTrue: [
			| result |
			result := self
				          addAssignmentInstructionFrom: aRBAssignmentNode
				          instructionKind: DRBCStoreTemporaryVariable
				          operands: {
						          aRBAssignmentNode variable name.
						          value }.

			(self hasTemporary: aRBAssignmentNode variable name) ifTrue: [
				self topFrame
					temporaryAt: aRBAssignmentNode variable name
					put: result
					withState: executionState ].

			^ result ].


	self unexplored
]

{ #category : 'as yet unclassified' }
DRMethodIRGenerator >> interpretCode: aDRMethod maybeClosure: maybeClosure [ 
	
	self setupCFGScope: aDRMethod codeNode.
	
	(aDRMethod codeNode isMethod and: [ aDRMethod codeNode pragmas isNotEmpty ]) ifTrue: [
		self initializePragma: aDRMethod codeNode pragmas.
	].
	
	self pushFrameForCode: aDRMethod receiver: maybeClosure.
	aDRMethod executeOn: self.
	
	^ self popFrame.
]

{ #category : 'as yet unclassified' }
DRMethodIRGenerator >> interpretCode: aDRCode receiver: aReceiver arguments: arguments [

	self setupCFGScope: aDRCode codeNode.

	self pushFrameForCode: aDRCode receiver: aReceiver.

	self
		initializeArgumentsNames: aDRCode
		with: arguments.

	aDRCode executeOn: self.
	^ self popFrame
]

{ #category : 'as yet unclassified' }
DRMethodIRGenerator >> interpretInlinedBlockBody: aRBBlockNode [
	
	aRBBlockNode scope tempVector ifNotEmpty: [ | inlineGenerator |
		"case when the inlined block uses outer variables.
		  - We use an inline generator to manage block's scope variables
		  - We copy the state to continue the interpretation from here"
		inlineGenerator := self inlineGenerator
			                   executionState: executionState copy;
			                   numberOfArguments: aRBBlockNode arguments size;
			                   setupCFGScope: aRBBlockNode;
			                   yourself.
		"Jump to inlining block"
		self currentBasicBlock jumpTo: inlineGenerator newBasicBlock.
		inlineGenerator initializeScope.
		inlineGenerator interpretBlockBody: aRBBlockNode.

		"Jump back and restore the state"
		inlineGenerator currentBasicBlock jumpTo: self newBasicBlock.
		self executionState: inlineGenerator executionState.		
	] 
	ifEmpty: [ 
		"We add new temporaries to the current scope"
		self scope addTempVariables:
			(aRBBlockNode temporaries collect: [ :temp |
				temp variable originalVar ]).
		self scope addTempVariables:
			(aRBBlockNode arguments collect: [ :temp | temp variable ]). 
		
		self interpretBlockBody: aRBBlockNode
	]
]

{ #category : 'inlining' }
DRMethodIRGenerator >> interpretInlinedCode: code receiver: receiver arguments: arguments [

	| inlineGenerator lastFrame |
	inlineGenerator := self inlineGenerator
		numberOfArguments: arguments size;
		executionState: executionState copy;
		yourself.

	"Jump to inlining block"
	self currentBasicBlock jumpTo: inlineGenerator newBasicBlock.

	lastFrame := inlineGenerator
		interpretCode: code
		receiver: receiver
		arguments: arguments.

	"Jump back and push return value"
	inlineGenerator currentBasicBlock jumpTo: self newBasicBlock.
	self pushOperand: lastFrame returnValue.

	^ lastFrame
]

{ #category : 'interpreting' }
DRMethodIRGenerator >> interpretTemporaryVariable: aRBVariableNode [

	| scope loadTemp |
	scope := self lookupScopeDefiningVariable: aRBVariableNode.
	loadTemp := self
		            addInstructionFrom: aRBVariableNode
		            instructionKind: DRBCLoadTemporaryVariable
		            operands: { aRBVariableNode name }.
	loadTemp scope: scope.
	^ loadTemp
]

{ #category : 'special cases' }
DRMethodIRGenerator >> interpretWhileTrueWith: aRBMessageNode [

	| receiver |
	(aRBMessageNode receiver isBlock and: [
			 aRBMessageNode selector numArgs = 0 or: [
				 aRBMessageNode arguments first isBlock ] ]) ifTrue: [
		^ super interpretWhileTrueWith: aRBMessageNode ].

	"Resolve it as a normal send"
	receiver := self visitOperand: aRBMessageNode receiver.
	^ self resolveMessageSend: aRBMessageNode receiver: receiver
]

{ #category : 'scope' }
DRMethodIRGenerator >> lookupScopeDefiningVariable: aRBVariableNode [

	^ self scope lookupScopeDefining: aRBVariableNode variable originalVar
]

{ #category : 'visiting' }
DRMethodIRGenerator >> messageSendInstructionFor: aRBMessageNode receiver: receiver arguments: arguments method: method [

	| instruction |
	instruction := super
		               messageSendInstructionFor: aRBMessageNode
		               receiver: receiver
		               arguments: arguments
		               method: method.
	instruction parentScope: self scope.
	^ instruction
]

{ #category : 'initialization' }
DRMethodIRGenerator >> newCFG [
	
	^ DRMethodControlFlowGraph new
]

{ #category : 'instance creation' }
DRMethodIRGenerator >> newScope [

	^ 	DRScope new
		         outerScope: self outerScope;
		         id: self instructionFactory allocateScopeId;
		         yourself.

]

{ #category : 'building' }
DRMethodIRGenerator >> nullValue [

	^ nil asDRValue 
]

{ #category : 'accessing' }
DRMethodIRGenerator >> outerScope [

	^ nil
]

{ #category : 'frame-access' }
DRMethodIRGenerator >> popFrameMergingDeferredReturns [

	self resolveDeferredMethodReturns: self topFrame.
	^ executionState popFrame
]

{ #category : 'configure' }
DRMethodIRGenerator >> receiver: aDRValue [

	self push: aDRValue
]

{ #category : 'deferred returns' }
DRMethodIRGenerator >> resolveDeferredMethodReturns: aDRFrame [

	| mirrorFrame newFrameReturn deferredReturnsBlock pieces deferredFrameReturn newReturn exitBasicBlock |
	aDRFrame deferredMethodReturns ifEmpty: [ ^ self ].

	mirrorFrame := aDRFrame mirrorFrame.

	"If there were returns attached to popped frame, merge all of them in a single state. If there was only one return this is important also to override implicit returns"
	exitBasicBlock := self newBasicBlock.
	mirrorFrame poppedValue ifNil: [ "There are no provious returns"
		newFrameReturn := self mergeDeferredReturns: aDRFrame deferredMethodReturns in: exitBasicBlock.
		mirrorFrame poppedValue: newFrameReturn. "Save it in a secure and common place"
		aDRFrame clearDeferredMethodReturns.
		^ self ].

	"There is a previous return, we have to integrate new ones"

	self assert: aDRFrame returnValue isFrameReturn not.
	self assert: mirrorFrame poppedValue isNotNil.

	deferredReturnsBlock := self newBasicBlock.
	deferredFrameReturn := self mergeDeferredReturns: aDRFrame deferredMethodReturns in: deferredReturnsBlock.
	pieces := mirrorFrame poppedValue breakBasicBlock.

	"Update exitBasicBlock and continue from there"
	self currentBasicBlock: pieces last.

	deferredReturnsBlock jumpTo: pieces last.
	newReturn := pieces last addInstruction: (self instructionFactory phiWithVariables: {  }).
	aDRFrame returnValue: newReturn.
	newFrameReturn := self addFrameReturn: aDRFrame.
	mirrorFrame poppedValue replaceUsesBy: newFrameReturn.
	newReturn operands: { 
			mirrorFrame poppedValue.
			deferredFrameReturn }.
	mirrorFrame poppedValue: (newFrameReturn).
	aDRFrame clearDeferredMethodReturns
]

{ #category : 'visiting' }
DRMethodIRGenerator >> resolveMessageSend: aRBMessageNode receiver: receiver arguments: arguments [

	^ self
		  messageSendInstructionFor: aRBMessageNode
		  receiver: receiver
		  arguments: arguments
		  method: nil "Infer methods with a Type System"
]

{ #category : 'accessing' }
DRMethodIRGenerator >> scope [

	^ self ir scope
]

{ #category : 'accessing' }
DRMethodIRGenerator >> scope: aDRScope [

	self ir scope: aDRScope 
]

{ #category : 'as yet unclassified' }
DRMethodIRGenerator >> setupCFGScope: aCodeNode [

	self numberOfArguments: aCodeNode numArgs.
	self ir scope
		addArgumentVariables: (aCodeNode arguments collect: #variable);
		addTempVariables: (aCodeNode temporaries collect: [ :temp | temp variable originalVar ]);
		node: aCodeNode
]

{ #category : 'as yet unclassified' }
DRMethodIRGenerator >> temporariesFromExecutionStack: aOCNode [
 
	^ executionState temporariesFromExecutionStack: aOCNode
]

{ #category : 'as yet unclassified' }
DRMethodIRGenerator >> temporariesListfrom: aNode [ 
	
	^ aNode temporaryNames
]

{ #category : 'accessing' }
DRMethodIRGenerator >> typeSystem: aDRTypeSystem [

	typeSystem := aDRTypeSystem
]

{ #category : 'accessing' }
DRMethodIRGenerator >> visitArgumentVariableNode: aRBVariableNode [

	| loadArg varName |
	varName := aRBVariableNode name.

	(self hasTemporary: varName) ifTrue: [
		| value |
		value := self temporaryAt: varName.

		"TODO: Avoid Nulls here (do not initialize)"
		value simpleConstantFold asDRValue isNullValue ifFalse: [
			^ self addCopy: aRBVariableNode with: value ] ].

	loadArg := self
		           addInstructionFrom: aRBVariableNode
		           instructionKind: DRBCLoadArgument
		           operands: { aRBVariableNode variable index . aRBVariableNode name }.
	loadArg scope: (self lookupScopeDefiningVariable: aRBVariableNode).
	^ loadArg
]

{ #category : 'visiting' }
DRMethodIRGenerator >> visitArrayNode: aRBArrayNode [ 
	
	| values |
	values := aRBArrayNode children collect: [ :each | self visitOperand: each ].
	self
		addInstructionFrom: aRBArrayNode
		instructionKind: DRArray 
		operands: values asArray
]

{ #category : 'visiting' }
DRMethodIRGenerator >> visitBlockNode: aRBBlockNode [

	| blockClosure blockGenerator blockCFG |
	blockClosure := self blockClosureFor: aRBBlockNode.
	
	"Generate the block CFG and attach it to the instruction"
	blockGenerator := self blockClosureGenerator.
	blockCFG := blockGenerator interpretBlockClosure: blockClosure.
	blockClosure blockCFG: blockCFG
]

{ #category : 'visiting' }
DRMethodIRGenerator >> visitClassVariableNode: aRBVariableNode [

	| value |
	value := aRBVariableNode variable asDRValue.
	self
		addInstructionFrom: aRBVariableNode
		instructionKind: DRLoadLiteralVariable 
		operands: { value }
]

{ #category : 'visiting' }
DRMethodIRGenerator >> visitGlobalVariableNode: aRBVariableNode [

	self pushOperand: aRBVariableNode binding asDRValue
]

{ #category : 'visiting' }
DRMethodIRGenerator >> visitInstanceVariableNode: aRBVariableNode [

	| receiver |
	"Push self, and pop it.
	We need it as a data dependency to the load inst var only."
	receiver := self visitSelfNode: aRBVariableNode.
	self popOperand.

	self
		addInstructionFrom: aRBVariableNode
		instructionKind: DRLoadInstanceVariable
		operands: { 
				receiver.
				aRBVariableNode variable index asDRValue }
]

{ #category : 'visiting' }
DRMethodIRGenerator >> visitPragmaNode: aPragmaNode [
	
	"Nothing yet"
	"if the pragma defines an error variable, we need to declare a temp and add it to scope"
	
	
]

{ #category : 'visiting' }
DRMethodIRGenerator >> visitSelfNode: aRBVariableNode [
	"Push a new self instruction bound to the current scope.
	Self belongs to the method that lexically contains the AST node, even
	when a block is being inlined through another method's send."

	| lexicalMethodScope selfBindingScope homeReceiver loadSelf |
	lexicalMethodScope := self scope lookupScopeForNode:
		aRBVariableNode methodNode.
	selfBindingScope := lexicalMethodScope ifNotNil: [
		lexicalMethodScope lookupScopeWithSelfBinding ].
	selfBindingScope ifNotNil: [
		loadSelf := self
			addInstructionFrom: aRBVariableNode
			instructionKind: DRBCLoadTemporaryVariable
			operands: { DRScope selfBindingName }.
		loadSelf scope: selfBindingScope.
		^ loadSelf ].

	homeReceiver := self topFrame homeFrame receiverWithState: executionState.
	^ homeReceiver
		ifNil: [ self createSelfInstructionFrom: aRBVariableNode ]
		ifNotNil: [
			self pushOperand: homeReceiver.
			homeReceiver ]
]

{ #category : 'visiting' }
DRMethodIRGenerator >> visitTemporaryVariableNode: aRBVariableNode [

	^ self interpretTemporaryVariable: aRBVariableNode
]

{ #category : 'visiting' }
DRMethodIRGenerator >> visitThisContextNode: aRBVariableNode [

	self visitGlobalVariableNode: aRBVariableNode
]
