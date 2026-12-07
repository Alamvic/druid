"
I collapse TempVectors: Druid-Opal used to put every method/block temporary and argument in a TempVector. I decide, per scope variable, that only variables written inside a block, or written in the outer scope after a block that captures them, still need a TempVector (tempVectorVars). Captured arguments and read-only captured temporaries are passed by value to blocks (outerCopiedVars), and uncaptured temporaries stay plain local variables (tempVars).
"
Class {
	#name : 'DRCollapseTempVectors',
	#superclass : 'DROptimisation',
	#category : 'Druid-Opal-Optimizations',
	#package : 'Druid-Opal',
	#tag : 'Optimizations'
}

{ #category : 'accessing' }
DRCollapseTempVectors >> applyTo: cfg [

	self resolveNameConflictsIn: cfg.
	self collapseScope: cfg scope for: cfg.

	cfg blockClosures do: [ :blockClosure |
		self applyTo: blockClosure blockCFG ]
]

{ #category : 'accessing' }
DRCollapseTempVectors >> can: storeInstr executeAfter: blockInstr [

	| blockBB storeBB |
	blockBB := blockInstr basicBlock.
	storeBB := storeInstr basicBlock.

	(blockBB = storeBB and: [ blockInstr indexInBasicBlock < storeInstr indexInBasicBlock ])
		ifTrue: [ ^ true ].

	^ (self reachableBasicBlocksAfter: blockBB) includes: storeBB
]

{ #category : 'accessing' }
DRCollapseTempVectors >> collapseArgumentVariables: aDRMethodControlFlowGraph [

	| scope capturedArgNames |
	scope := aDRMethodControlFlowGraph scope.

	capturedArgNames := (aDRMethodControlFlowGraph blockClosures
		                     flatCollect: [ :blockClosure |
				                     (blockClosure blockCFG
					                      allInstructionsWithScope: scope)
					                     select: [ :inst | inst isLoadArgument ]
					                     thenCollect: [ :inst | inst variableName ] ])
		                    asSet.

	capturedArgNames do: [ :argName |
		scope addArgumentIntoCopied: argName ]
]

{ #category : 'accessing' }
DRCollapseTempVectors >> collapseArgumentVariables: aDRMethodControlFlowGraph inScope: scope [

	| capturedArgNames |
	capturedArgNames := (aDRMethodControlFlowGraph blockClosures
		                     flatCollect: [ :blockClosure |
				                     (blockClosure blockCFG
					                      allInstructionsWithScope: scope)
					                     select: [ :inst | inst isLoadArgument ]
					                     thenCollect: [ :inst | inst variableName ] ])
		                    asSet.

	capturedArgNames do: [ :argName |
		scope addArgumentIntoCopied: argName ]
]

{ #category : 'accessing' }
DRCollapseTempVectors >> collapseScope: aScope for: cfg [

	self collapseArgumentVariables: cfg inScope: aScope.
	self collapseTempVectors: cfg inScope: aScope.

	aScope inlinedScopes do: [ :inlinedScope |
		self collapseScope: inlinedScope for: cfg ]
]

{ #category : 'accessing' }
DRCollapseTempVectors >> collapseTempVectors: aDRMethodControlFlowGraph [

	| scope blockClosures outerStores capturedTemps tempVectorVars copiedVars |
	scope := aDRMethodControlFlowGraph scope.
	blockClosures := aDRMethodControlFlowGraph blockClosures.
	blockClosures ifEmpty: [ ^ self ].

	"1. All stores to this scope's temporaries in the current (outer) CFG"
	outerStores := aDRMethodControlFlowGraph allTemporaryInstructions
		               select: [ :inst |
		               inst isStoreTemporaryVariable and: [
			               inst scope = scope ] ].

	capturedTemps := Set new.
	tempVectorVars := Set new.

	blockClosures do: [ :blockClosure |
			| blockInsts readNames writtenNames |
			"2. Find all loads & stores of this scope's temps inside this block (and its nested blocks)"
			blockInsts := blockClosure blockCFG allInstructionsWithScope: scope.

			writtenNames := (blockInsts
				                 select: [ :inst | inst isStoreTemporaryVariable ]
				                 thenCollect: [ :inst | inst variableName ]) asSet.

			readNames := (blockInsts
				              select: [ :inst | inst isLoadTemporaryVariable ]
				              thenCollect: [ :inst | inst variableName ]) asSet.

			capturedTemps
				addAll: writtenNames;
				addAll: readNames.

			"Rule A: Any variable written inside the block MUST be in a TempVector"
			tempVectorVars addAll: writtenNames.

			"Rule B: Any captured variable written in the outer CFG AFTER this block MUST be in a TempVector"
			outerStores do: [ :store |
					((readNames includes: store variableName) and: [
						 self can: store executeAfter: blockClosure ]) ifTrue: [
						tempVectorVars add: store variableName ] ] ].

	"3. Everything captured that is NOT forced into a TempVector can safely be copied"
	copiedVars := capturedTemps difference: tempVectorVars.

	tempVectorVars do: [ :name | scope moveTempIntoTempVector: name ].
	copiedVars do: [ :name | scope moveTempIntoCopied: name ]
]

{ #category : 'accessing' }
DRCollapseTempVectors >> collapseTempVectors: aDRMethodControlFlowGraph inScope: scope [

	| blockClosures outerStores capturedTemps tempVectorVars copiedVars |
	blockClosures := aDRMethodControlFlowGraph blockClosures.
	blockClosures ifEmpty: [ ^ self ].

	"1. All stores to this scope's temporaries in the current (outer) CFG"
	outerStores := aDRMethodControlFlowGraph allTemporaryInstructions
		               select: [ :inst |
		               inst isStoreTemporaryVariable and: [
			               inst scope = scope ] ].

	capturedTemps := Set new.
	tempVectorVars := Set new.

	blockClosures do: [ :blockClosure |
			| blockInsts readNames writtenNames |
			"2. Find all loads & stores of this scope's temps inside this block (and its nested blocks)"
			blockInsts := blockClosure blockCFG allInstructionsWithScope: scope.

			writtenNames := (blockInsts
				                 select: [ :inst | inst isStoreTemporaryVariable ]
				                 thenCollect: [ :inst | inst variableName ]) asSet.

			readNames := (blockInsts
				              select: [ :inst | inst isLoadTemporaryVariable ]
				              thenCollect: [ :inst | inst variableName ]) asSet.

			capturedTemps
				addAll: writtenNames;
				addAll: readNames.

			"Rule A: Any variable written inside the block MUST be in a TempVector"
			tempVectorVars addAll: writtenNames.

			"Rule B: Any captured variable written in the outer CFG AFTER this block MUST be in a TempVector"
			outerStores do: [ :store |
					((readNames includes: store variableName) and: [
						 self can: store executeAfter: blockClosure ]) ifTrue: [
						tempVectorVars add: store variableName ] ] ].

	"3. Everything captured that is NOT forced into a TempVector can safely be copied"
	copiedVars := capturedTemps difference: tempVectorVars.

	tempVectorVars do: [ :name | scope moveTempIntoTempVector: name ].
	copiedVars do: [ :name | scope moveTempIntoCopied: name ]
]

{ #category : 'accessing' }
DRCollapseTempVectors >> reachableBasicBlocksAfter: aDRBasicBlock [

	| visited worklist |
	visited := IdentitySet new.
	worklist := OrderedCollection withAll: aDRBasicBlock successors.

	[ worklist isEmpty ] whileFalse: [
		| current |
		current := worklist removeFirst.
		(visited includes: current) ifFalse: [
			visited add: current.
			worklist addAll: current successors ] ].

	^ visited
]

{ #category : 'accessing' }
DRCollapseTempVectors >> resolveNameConflictsIn: cfg [

	| usedNames |
	usedNames := Set new.
	usedNames
		addAll: cfg scope allIncomingCopiedVarNames;
		addAll: cfg scope argumentNames;
		addAll: cfg scope tempVarNames.
	
	cfg scope withAllInlinedScopes allButFirst do: [ :inlinedScope |
		| scopeInstructions scopeVarNames|
		scopeInstructions := cfg allInstructionsWithScope: inlinedScope.
		scopeVarNames := (inlinedScope tempVarNames , (scopeInstructions collect: #variableName)) asSet.
		scopeVarNames do: [ :name |
			(usedNames includes: name)
				ifTrue: [
					| newName |
					newName := (name , '_' , inlinedScope id asString) asSymbol.
					inlinedScope renameVariableNamed: name to: newName.
					scopeInstructions
						select: [ :inst | inst variableName = name ]
						thenDo: [ :inst | inst variableName: newName ].
					usedNames add: newName ]
				ifFalse: [ usedNames add: name ] ] ]
]
