"
I am one method or block scope: its arguments and temporaries, and how each variable is allocated.

- arguments: the method/block arguments defined here.
- tempVars: temporaries defined here that stay plain local variables. The IR generator puts every temporary here; DRCollapseTempVectors moves the captured ones out.
- outerCopiedVars: variables defined here that inner blocks capture read-only (captured arguments and read-only captured temporaries). They are passed by value to the blocks, so they are not shared through a TempVector.
- tempVectorVars: variables defined here that must be shared with inner blocks through a TempVector, because they are written inside a block or written in this scope after a block that captures them. Moving a temporary there is what keeps its TempVector.

DRCollapseTempVectors decides the allocation per variable (see isCopiedVariable: and isVectorVariable:); bytecode generation then allocates plain temps, copied values and TempVectors accordingly.
"
Class {
	#name : 'DRScope',
	#superclass : 'Object',
	#instVars : [
		'tempVars',
		'id',
		'node',
		'outerScope',
		'inlinedScopes',
		'arguments',
		'initInstruction',
		'returnInstruction',
		'tempVectorVars',
		'outerCopiedVars'
	],
	#category : 'Druid-Opal-IR',
	#package : 'Druid-Opal',
	#tag : 'IR'
}

{ #category : 'accessing' }
DRScope class >> selfBindingName [
	"Name of the synthetic temporary that stores the receiver of an inlined method."

	^ #self
]

{ #category : 'query' }
DRScope >> addArgumentIntoCopied: argName [

	| argToAdd |
	(self isCopiedVariable: argName) ifTrue: [ ^ self ].

	argToAdd := arguments
		            detect: [ :var | var name = argName ]
		            ifNone: [
				            (tempVars anySatisfy: [ :var | var name = argName ])
					            ifTrue: [ ^ self moveTempIntoCopied: argName ].
				            self error:
					            'Argument not found in scope: ' , argName asString ].

	outerCopiedVars add: argToAdd
]

{ #category : 'configure' }
DRScope >> addArgumentVariables: variables [

	arguments addAll: variables
]

{ #category : 'configure' }
DRScope >> addInlinedScope: aDRScope [ 

	self assert: aDRScope outerScope = self.

	inlinedScopes add: aDRScope 
]

{ #category : 'configure' }
DRScope >> addTempNames: names [

	tempVars addAll:
		(names collect: [ :name | TemporaryVariable named: name ])
]

{ #category : 'configure' }
DRScope >> addTempVariables: variables [ 

	tempVars addAll: variables
]

{ #category : 'query' }
DRScope >> addToScopeList: alreadyComputed [

	(alreadyComputed includes: self) ifTrue: [ ^ alreadyComputed ].

	alreadyComputed add: self.
	self inlinedScopes do: [ :e |
		e addToScopeList: alreadyComputed ]
]

{ #category : 'query' }
DRScope >> allIncomingCopiedVarNames [
	"All outer copied variables and outer temp vectors that this scope receives from enclosing scopes"

	outerScope ifNil: [ ^ #(  ) ].
	^ (outerScope allIncomingCopiedVarNames
		, outerScope outerCopiedVarNames
		, outerScope definedTempVectors keys) asArray
]

{ #category : 'query' }
DRScope >> allTempsWithOuterTemps [

	^ self tempVectorVarNames , self copiedVars values flattened
]

{ #category : 'query' }
DRScope >> argumentNames [

	^ arguments collect: [ :v | v name ] as: Array
]

{ #category : 'query' }
DRScope >> copiedVarNames [ 
	
	^ self copiedVars keys
]

{ #category : 'query' }
DRScope >> copiedVars [
	
	self outerScope ifNil: [ ^ OrderedDictionary new ].

	^ self outerScope copiedVars, self outerScope definedTempVectors
]

{ #category : 'query' }
DRScope >> defineTempVector [

	| tempVec |
	tempVec := self tempVectorVarNames
		           ifEmpty: [ {  } ]
		           ifNotEmpty: [ :temps |
		           { (self tempVectorName -> temps) } ].

	^ tempVec asOrderedDictionary
]

{ #category : 'query' }
DRScope >> definedTempVectors [

	^ self defineTempVector", self inlinedTempVectors"
]

{ #category : 'testing' }
DRScope >> hasSelfBinding [

	^ tempVars anySatisfy: [ :var | var name = self class selfBindingName ]
]

{ #category : 'testing' }
DRScope >> hasTempVector [

	^ true
]

{ #category : 'accessing' }
DRScope >> homeScope [

	outerScope ifNil: [ ^ self ].
	^ outerScope homeScope
]

{ #category : 'accessing' }
DRScope >> id [

	^ id
]

{ #category : 'accessing' }
DRScope >> id: anObject [

	id := anObject
]

{ #category : 'accessing' }
DRScope >> initInstruction [
	^ initInstruction
]

{ #category : 'accessing' }
DRScope >> initInstruction: aDRInitializeScope [

	initInstruction := aDRInitializeScope
]

{ #category : 'initialization' }
DRScope >> initialize [

	arguments := OrderedCollection new.
	tempVars := OrderedCollection new.
	inlinedScopes := OrderedCollection new.
	tempVectorVars := OrderedCollection new.
	outerCopiedVars := OrderedCollection new.

	id := 0
]

{ #category : 'accessing' }
DRScope >> inlinedScopes [

	^ inlinedScopes
]

{ #category : 'testing' }
DRScope >> isCopiedVariable: varName [

	^ outerCopiedVars anySatisfy: [ :var | var name = varName ]
]

{ #category : 'testing' }
DRScope >> isEmpty [

	arguments isEmpty ifFalse: [ ^ false ].
	tempVars isEmpty ifFalse: [ ^ false ].
	^ true
]

{ #category : 'testing' }
DRScope >> isSend [

	^ node isMessageSend
]

{ #category : 'testing' }
DRScope >> isVectorVariable: varName [

	^ tempVectorVars anySatisfy: [ :var | var name = varName ]
]

{ #category : 'query' }
DRScope >> lookupScopeDefining: aVariable [

	^ self lookupScopeDefining: aVariable ifNone: [ self unexplored ]
]

{ #category : 'query' }
DRScope >> lookupScopeDefining: aVariable ifNone: noneBlock [
	
	(((tempVars includes: aVariable) or: [ arguments includes: aVariable ]) or: 
	[ aVariable class == PrimitiveErrorVariable  and: [self tempVarNames includes: aVariable name]]) "for the case of primitive error variable"
		ifTrue: [ ^ self ].

	^ outerScope
		  ifNotNil: [ :os |
			  os lookupScopeDefining: aVariable ifNone: [
				  noneBlock cull: aVariable ] ]
		  ifNil: [
			  noneBlock cull: aVariable ]
]

{ #category : 'query' }
DRScope >> lookupScopeForNode: anOCNode [

	node = anOCNode ifTrue: [ ^ self ].
	^ outerScope ifNotNil: [ :scope | scope lookupScopeForNode: anOCNode ]
]

{ #category : 'query' }
DRScope >> lookupScopeWithSelfBinding [
	"Answer the nearest scope that stores its method receiver in a self temporary.
	A nested method defines its own receiver, so do not look past it.
	Nil means self must be loaded from the receiver."

	^ self hasSelfBinding
		ifTrue: [ self ]
		ifFalse: [
			self node isMethod
				ifTrue: [ nil ]
				ifFalse: [ outerScope ifNotNil: [ :scope | scope lookupScopeWithSelfBinding ] ] ]
]

{ #category : 'query' }
DRScope >> moveTempIntoCopied: tempName [

	| varToMove |
	(self isCopiedVariable: tempName) ifTrue: [ ^ self ].

	varToMove := tempVars detect: [ :var | var name = tempName ].

	tempVars remove: varToMove.
	outerCopiedVars add: varToMove
]

{ #category : 'query' }
DRScope >> moveTempIntoTempVector: tempName [

	| varToMove |
	(self isVectorVariable: tempName) ifTrue: [ ^ self ].

	varToMove := tempVars detect: [ :var | var name = tempName ].

	tempVars remove: varToMove.
	tempVectorVars add: varToMove
]

{ #category : 'accessing' }
DRScope >> node [

	^ node
]

{ #category : 'accessing' }
DRScope >> node: anObject [

	node := anObject
]

{ #category : 'accessing' }
DRScope >> outerCopiedVarNames [

	^ outerCopiedVars collect: [ :v | v name ] as: Array
]

{ #category : 'accessing' }
DRScope >> outerCopiedVars [

	^ outerCopiedVars
]

{ #category : 'accessing' }
DRScope >> outerCopiedVars: anObject [

	outerCopiedVars := anObject
]

{ #category : 'accessing' }
DRScope >> outerScope [

	^ outerScope
]

{ #category : 'accessing' }
DRScope >> outerScope: aScope [
	
	outerScope := aScope.
]

{ #category : 'removing' }
DRScope >> removeVariableNamed: name [ 

	tempVars removeAllSuchThat: [ :temp | temp name = name ]
]

{ #category : 'configure' }
DRScope >> renameVariableNamed: oldName to: newName [

	| index |
	
	index := tempVars findFirst: [ :var | var name = oldName ].
	index > 0 ifTrue: [
		tempVars at: index put: (TemporaryVariable named: newName) ]
]

{ #category : 'accessing' }
DRScope >> returnInstruction [
	^ returnInstruction
]

{ #category : 'accessing' }
DRScope >> returnInstruction: aDRFrameReturn [

	returnInstruction := aDRFrameReturn
]

{ #category : 'accessing' }
DRScope >> rootScope [

	outerScope ifNil: [ ^ self ].
	^ outerScope rootScope
]

{ #category : 'accessing' }
DRScope >> selector [

	node isBlock ifTrue: [ ^ '[ ]' "??" ].

	^ node selector 
]

{ #category : 'query' }
DRScope >> tempVarNames [

	^ tempVars collect: [ :v | v name ] as: Array
]

{ #category : 'query' }
DRScope >> tempVectorName [
	"the name of the tempVector is not a valid name of a temp variable
	 This way we avoid name clashes "
	| parent |
	parent := outerScope ifNotNil: [ outerScope id asString ] ifNil: [ '0' ].
	^parent, 'vector', id asString
]

{ #category : 'query' }
DRScope >> tempVectorVarNames [ 
	
	^ tempVectorVars collect: [ :v | v name ] as: Array 
]

{ #category : 'accessing' }
DRScope >> tempVectorVars [

	^ tempVectorVars
]

{ #category : 'testing' }
DRScope >> wasMethodInlined [

	outerScope ifNil: [ ^ false ].
	node isMethod ifFalse: [ ^ outerScope wasMethodInlined ].
	
	"If we arrive to a method scope and it's not the last one, it was inlined"
	self assert: outerScope node isMessageSend.
	^ true
]

{ #category : 'query' }
DRScope >> withAllInlinedScopes [
	
	| scopes |
	scopes := OrderedCollection new.
	self addToScopeList: scopes.
	^ scopes
]
