Extension { #name : 'OCMethodNode' }

{ #category : '*Druid-Opal' }
OCMethodNode >> hasBlockAccessingSelf [
	"Whether a block inside this method accesses self, super, or an instance variable.
	When true, the inlined receiver must be kept in a method temporary so normal
	closure capture can reference it."

	self allChildren do: [ :node |
		(node isVariable and: [ node isAccessingSelf ]) ifTrue: [
			| parentNode |
			parentNode := node parent.
			[ parentNode isNotNil ] whileTrue: [
				parentNode isBlock ifTrue: [ ^ true ].
				parentNode := parentNode parent ] ] ].
	^ false
]
