// ==============================================================
// VkQTree.h
// Quadtree node container for planetary surface/cloud tiles
// Part of the ORBITER VISUALISATION PROJECT (OVP) - VulkanClient
// Licensed under the MIT License
// ==============================================================

#ifndef __VKCLIENT_VKQTREE_H
#define __VKCLIENT_VKQTREE_H

template <class T>
class QuadTreeNode {
public:
	explicit QuadTreeNode(QuadTreeNode<T> *parent = nullptr, T *entry = nullptr);
	~QuadTreeNode();

	T *Entry() const { return entry; }
	void SetEntry(T *newentry);

	QuadTreeNode<T> *Parent() const { return parent; }
	QuadTreeNode<T> *Child(int idx) const { return (idx >= 0 && idx < 4) ? child[idx] : nullptr; }
	QuadTreeNode<T> *Ancestor(int dlvl) const
	{
		QuadTreeNode<T> *ancestor = const_cast<QuadTreeNode<T> *>(this);
		for (int i = 0; i < dlvl && ancestor; ++i)
			ancestor = ancestor->parent;
		return ancestor;
	}

	QuadTreeNode<T> *AddChild(int idx, T *childentry);
	bool DelChild(int idx);
	bool DelChildren();
	bool DelAbove(int lvl);

	QuadTreeNode<T> *Sibling(int idx) const;
	int Level() const { return entry ? entry->Level() : 0; }

private:
	QuadTreeNode<T> *parent = nullptr;
	QuadTreeNode<T> *child[4] = {};
	T *entry = nullptr;
};

template <class T>
QuadTreeNode<T>::QuadTreeNode(QuadTreeNode<T> *_parent, T *_entry)
	: parent(_parent)
	, entry(_entry)
{
	if (entry)
		entry->SetNode(this);
}

template <class T>
QuadTreeNode<T>::~QuadTreeNode()
{
	DelChildren();
	if (entry)
		delete entry;
}

template <class T>
void QuadTreeNode<T>::SetEntry(T *newentry)
{
	entry = newentry;
	if (entry)
		entry->SetNode(this);
}

template <class T>
QuadTreeNode<T> *QuadTreeNode<T>::AddChild(int idx, T *childentry)
{
	if (idx < 0 || idx >= 4 || child[idx])
		return nullptr;
	child[idx] = new QuadTreeNode<T>(this, childentry);
	return child[idx];
}

template <class T>
bool QuadTreeNode<T>::DelChild(int idx)
{
	if (idx < 0 || idx >= 4 || !child[idx])
		return false;

	bool ok = child[idx]->DelChildren();
	if (ok) {
		if (child[idx]->Entry())
			ok = child[idx]->Entry()->PreDelete();
		if (ok) {
			delete child[idx];
			child[idx] = nullptr;
		}
	}
	return ok;
}

template <class T>
bool QuadTreeNode<T>::DelChildren()
{
	bool ok = true;
	for (int i = 0; i < 4; ++i) {
		if (child[i]) {
			if (!DelChild(i))
				ok = false;
		}
	}
	return ok;
}

template <class T>
bool QuadTreeNode<T>::DelAbove(int lvl)
{
	if (!entry)
		return true;
	if (entry->Level() >= lvl)
		return DelChildren();

	bool ok = true;
	for (int i = 0; i < 4; ++i) {
		if (child[i]) {
			if (!child[i]->DelAbove(lvl))
				ok = false;
		}
	}
	return ok;
}

template <class T>
QuadTreeNode<T> *QuadTreeNode<T>::Sibling(int idx) const
{
	return parent ? parent->Child(idx) : nullptr;
}

#endif // !__VKCLIENT_VKQTREE_H
