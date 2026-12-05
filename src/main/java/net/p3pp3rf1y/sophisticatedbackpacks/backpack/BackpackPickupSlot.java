package net.p3pp3rf1y.sophisticatedbackpacks.backpack;

import com.mojang.serialization.Codec;
import com.mojang.serialization.codecs.RecordCodecBuilder;
import net.minecraft.core.UUIDUtil;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.ItemStack;
import net.p3pp3rf1y.sophisticatedbackpacks.util.PlayerInventoryHandler;
import net.p3pp3rf1y.sophisticatedbackpacks.util.PlayerInventoryProvider;

import java.util.Optional;
import java.util.UUID;

public record BackpackPickupSlot(UUID playerId, String inventory, String identifier, int slot) {
	static final Codec<BackpackPickupSlot> CODEC = RecordCodecBuilder
			.create(instance -> instance.group(UUIDUtil.CODEC.fieldOf("player").forGetter(BackpackPickupSlot::playerId),
					Codec.STRING.fieldOf("inventory").forGetter(BackpackPickupSlot::inventory),
					Codec.STRING.fieldOf("identifier").forGetter(BackpackPickupSlot::identifier),
					Codec.intRange(0, Integer.MAX_VALUE).fieldOf("slot").forGetter(BackpackPickupSlot::slot)).apply(instance, BackpackPickupSlot::new));

	public ItemStack getStack(Player player) {
		return getInventory(player).map(handler -> handler.getStackInSlot(player, identifier, slot)).orElse(ItemStack.EMPTY);
	}

	boolean tryRestore(Player player, ItemStack backpack) {
		return getInventory(player).map(handler -> handler.tryInsertIntoEmptySlot(player, identifier, slot, backpack)).orElse(false);
	}

	private Optional<PlayerInventoryHandler> getInventory(Player player) {
		if (!playerId.equals(player.getUUID()) || slot < 0) {
			return Optional.empty();
		}
		return PlayerInventoryProvider.get().getPlayerInventoryHandler(inventory)
				.filter(handler -> handler.getIdentifiers(player).contains(identifier) && slot < handler.getSlotCount(player, identifier));
	}
}
