package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.core.BlockPos;
import net.minecraft.core.HolderLookup;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.nbt.NbtOps;
import net.minecraft.network.protocol.game.ClientboundBlockEntityDataPacket;
import net.minecraft.world.level.block.entity.BlockEntity;
import net.minecraft.world.level.block.state.BlockState;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks;

import javax.annotation.Nullable;

import java.util.Optional;

public class SleepingBagBlockEntity extends BlockEntity {
	private Optional<SleepingBagDeployment> deployment = Optional.empty();
	private int color = SleepingUpgradeItem.DEFAULT_COLOR;
	private boolean pendingLoadCheck;

	public SleepingBagBlockEntity(BlockPos pos, BlockState state) {
		super(ModBlocks.SLEEPING_BAG_BLOCK_ENTITY.get(), pos, state);
	}

	public Optional<SleepingBagDeployment> getDeployment() {
		return deployment;
	}

	public int getColor() {
		return color;
	}

	@Override
	public void onLoad() {
		super.onLoad();
		if (level != null && !level.isClientSide) {
			pendingLoadCheck = true;
			level.scheduleTick(worldPosition, ModBlocks.SLEEPING_BAG.get(), 1);
		}
	}

	boolean consumeLoadCheck() {
		boolean pending = pendingLoadCheck;
		pendingLoadCheck = false;
		return pending;
	}

	public void initialize(SleepingBagDeployment value, int fabricColor) {
		deployment = Optional.of(value);
		color = fabricColor;
		setChanged();
	}

	@Override
	protected void saveAdditional(CompoundTag tag, HolderLookup.Provider registries) {
		super.saveAdditional(tag, registries);
		deployment.ifPresent(value -> tag.put("deployment", SleepingBagDeployment.CODEC.encodeStart(NbtOps.INSTANCE, value).getOrThrow()));
		tag.putInt("color", color);
	}

	@Override
	protected void loadAdditional(CompoundTag tag, HolderLookup.Provider registries) {
		super.loadAdditional(tag, registries);
		deployment = Optional.ofNullable(tag.get("deployment")).flatMap(value -> SleepingBagDeployment.CODEC.parse(NbtOps.INSTANCE, value).result());
		color = tag.contains("color") ? tag.getInt("color") : SleepingUpgradeItem.DEFAULT_COLOR;
	}

	@Override
	public CompoundTag getUpdateTag(HolderLookup.Provider registries) {
		return saveWithoutMetadata(registries);
	}

	@Nullable
	@Override
	public ClientboundBlockEntityDataPacket getUpdatePacket() {
		return ClientboundBlockEntityDataPacket.create(this);
	}
}
